use ahash::{AHashSet, AHasher};
use anyhow::{Context, Result, bail};
use arcstr::ArcStr;
use clap::{Args, Parser, Subcommand};
use compact_str::format_compact;
use enumflags2::BitFlags;
use flexi_logger::{
    DeferredNow, Duplicate, FileSpec, Logger, LoggerHandle, Record,
    filter::{LogLineFilter, LogLineWriter},
};
use graphix_compiler::{CFlag, DROPPED_TARGET, FAILURE_TARGET, expr::Load};
use graphix_package::{GraphixPM, MainThreadHandle, PackageId, SourcePackage};
use graphix_package_core::{NetConfig, NetTimeouts};
use graphix_shell::{CacheMode, Mode, ShellBuilder};
use log::info;
use netidx::{
    config::Config,
    path::Path,
    publisher::{BindCfg, DesiredAuth, Publisher, PublisherBuilder},
    subscriber::{Subscriber, SubscriberBuilder},
};
use parking_lot::Mutex;
use std::{
    fmt,
    hash::{Hash, Hasher},
    mem,
    path::PathBuf,
    str::FromStr,
    time::Duration,
};

#[derive(Debug, Clone, Copy)]
enum RawFlag {
    Unhandled,
    NoUnhandled,
    Error,
    NoError,
}

impl FromStr for RawFlag {
    type Err = anyhow::Error;

    fn from_str(s: &str) -> std::result::Result<Self, Self::Err> {
        match s {
            "unhandled" => Ok(Self::Unhandled),
            "no-unhandled" => Ok(Self::NoUnhandled),
            "error" => Ok(Self::Error),
            "no-error" => Ok(Self::NoError),
            s => bail!("invalid flag {s}"),
        }
    }
}

impl RawFlag {
    fn as_flags(flags: &[RawFlag]) -> (BitFlags<CFlag>, BitFlags<CFlag>) {
        let mut enable = BitFlags::empty();
        let mut disable = BitFlags::empty();
        for fl in flags {
            match fl {
                Self::Unhandled => enable.insert(CFlag::WarnUnhandled),
                Self::NoUnhandled => disable.insert(CFlag::WarnUnhandled),
                Self::Error => enable.insert(CFlag::WarningsAreErrors),
                Self::NoError => disable.insert(CFlag::WarningsAreErrors),
            }
        }
        (enable, disable)
    }
}

#[derive(Subcommand)]
enum PackageAction {
    /// Add packages to the graphix runtime
    Add {
        /// Package names to add (with optional @version suffix)
        packages: Vec<String>,
        /// Skip crates.io validation (for packages from alternative registries or local sources)
        #[arg(long)]
        skip_crates_io_check: bool,
        /// Use a local path dependency instead of a crates.io version
        #[arg(long)]
        path: Option<PathBuf>,
    },
    /// Remove packages from the graphix runtime
    Remove {
        /// Package names to remove
        packages: Vec<String>,
        /// Remove the packages that depend on them without prompting
        #[arg(short = 'y', long = "yes")]
        yes: bool,
    },
    /// Search crates.io for graphix packages
    Search {
        /// Search query
        query: String,
    },
    /// List installed packages
    List,
    /// Rebuild graphix from the current packages.toml
    Rebuild,
    /// Create a new graphix package
    Create {
        /// Package name (will be prefixed with graphix-package- if needed)
        name: String,
        /// Directory to create the package in
        #[arg(long, default_value = ".")]
        dir: PathBuf,
    },
    /// Update graphix and its packages to their latest versions
    Update {
        /// Apply all available changes without prompting (for scripts/CI)
        #[arg(short = 'y', long = "yes")]
        yes: bool,
    },
    /// Build a standalone graphix binary from the package in the
    /// current directory. Pass `--source-override` to reuse a
    /// pre-extracted graphix-shell source tree (e.g. the workspace)
    /// instead of downloading it from crates.io — useful in dev.
    BuildStandalone {
        #[arg(long = "source-override")]
        source_override: Option<PathBuf>,
    },
}

#[derive(Subcommand)]
enum Command {
    /// Manage graphix packages
    Package {
        #[command(subcommand)]
        action: PackageAction,
    },
    /// Run the Language Server Protocol server (communicates over stdio).
    /// Editors typically launch this automatically; you don't usually run it directly.
    Lsp {
        /// mount a directory of Graphix source as a package (`NAME=DIR` or `DIR`).
        /// May be given more than once
        #[arg(long = "package", value_name = "[NAME=]DIR")]
        source_packages: Vec<String>,
    },
    /// Attach to a running program that offers its debugger (graphix
    /// --debug FILE): ask what a binding holds and why, watch it, set
    /// it, and evaluate Graphix in the program. `help` lists the commands
    Debug {
        /// the program: the file it runs, the directory it runs in, its
        /// process id or its socket's path. With none, the one program
        /// that offers a debugger, or of several the one running in this
        /// directory
        target: Option<String>,
        /// run this command and exit instead of reading commands; may
        /// be given more than once
        #[arg(short = 'c', long = "command")]
        commands: Vec<String>,
        /// run this program with its debugger offered, attach to it, and
        /// stop it when the commands are done: one command in place of
        /// two. Its output is passed on, each line marked [out] or [err].
        /// --no-fusion, --no-cache, --no-netidx, --no-init and --package
        /// given before `debug` are its to run with
        #[arg(long, value_name = "FILE", conflicts_with = "target")]
        run: Option<PathBuf>,
        /// with --run: hold the program before its first cycle
        #[arg(long, requires = "run")]
        held: bool,
        /// print each answer and event as a line of JSON
        #[arg(long)]
        json: bool,
        /// after the commands, go on printing each event (a watch's, a
        /// shown value's) as it comes, until the program ends, the
        /// output is closed or the timeout
        #[arg(long)]
        follow: bool,
        /// the seconds a step, a wait or a follow may take before it is
        /// given up (0: no limit). Without it: 30 where commands are
        /// given by -c or piped in, no limit at a terminal
        #[arg(long, value_name = "SECONDS")]
        timeout: Option<f64>,
        /// with --run: the program's arguments, after `--`
        #[arg(last = true)]
        args: Vec<String>,
    },
    /// Format graphix source: each named file in place, or stdin to
    /// stdout when no file is named. Width and indent come from the
    /// nearest graphixfmt.json at or above the file, else the one in the
    /// user's configuration directory under graphix/, else 90 and 4
    Fmt(graphix_shell::fmt::Args),
}

#[derive(Parser)]
#[command(version, about, trailing_var_arg = true)]
struct Params {
    #[command(subcommand)]
    command: Option<Command>,
    /// put the log in a file in this directory. What is logged is what
    /// the RUST_LOG environment variable asks for (e.g. RUST_LOG=info);
    /// with no directory it goes to stderr. A program's failures and the
    /// errors a `$` dropped are reported whatever RUST_LOG's level
    #[arg(long)]
    log_dir: Option<PathBuf>,
    #[command(flatten)]
    netidx: NetArgs,
    /// specify the netidx publisher bind address.
    #[arg(long)]
    bind: Option<BindCfg>,
    /// drop subscribers if they don't consume published values with
    /// the specifed timeout (in seconds).
    #[arg(long)]
    publish_timeout: Option<u64>,
    /// module resolution from netidx should fail if we can't
    /// subscribe to the module before the timeout expires. Default,
    /// wait forever.
    #[arg(long)]
    resolve_timeout: Option<u64>,
    /// disable netidx, net functions will only work internally
    #[arg(short, long, conflicts_with = "local_resolver")]
    no_netidx: bool,
    /// do not attempt to run the init module
    #[arg(short = 'i', long)]
    no_init: bool,
    /// neither read nor write the image cache
    #[arg(long = "no-cache")]
    no_cache: bool,
    /// offer the program's debugger on a socket only this user can open
    /// (`graphix debug` attaches to it): --debug=PATH, or by default one
    /// under the user's runtime directory, named for the process
    #[arg(long, value_name = "PATH", num_args = 0..=1, require_equals = true)]
    debug: Option<Option<PathBuf>>,
    /// offer the debugger as --debug does and hold the program before
    /// its first cycle: it starts when a debugger says `continue` or
    /// `step`
    #[arg(long = "debug-wait")]
    debug_wait: bool,
    /// write the image cache and exit
    #[arg(long, conflicts_with_all = ["no_cache", "check", "expand"])]
    warm: bool,
    /// disable JIT fusion and run the node-walk interpreter only
    #[arg(long = "no-fusion")]
    no_fusion: bool,
    /// after compiling the script, print its fusion profile (regions
    /// attempted/fused and per-region blocker reasons) to stderr
    #[arg(long = "fusion-stats", conflicts_with = "check")]
    fusion_stats: bool,
    /// do not execute the program, just verify that it parses and type checks
    /// (check-only, without elaboration or fusion; use --expand to also check
    /// build-only refusals such as #[native], #[parallel], and definition
    /// assertions)
    #[arg(long = "check")]
    check: bool,
    /// build the program (checking, elaborating, and enforcing #[native],
    /// #[parallel], and definition assertions) and print each seq's lowered
    /// machine without executing it
    #[arg(long = "expand")]
    expand: bool,
    /// mount a directory of Graphix source as a package (`NAME=DIR` or `DIR`):
    /// adds a pure-Graphix package, or overrides a compiled-in package's
    /// Graphix source from disk without rebuilding. May be given more than once
    #[arg(long = "package", value_name = "[NAME=]DIR")]
    source_packages: Vec<String>,
    /// enable or disable compiler flags. Currently supported flags are,
    /// - unhandled, no-unhandled: warn about unhandled ? operators (default)
    /// - error, no-error makes warnings errors
    ///
    /// the no- variant turns the flag off. If both are specifed the no- variant
    /// always wins
    #[arg(short = 'W')]
    warn: Vec<RawFlag>,
    /// the program to run instead of starting the REPL (a file, or
    /// netidx:/path), then the arguments passed to it: everything after
    /// the program is the program's
    #[arg(
        trailing_var_arg = true,
        allow_hyphen_values = true,
        value_name = "FILE [ARGS]"
    )]
    program: Vec<String>,
}

/// The netidx a run uses, loaded when the program first touches it.
#[derive(Args, Clone)]
struct NetArgs {
    /// path to the netidx config to load; without it, the default netidx
    /// config is loaded if one exists, else net functions work internally
    /// (as with --no-netidx)
    #[arg(long)]
    config: Option<PathBuf>,
    /// use netidx's shared machine-local resolver (127.0.0.1:59200,
    /// anonymous auth) instead of loading a netidx config
    #[arg(long, conflicts_with = "config")]
    local_resolver: bool,
    /// the desired netidx auth mechanism to use, otherwise use the config default
    #[arg(long)]
    auth: Option<DesiredAuth>,
    /// the kerberos user principal name to use for netidx, otherwise
    /// the default from the current user's cached tickets, only valid
    /// if using kerberos auth
    #[arg(long)]
    upn: Option<String>,
    /// the netidx kerberos service principal name, otherwise the
    /// default from the current user's cached ticket, only valid if
    /// using kerberos auth
    #[arg(long)]
    spn: Option<String>,
    /// the netidx tls identity to use, otherwise use the configured
    /// default, only valid if using tls auth.
    #[arg(long)]
    identity: Option<String>,
}

#[derive(Clone)]
enum NetSource {
    Config(PathBuf),
    LocalResolver,
}

impl NetArgs {
    /// Where netidx configuration comes from, or `None` when no config
    /// exists and `--local-resolver` was not asked for (`NetConfig::Internal`).
    fn source(&self) -> Option<NetSource> {
        if self.local_resolver {
            Some(NetSource::LocalResolver)
        } else if let Some(p) = &self.config {
            Some(NetSource::Config(p.clone()))
        } else {
            netidx::config::file::Config::default_path().ok().map(NetSource::Config)
        }
    }

    fn load(&self, source: &NetSource) -> Result<(Config, DesiredAuth)> {
        let cfg = match source {
            NetSource::Config(p) => Config::load(p),
            NetSource::LocalResolver => Config::local_only(),
        }
        .context("loading the netidx config")?;
        let auth = match self.auth.clone().unwrap_or_else(|| cfg.default_auth()) {
            DesiredAuth::Krb5 { .. } => {
                DesiredAuth::Krb5 { upn: self.upn.clone(), spn: self.spn.clone() }
            }
            DesiredAuth::Tls { .. } => {
                DesiredAuth::Tls { identity: self.identity.clone() }
            }
            auth @ (DesiredAuth::Anonymous | DesiredAuth::Local) => auth,
        };
        if !matches!(auth, DesiredAuth::Krb5 { .. })
            && (self.upn.is_some() || self.spn.is_some())
        {
            bail!("--upn and --spn are only valid with kerberos auth")
        }
        if !matches!(auth, DesiredAuth::Tls { .. }) && self.identity.is_some() {
            bail!("--identity is only valid with tls auth")
        }
        Ok((cfg, auth))
    }

    async fn pub_sub(
        &self,
        source: NetSource,
        bind: Option<BindCfg>,
    ) -> Result<(Publisher, Subscriber)> {
        let net = self.clone();
        let (cfg, auth) = tokio::task::spawn_blocking(move || net.load(&source))
            .await
            .context("loading the netidx config")??;
        let publisher = PublisherBuilder::new(cfg.clone())
            .desired_auth(auth.clone())
            .bind_cfg(bind)
            .build()
            .await
            .context("creating publisher")?;
        let subscriber = SubscriberBuilder::new(cfg)
            .desired_auth(auth)
            .build()
            .context("creating subscriber")?;
        Ok((publisher, subscriber))
    }
}

fn parse_package_arg(s: &str) -> PackageId {
    match s.split_once('@') {
        Some((name, version)) => PackageId::new(name, Some(version)),
        None => PackageId::new(s, None),
    }
}

/// The package manager for this shell.
async fn pm() -> Result<GraphixPM> {
    GraphixPM::new(env!("CARGO_PKG_VERSION")).await
}

#[tokio::main]
async fn handle_package(action: PackageAction) -> Result<()> {
    match action {
        PackageAction::Add { packages, skip_crates_io_check, path } => {
            let pm = pm().await?;
            let ids: Vec<_> = if let Some(path) = path {
                match &packages[..] {
                    [name] if !name.contains('@') => {
                        vec![PackageId::with_path(name, path)]
                    }
                    _ => bail!("--path takes one package name, without a version"),
                }
            } else {
                packages.iter().map(|s| parse_package_arg(s)).collect()
            };
            pm.add_packages(&ids, skip_crates_io_check).await
        }
        PackageAction::Remove { packages, yes } => {
            let pm = pm().await?;
            let ids: Vec<_> = packages.iter().map(|s| PackageId::new(s, None)).collect();
            pm.remove_packages(&ids, yes).await
        }
        PackageAction::Search { query } => {
            let pm = pm().await?;
            pm.search(&query).await
        }
        PackageAction::List => {
            let pm = pm().await?;
            pm.list().await
        }
        PackageAction::Rebuild => {
            let pm = pm().await?;
            pm.do_rebuild().await
        }
        PackageAction::Create { name, dir } => {
            let full_name = if name.starts_with("graphix-package-") {
                name
            } else {
                format!("graphix-package-{name}")
            };
            graphix_package::create_package(&dir, &full_name).await
        }
        PackageAction::Update { yes } => {
            let pm = pm().await?;
            pm.update(yes).await
        }
        PackageAction::BuildStandalone { source_override } => {
            let pm = pm().await?;
            let cwd = std::env::current_dir().context("getting current directory")?;
            pm.build_standalone(&cwd, source_override.as_deref()).await
        }
    }
}

fn tokio_main(
    p: Params,
    file: Option<ArcStr>,
    program_args: Vec<ArcStr>,
    run_on_main: MainThreadHandle,
) -> Result<Option<i32>> {
    let rt = tokio::runtime::Builder::new_multi_thread()
        .enable_all()
        .build()
        .context("building tokio runtime")?;
    let res = rt.block_on(async move {
        let _logger = start_logger(p.log_dir.as_deref(), "off")?;
        info!("graphix shell starting");
        // a netidx: script needs its subscriber to load; anything else
        // loads netidx when the program first touches it
        let net_config = if p.no_netidx {
            NetConfig::Internal
        } else if let Some(source) = p.netidx.source() {
            if file.as_ref().is_some_and(|f| f.starts_with("netidx:")) {
                let (publisher, subscriber) = p.netidx.pub_sub(source, p.bind).await?;
                NetConfig::Ready { publisher, subscriber }
            } else {
                let net = p.netidx.clone();
                NetConfig::Load {
                    load: std::sync::Arc::new(move || net.load(&source)),
                    bind: p.bind,
                }
            }
        } else {
            NetConfig::Internal
        };
        let source_packages: Vec<SourcePackage> = p
            .source_packages
            .iter()
            .map(|s| SourcePackage::parse(s))
            .collect::<Result<_>>()?;
        let mut shell = ShellBuilder::default();
        shell = shell.source_packages(source_packages);
        shell = shell.program_args(program_args);
        shell = shell.no_init(p.no_init);
        shell = shell.cache(match (p.no_cache, p.warm) {
            (true, _) => CacheMode::Off,
            (false, true) => CacheMode::Warm,
            (false, false) => CacheMode::On,
        });
        shell = shell.fusion_stats(p.fusion_stats);
        if p.debug.is_some() || p.debug_wait {
            let ours = || graphix_shell::debug::socket_of(std::process::id());
            shell = shell.debug(p.debug.flatten().unwrap_or_else(ours));
            shell = shell.debug_wait(p.debug_wait);
        }
        {
            let net_config = net_config.clone();
            let publish = p.publish_timeout.map(Duration::from_secs);
            shell = shell.setup_context(Box::new(move |ctx| {
                ctx.libstate.set(net_config.clone());
                ctx.libstate.set(NetTimeouts { publish });
            }));
        }
        #[cfg(feature = "sys")]
        {
            let mut factories = ahash::AHashMap::default();
            factories.insert(
                arcstr::literal!("netidx"),
                graphix_package_sys::loader::NetidxResolver::factory(
                    p.resolve_timeout.map(Duration::from_secs),
                ),
            );
            shell = shell.resolver_factories(factories);
        }
        let check = p.check || p.expand;
        if file.is_none() && check {
            bail!("check mode requires a file to check")
        }
        if let Some(f) = &file {
            let source = match f.strip_prefix("netidx:") {
                #[cfg(feature = "sys")]
                Some(path) => {
                    let subscriber = match &net_config {
                        NetConfig::Ready { subscriber, .. } => subscriber.clone(),
                        _ if p.no_netidx => {
                            bail!("loading a netidx: script requires netidx (remove --no-netidx)")
                        }
                        _ => bail!(
                            "loading a netidx: script requires a netidx config \
                             (pass --config or --local-resolver)"
                        ),
                    };
                    shell = shell.module_resolvers(vec![
                        // a script's modules sit beside it, as on disk
                        graphix_package_sys::loader::NetidxResolver::new(
                            subscriber,
                            netidx_core::path::Path::from(ArcStr::from(
                                netidx_core::path::Path::dirname(path).unwrap_or("/"),
                            )),
                            p.resolve_timeout.map(Duration::from_secs),
                        ),
                    ]);
                    Load::Netidx(Path::from(ArcStr::from(path)))
                }
                #[cfg(not(feature = "sys"))]
                Some(_) => bail!("netidx: sources require the sys feature"),
                None => {
                    let path = PathBuf::from(&**f)
                        .canonicalize()
                        .with_context(|| format!("{f}"))?;
                    let path = if path.is_dir() { path.join("main.gx") } else { path };
                    Load::File(path)
                }
            };
            let mode = if check { Mode::Check(source) } else { Mode::Script(source) };
            shell = shell.mode(mode);
        }
        let (mut enable, disable) = RawFlag::as_flags(&p.warn);
        if p.no_fusion {
            enable.insert(CFlag::FusionDisabled);
        }
        if p.expand {
            enable.insert(CFlag::ExpandSeq);
        }
        shell
            .enable_flags(enable)
            .disable_flags(disable)
            .build()?
            .run(run_on_main)
            .await
    });
    // a blocking task (a stdin read) must not hold the exit
    rt.shutdown_background();
    res
}

/// A program's report printed once on stderr however often it recurs: a
/// failing operator in a loop says so once.
#[derive(Default)]
struct Once(Mutex<AHashSet<u64>>);

impl Once {
    /// More distinct reports than this are printed as they come.
    const KEPT: usize = 4096;
}

impl LogLineFilter for Once {
    fn write(
        &self,
        now: &mut DeferredNow,
        record: &Record,
        to: &dyn LogLineWriter,
    ) -> std::io::Result<()> {
        if matches!(record.target(), FAILURE_TARGET | DROPPED_TARGET) {
            let mut hasher = AHasher::default();
            record.target().hash(&mut hasher);
            fmt::write(&mut HashWrite(&mut hasher), *record.args()).ok();
            let mut seen = self.0.lock();
            if seen.len() < Self::KEPT && !seen.insert(hasher.finish()) {
                return Ok(());
            }
        }
        to.write(now, record)
    }
}

struct HashWrite<'a>(&'a mut AHasher);

impl fmt::Write for HashWrite<'_> {
    fn write_str(&mut self, s: &str) -> fmt::Result {
        self.0.write(s.as_bytes());
        Ok(())
    }
}

/// Start the log: what `RUST_LOG` asks for (`default` where it is unset),
/// and the program's own reports unless `RUST_LOG` speaks of them: its
/// failures, and the errors a `$` dropped. It goes to a file in `dir`,
/// with the errors on stderr too, or to stderr where no directory is
/// given. On stderr a program's report is its message alone, once.
fn start_logger(dir: Option<&std::path::Path>, default: &str) -> Result<LoggerHandle> {
    let mut spec = std::env::var("RUST_LOG").unwrap_or_else(|_| default.into());
    for (target, level) in [(FAILURE_TARGET, "error"), (DROPPED_TARGET, "warn")] {
        if !spec.contains(target) {
            spec.push_str(&format_compact!(", {target}={level}"))
        }
    }
    let logger = Logger::try_with_str(spec).context("initializing log")?;
    let logger = match dir {
        Some(dir) => logger
            .log_to_file(
                FileSpec::default()
                    .directory(dir)
                    .basename("graphix")
                    .use_timestamp(false),
            )
            .duplicate_to_stderr(Duplicate::Error),
        None => logger.log_to_stderr().filter(Box::new(Once::default())).format(
            |w, _, record| match record.target() {
                FAILURE_TARGET | DROPPED_TARGET => write!(w, "{}", record.args()),
                target => write!(w, "{} [{target}] {}", record.level(), record.args()),
            },
        ),
    };
    logger.start().context("starting log")
}

fn main() -> Result<()> {
    Config::maybe_run_machine_local_resolver()?;
    let standalone =
        graphix_shell::stdlib_packages().iter().any(|p| p.main_program().is_some());
    let (p, file, program_args) = if standalone {
        // a standalone binary is its program: every argument is the program's
        let p = Params::parse_from(std::env::args_os().take(1));
        let args = std::env::args_os().skip(1).map(|a| ArcStr::from(a.to_string_lossy()));
        (p, None, args.collect())
    } else {
        let mut p = Params::parse();
        let mut program = mem::take(&mut p.program).into_iter().map(ArcStr::from);
        (p, program.next(), program.collect())
    };
    match p.command {
        Some(Command::Package { action }) => return handle_package(action),
        Some(Command::Lsp { source_packages: lsp_packages }) => {
            let _logger = start_logger(p.log_dir.as_deref(), "warn")?;
            let source_packages: Vec<SourcePackage> = p
                .source_packages
                .iter()
                .chain(lsp_packages.iter())
                .map(|s| SourcePackage::parse(s))
                .collect::<Result<_>>()?;
            return graphix_shell::lsp_backend::run(source_packages);
        }
        Some(Command::Debug {
            target,
            commands,
            run,
            held,
            json,
            follow,
            timeout,
            args,
        }) => {
            let given = [
                (p.no_fusion, "--no-fusion"),
                (p.no_cache, "--no-cache"),
                (p.no_netidx, "--no-netidx"),
                (p.no_init, "--no-init"),
            ];
            let mut flags: Vec<String> = given
                .iter()
                .filter(|(on, _)| *on)
                .map(|(_, f)| (*f).to_string())
                .collect();
            for sp in &p.source_packages {
                flags.push(format!("--package={sp}"));
            }
            let run =
                run.map(|file| graphix_shell::debug::Run { file, args, held, flags });
            return graphix_shell::debug::run(graphix_shell::debug::Args {
                target,
                commands,
                run,
                json,
                follow,
                timeout,
            });
        }
        Some(Command::Fmt(args)) => return graphix_shell::fmt::run(args),
        None => (),
    }
    let (handle, main_rx) = MainThreadHandle::new();
    let tokio_handle = std::thread::Builder::new()
        .name("graphix-tokio".into())
        .spawn(move || tokio_main(p, file, program_args, handle))
        .expect("failed to spawn tokio thread");
    while let Ok(f) = main_rx.recv() {
        f();
    }
    let code =
        tokio_handle.join().map_err(|_| anyhow::anyhow!("tokio thread panicked"))?;
    for p in graphix_shell::stdlib_packages() {
        p.shutdown()
    }
    if let Some(code) = code? {
        std::process::exit(code)
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use clap::CommandFactory;

    #[test]
    fn check_and_expand_help_describe_check_only_vs_build() {
        let help = Params::command().render_long_help().to_string();
        assert!(!help.contains("veryify"), "{help}");
        assert!(help.contains("check-only") && help.contains("--expand"), "{help}");
        assert!(help.contains("#[native]"), "{help}");
    }

    #[test]
    fn fmt_subcommand_rejects_interface_with_files() {
        assert!(Params::try_parse_from(["graphix", "fmt", "--interface"]).is_ok());
        assert!(
            Params::try_parse_from(["graphix", "fmt", "--interface", "a.gx"]).is_err()
        );
    }

    #[test]
    fn local_resolver_flag_conflicts() {
        let parsed = Params::try_parse_from(["graphix", "--local-resolver"]).unwrap();
        assert!(parsed.netidx.local_resolver);
        assert!(
            Params::try_parse_from(["graphix", "--local-resolver", "--no-netidx"])
                .is_err()
        );
        assert!(
            Params::try_parse_from([
                "graphix",
                "--local-resolver",
                "--config",
                "/tmp/netidx.json",
            ])
            .is_err()
        );
    }
}
