# sys::process

The `sys::process` module starts and manages local child processes. A
child stream redirected to `` `Pipe `` is the parent's end of the pipe,
a type per direction: `ChildStdin` implements the [sys::io](io.md)
`Write` and `Close` traits, `ChildStdout` and `ChildStderr` implement
`Read`, `Lines` and `Close`.

```graphix
{{#include ../../../../stdlib/graphix-package-sys/src/graphix/process.gxi}}
```

`kill` stops a running process gracefully: it signals shutdown (SIGTERM
on unix, a shutdown event on Windows), gives the process `#grace` to
comply, then hard-kills as the backstop. The default grace of zero is
an immediate hard kill. It resolves after the process is dead, and is
a no-op for a process that already exited. On Windows a `kill_on_drop`
child is also assigned to a job object, so it is terminated even if
the graphix process crashes; a child spawned with `kill_on_drop:
false` is detached and may outlive the graphix process on every
platform.

A child shares the shell's terminal, so the keys the terminal turns into
signals reach it too: `Ctrl+C` (SIGINT) and `Ctrl+\` (SIGQUIT) at the
shell stop it, even where the shell itself keeps the session.

There is no separate status-probe function: `wait` is the reactive
status source. To track running state, give it an initial value:

```graphix
{{#include ../../examples/stdlib/process_status.gx}}
```

`status` holds `` `Running `` until the process exits, then fires
exactly once with the exit status — no polling, no race. A `wait`
called after the process has already exited fires immediately, and
multiple concurrent waiters are fine.

Example:

```graphix
{
  use opt;
  let options = sys::process::options(
    #args: ["-c", "printf hello"],
    #stdio: sys::process::stdio(#stdout: `Pipe, #stderr: `Inherit),
    #kill_on_drop: true,
    "/bin/sh"
  );
  let child = sys::process::spawn(options)?;
  let stdout = opt::ok_or(child.stdout, `Null("stdout"))?;
  let out = select sys::io::Read::read(stdout, u64:1024)? {
    `Eof => "",
    b => buffer::to_string(b)?
  };
  let status = sys::process::wait(child.proc)?;
  status.success ~ out
}
```
