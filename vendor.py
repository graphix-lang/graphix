#!/usr/bin/env python3
"""
Vendor all dependencies for graphix, including workspace members.

1. Runs `cargo vendor vendor/` to vendor crates.io deps
2. Copies each workspace member into vendor/ with resolved Cargo.toml
   (workspace = true replaced, path deps stripped)
3. Vendors external path deps (e.g. netidx) and their transitive path deps
4. Prints the source replacement to put in .cargo/config.toml
"""

import json
import os
import shutil
import subprocess
import sys
from fnmatch import fnmatch
from pathlib import Path

import tomllib

ROOT = Path(__file__).resolve().parent

# Emacs `.#foo` lockfiles are dangling symlinks while a file is being edited
JUNK = ("target", ".#*", "#*#", "*~", ".DS_Store")


def read_workspace():
    with open(ROOT / "Cargo.toml", "rb") as f:
        root = tomllib.load(f)
    ws = root.get("workspace", {})
    # [patch.crates-io] path entries replace registry crates with local
    # checkouts; cargo vendor skips them (they resolve as path deps), so
    # they must ride the external-path-dep pass or the vendored registry
    # replacement is missing the crate entirely.
    patches = {
        name: dep
        for name, dep in root.get("patch", {}).get("crates-io", {}).items()
        if isinstance(dep, dict) and "path" in dep
    }
    return ws.get("dependencies", {}), ws.get("members", []), patches


def format_toml_value(v):
    if isinstance(v, str):
        # JSON's escapes are TOML basic-string escapes
        return json.dumps(v)
    if isinstance(v, bool):
        return "true" if v else "false"
    if isinstance(v, int):
        return str(v)
    if isinstance(v, list):
        items = ", ".join(format_toml_value(i) for i in v)
        return f"[{items}]"
    if isinstance(v, dict):
        parts = []
        for k, val in v.items():
            parts.append(f"{k} = {format_toml_value(val)}")
        return "{ " + ", ".join(parts) + " }"
    return str(v)


def resolve_deps(deps, ws_deps, ws_root, crate_dir):
    """Resolve workspace refs and strip path keys from a deps table.

    `crate_dir` is the directory of the crate that owns `deps` and
    `ws_root` its workspace's: a `path = "..."` entry is resolved against
    the one that wrote it when we need to read a version from the target
    crate's Cargo.toml.
    """
    resolved = {}
    for name, dep in deps.items():
        if isinstance(dep, dict) and dep.get("workspace"):
            ws_val = ws_deps.get(name)
            if ws_val is None:
                print(f"  warning: {name} not in workspace deps", file=sys.stderr)
                continue
            # the workspace entry, with the member's features added and its
            # `optional` taken, as cargo merges them; a path in it is the
            # workspace root's
            merged = dict(ws_val) if isinstance(ws_val, dict) else {"version": ws_val}
            features = list(merged.get("features", []))
            for f in dep.get("features", []):
                if f not in features:
                    features.append(f)
            if features:
                merged["features"] = features
            if "optional" in dep:
                merged["optional"] = dep["optional"]
            dep = merged
            base = ws_root
        else:
            base = crate_dir
        if isinstance(dep, dict):
            # If stripping `path` would leave us with no version, recover
            # the version from the path target's Cargo.toml first.
            if "path" in dep and "version" not in dep:
                target = (base / dep["path"]).resolve()
                with open(target / "Cargo.toml", "rb") as f:
                    target_pkg = tomllib.load(f)["package"]
                dep = dict(dep)
                dep["version"] = target_pkg["version"]
            dep = {k: v for k, v in dep.items() if k != "path"}
            if not dep:
                raise RuntimeError(
                    f"dep {name!r} in {crate_dir} resolved to empty table "
                    f"after stripping path; needs a version or workspace = true"
                )
        resolved[name] = dep
    return resolved


def write_cargo_toml(parsed, ws_deps, ws_root, crate_dir, dest):
    """Write a resolved Cargo.toml to dest. `crate_dir` is the crate's
    original source directory, used to resolve any `path = "..."` deps."""
    lines = []

    # [package]
    lines.append("[package]")
    for k, v in parsed["package"].items():
        lines.append(f"{k} = {format_toml_value(v)}")

    # [[bin]] if present
    for b in parsed.get("bin", []):
        lines.append("")
        lines.append("[[bin]]")
        for k, v in b.items():
            lines.append(f"{k} = {format_toml_value(v)}")

    # [lib] if present
    if "lib" in parsed:
        lines.append("")
        lines.append("[lib]")
        for k, v in parsed["lib"].items():
            lines.append(f"{k} = {format_toml_value(v)}")

    # [features] if present
    if "features" in parsed:
        lines.append("")
        lines.append("[features]")
        for k, v in parsed["features"].items():
            lines.append(f"{k} = {format_toml_value(v)}")

    # [dependencies]
    if "dependencies" in parsed:
        lines.append("")
        lines.append("[dependencies]")
        for name, dep in resolve_deps(parsed["dependencies"], ws_deps, ws_root, crate_dir).items():
            lines.append(f"{name} = {format_toml_value(dep)}")

    # [dev-dependencies]
    if "dev-dependencies" in parsed:
        lines.append("")
        lines.append("[dev-dependencies]")
        for name, dep in resolve_deps(parsed["dev-dependencies"], ws_deps, ws_root, crate_dir).items():
            lines.append(f"{name} = {format_toml_value(dep)}")

    # [build-dependencies]
    if "build-dependencies" in parsed:
        lines.append("")
        lines.append("[build-dependencies]")
        for name, dep in resolve_deps(parsed["build-dependencies"], ws_deps, ws_root, crate_dir).items():
            lines.append(f"{name} = {format_toml_value(dep)}")

    # [target.'cfg(...)'.dependencies] sections
    for key, val in parsed.items():
        if key == "target" and isinstance(val, dict):
            for target, sections in val.items():
                if isinstance(sections, dict):
                    for section_name in ["dependencies", "dev-dependencies", "build-dependencies"]:
                        if section_name in sections:
                            lines.append("")
                            lines.append(f"[target.'{target}'.{section_name}]")
                            for name, dep in resolve_deps(sections[section_name], ws_deps, ws_root, crate_dir).items():
                                lines.append(f"{name} = {format_toml_value(dep)}")

    with open(dest, "w", encoding="utf-8") as f:
        f.write("\n".join(lines) + "\n")


def vendor_workspace_member(member_path, ws_deps, vendor_dir):
    """Copy a workspace member into vendor/ with resolved Cargo.toml."""
    cargo_toml_path = ROOT / member_path / "Cargo.toml"
    with open(cargo_toml_path, "rb") as f:
        parsed = tomllib.load(f)

    name = parsed["package"]["name"]
    version = parsed["package"]["version"]
    dest = vendor_dir / f"{name}-{version}"

    if dest.exists():
        shutil.rmtree(dest)

    copy_crate(ROOT / member_path, dest)

    # Overwrite Cargo.toml with resolved version
    write_cargo_toml(parsed, ws_deps, ROOT, ROOT / member_path, dest / "Cargo.toml")

    # Write dummy .cargo-checksum.json (required by cargo vendor source)
    with open(dest / ".cargo-checksum.json", "w", encoding="utf-8") as f:
        json.dump({"files": {}}, f)

    print(f"  {name}-{version}")


def copy_crate(src, dest):
    """Copy a crate's source to `dest`: the files git tracks or would track
    in it (so nothing .gitignore excludes), else, outside a git checkout,
    everything but target/ and editor/VCS junk."""
    listed = subprocess.run(
        ["git", "-C", str(src), "ls-files", "-z", "--cached", "--others",
         "--exclude-standard"],
        capture_output=True,
    )
    if listed.returncode != 0:
        shutil.copytree(
            src,
            dest,
            ignore=shutil.ignore_patterns(*JUNK),
            ignore_dangling_symlinks=True,
        )
        return
    dest.mkdir(parents=True, exist_ok=True)
    for rel in filter(None, listed.stdout.split(b"\0")):
        rel = Path(os.fsdecode(rel))
        path = src / rel
        # a deleted tracked file, a dangling Emacs lockfile or a submodule
        if not path.is_file() or any(fnmatch(rel.name, p) for p in JUNK):
            continue
        (dest / rel).parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(path, dest / rel)


def find_workspace_root(crate_path):
    """Find the workspace root for a crate by walking up to a [workspace] Cargo.toml."""
    path = crate_path.resolve().parent  # start from parent in case crate_path is a member
    while True:
        cargo_toml = path / "Cargo.toml"
        if cargo_toml.exists():
            with open(cargo_toml, "rb") as f:
                parsed = tomllib.load(f)
            if "workspace" in parsed and "members" in parsed.get("workspace", {}):
                return path
        parent = path.parent
        if parent == path:
            break
        path = parent
    return None


def vendor_external_path_deps(ws_deps, vendor_dir):
    """Vendor workspace deps that reference paths outside the graphix workspace."""
    root_resolved = ROOT.resolve()

    # Collect directly-referenced external path deps
    queue = []
    for name, dep in ws_deps.items():
        if isinstance(dep, dict) and "path" in dep:
            path = (ROOT / dep["path"]).resolve()
            if not path.is_relative_to(root_resolved):
                queue.append(path)

    if not queue:
        return

    # Cache external workspace deps by workspace root
    ext_ws_cache = {}
    vendored = set()

    print("Vendoring external path dependencies...")
    while queue:
        crate_path = queue.pop().resolve()
        if str(crate_path) in vendored:
            continue
        vendored.add(str(crate_path))

        # Find the external workspace root and its deps
        ws_root = find_workspace_root(crate_path)
        if ws_root:
            ws_key = str(ws_root)
            if ws_key not in ext_ws_cache:
                with open(ws_root / "Cargo.toml", "rb") as f:
                    ext_ws_cache[ws_key] = tomllib.load(f).get(
                        "workspace", {}
                    ).get("dependencies", {})
            ext_ws_deps = ext_ws_cache[ws_key]
        else:
            ext_ws_deps = {}

        # Read and vendor the crate
        with open(crate_path / "Cargo.toml", "rb") as f:
            parsed = tomllib.load(f)

        name = parsed["package"]["name"]
        version = parsed["package"]["version"]
        dest = vendor_dir / f"{name}-{version}"

        if dest.exists():
            shutil.rmtree(dest)

        copy_crate(crate_path, dest)
        write_cargo_toml(parsed, ext_ws_deps, ws_root or crate_path, crate_path, dest / "Cargo.toml")
        with open(dest / ".cargo-checksum.json", "w", encoding="utf-8") as f:
            json.dump({"files": {}}, f)
        print(f"  {name}-{version}")

        # Enqueue transitive path deps (skip dev-deps — not needed for building)
        for section in ["dependencies", "build-dependencies"]:
            for dep_val in parsed.get(section, {}).values():
                if isinstance(dep_val, dict) and "path" in dep_val:
                    queue.append((crate_path / dep_val["path"]).resolve())


def main():
    ws_deps, members, patches = read_workspace()
    vendor_dir = ROOT / "vendor"

    # Step 1: cargo vendor for crates.io deps
    print("Running cargo vendor...")
    result = subprocess.run(
        ["cargo", "vendor", "vendor/"],
        cwd=ROOT,
        capture_output=True,
        text=True,
        encoding="utf-8",
        errors="replace",
    )
    if result.returncode != 0:
        print(f"cargo vendor failed:\n{result.stderr}", file=sys.stderr)
        sys.exit(1)

    # Step 2: vendor each workspace member
    print("Vendoring workspace members...")
    for member in members:
        vendor_workspace_member(member, ws_deps, vendor_dir)

    # Step 3: vendor external path deps (e.g. netidx) and
    # [patch.crates-io] path overrides (e.g. a local immutable-chunkmap)
    vendor_external_path_deps({**ws_deps, **patches}, vendor_dir)

    # Step 4: the source replacement, for .cargo/config.toml
    print("""\

# add to .cargo/config.toml to enable
[source.crates-io]
replace-with = "vendored-sources"

[source.vendored-sources]
directory = "vendor"
""")
    print("Done. vendor is ready")


if __name__ == "__main__":
    main()
