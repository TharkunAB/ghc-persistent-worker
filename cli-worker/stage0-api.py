#!/usr/bin/env python3
"""Build or check a separate static Stage0 GHC API with CPP cache hooks."""

import argparse
from hashlib import file_digest
import json
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import tempfile


UNIT = "ghc-10.1-inplace"
ARCHIVE = f"libHS{UNIT}.a"
MODULES = ("SysTools/Cpp", "Driver/Pipeline/Execute", "Driver/MakeFile")
BOOT_SOURCE = "Driver/Pipeline.hs-boot"


def sha256(path):
    """Hash a file without retaining it in memory."""
    with path.open("rb") as stream:
        return file_digest(stream, "sha256").hexdigest()


def input_digests(compiler, bootstrap, base_archive):
    """Identify the retained toolchain and original link archive."""
    return {
        "compiler_sha256": sha256(compiler),
        "bootstrap_sha256": sha256(bootstrap),
        "base_archive_sha256": sha256(base_archive),
    }


def artifacts(root):
    """Identify the archive, installed interfaces and registration."""
    files = [root / ARCHIVE, root / "package.conf.d" / f"{UNIT}.conf",
             root / "package.conf.d" / "package.cache"]
    files.extend(path for path in (root / "imports").rglob("*") if path.is_file())
    files.extend(path for path in (root / "package.conf.d").glob("*.conf") if path not in files)
    return {str(path.relative_to(root)): sha256(path) for path in sorted(files)}


def run(*args, capture=False):
    """Run a build tool and optionally capture standard output."""
    return subprocess.run(args, text=True, check=True,
                          stdout=subprocess.PIPE if capture else None).stdout


def build(root, compiler, bootstrap, source):
    """Install the three replacement modules using the matching installed ABI."""
    if compiler.name != "ghc" or compiler.parent.parent.name != "stage0":
        raise ValueError("expected a retained Hadrian stage0/bin/ghc")
    stage0 = compiler.parent.parent
    base_db = stage0 / "lib" / "package.conf.d"
    pkg = bootstrap.with_name("ghc-pkg")
    pkg_args = (pkg, "--no-user-package-db", f"--global-package-db={base_db}")

    def field(name):
        return shlex.split(run(*pkg_args, "field", "--unit-id", UNIT,
                               name, "--simple-output", capture=True))

    [base_library] = field("library-dirs")
    [base_imports] = field("import-dirs")
    base_archive = Path(base_library) / ARCHIVE
    inputs = input_digests(compiler, bootstrap, base_archive)
    [rts_headers] = (stage0.parent / "stage1" / "lib").glob("*/rts-*/include")
    patched = [f"{module}.hi" for module in MODULES]
    imports = root / "imports"
    for path in Path(base_imports).rglob("*.hi"):
        relative = path.relative_to(base_imports)
        if any(relative == Path("GHC", name) for name in patched):
            continue
        link = imports / relative
        link.parent.mkdir(parents=True, exist_ok=True)
        link.symlink_to(path)
    sources = [source / "compiler" / "GHC" / name
               for name in [BOOT_SOURCE, *(f"{module}.hs" for module in MODULES)]]
    source_digests = {str(path.relative_to(source)): sha256(path) for path in sources}
    revision = run("git", "-C", source, "rev-parse", "HEAD", capture=True).strip()
    flags = [
        "-package-env", "-", "-clear-package-db", "-package-db", base_db,
        "-hide-all-packages", *(f"-package-id={dep}" for dep in field("depends")),
        "-XGHC2024", "-XNoImplicitPrelude", "-O1", "-fobject-determinism",
        "-this-unit-id", UNIT, "-i", "-i" + str(imports), f"-hidir={imports}",
        "-I" + str(rts_headers), "-fforce-recomp",
    ]
    # The install omits this boot interface. Rebuild it to compile Execute,
    # without putting the boot object in the archive.
    with tempfile.TemporaryDirectory(dir=root) as temporary:
        objects = Path(temporary)
        run(bootstrap, *flags, f"-odir={objects}", "-c", sources[0])
        replacements = []
        for name, path in zip(MODULES, sources[1:], strict=True):
            obj = objects / (Path(name).name + ".o")
            interface = imports / "GHC" / (name + ".hi")
            interface.parent.mkdir(parents=True, exist_ok=True)
            run(bootstrap, *flags, f"-odir={objects}", "-c", path, "-o", obj, "-ohi", interface)
            replacements.append(obj)
        members = run("ar", "t", base_archive, capture=True).splitlines()
        if any(members.count(obj.name) != 1 for obj in replacements):
            raise ValueError("expected one original member for each replacement")
        archive = root / ARCHIVE
        shutil.copyfile(base_archive, archive)
        run("ar", "rD", archive, *replacements)

    local_db = root / "package.conf.d"
    local_db.mkdir()
    registration = (base_db / f"{UNIT}.conf").read_text().replace("${pkgroot}", str(stage0 / "lib"))
    for name, directory in (("import-dirs", imports), ("library-dirs", root)):
        registration, count = re.subn(
            rf"^{name}:[ \t]*(?:\n[ \t]+)?[^\n]+$",
            lambda _: f"{name}: {json.dumps(str(directory))}",
            registration, flags=re.MULTILINE,
        )
        if count != 1:
            raise ValueError(f"expected one {name} field in the Stage0 registration")
    (local_db / f"{UNIT}.conf").write_text(registration)
    run(*pkg_args, f"--package-db={local_db}", "recache")
    if inputs != input_digests(compiler, bootstrap, base_archive) or any(
        sha256(source / path) != digest for path, digest in source_digests.items()
    ):
        raise ValueError("Stage0 inputs changed while building the companion")
    manifest = {"version": 1, **inputs, "source_revision": revision,
                "sources": source_digests, "flags": list(map(str, flags)),
                "files": artifacts(root)}
    (root / "manifest.json").write_text(json.dumps(manifest, indent=2, sort_keys=True) + "\n")


def verify(root, compiler, bootstrap, base_archive):
    """Check that the API files match their recorded build and target."""
    manifest = json.loads((root / "manifest.json").read_text())
    inputs = input_digests(compiler, bootstrap, base_archive)
    if manifest["version"] != 1 or any(manifest[key] != value for key, value in inputs.items()):
        raise ValueError("Stage0 toolchain does not match the API companion")
    if manifest["files"] != artifacts(root):
        raise ValueError("Stage0 API companion files changed")


def main():
    """Run the selected companion build command."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=("build", "verify"))
    parser.add_argument("companion", type=Path)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("bootstrap", type=Path)
    parser.add_argument("source_or_base_archive", type=Path)
    args = parser.parse_args()
    root, compiler, bootstrap, extra = (
        path.resolve() for path in
        (args.companion, args.compiler, args.bootstrap, args.source_or_base_archive)
    )
    if args.action == "verify":
        verify(root, compiler, bootstrap, extra)
        return
    root.mkdir(mode=0o700)
    try:
        (root / "imports").mkdir()
        build(root, compiler, bootstrap, extra)
    except BaseException:
        shutil.rmtree(root)
        raise


if __name__ == "__main__":
    main()
