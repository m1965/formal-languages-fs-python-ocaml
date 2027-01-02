#!/usr/bin/env python3
"""
build_libs.py: Translates the libraries in lib to bytecode, so that the notebooks load them in a few ms.

    python3 tools/build_libs.py        (needs the program ocamlfind of the opam switch the kernel uses)

For every library x.ml, the directory lib/_build/VERSION contains the compiled unit nb_x.cmo and a script x.ml that loads
the packages and the unit, opens the unit, and installs the printers.  nb.ml uses these scripts as long as they are
newer than all sources; otherwise, it loads the sources as before.  Run this script again after changing a library.
"""
import json, re, shlex, shutil, subprocess, sys
from pathlib import Path

LIB = Path(__file__).resolve().parent.parent / "lib"
SETS = LIB.parent / "Chapter-01/00-Finite-Sets-and-Dictionaries.ipynb"
PACKAGES = "jupyter.notebook,yojson,unix,pcre2,uucp"
# in the order of loading; every library can use the ones in front of it that nb.ml loads
LIBRARIES = ["short_names", "notebook", "sets", "nested", "unicode_syntax", "unicode", "regex", "graphviz", "html5", "larkita"]
BASE = ["notebook", "sets", "nested"]
# unicode.ml contains mathematical symbols, which ocamlc can only read with this preprocessor
PREPROCESSOR = f"ocaml {shlex.quote(str(LIB.parent / 'tools/unicode_pp.ml'))}"


def sets_source() -> str:
    "the definitions of FSet and Dict from the notebook of chapter 1, without the examples"
    cells = ["".join(c["source"]) for c in json.loads(SETS.read_text(encoding="utf-8"))["cells"]
             if c["cell_type"] == "code" and "raises-exception" not in c["metadata"].get("tags", [])]
    out = []
    for s in cells:
        if re.search(r"(?m)^(module|let max_shown)", s):
            # a file may define a module only once, but a structure may hide an older definition
            out.append(s if re.search(r"(?m)^module (type|FSet |Dict )", s) else "open struct\n" + s + "\nend")
    return "\n;;\n".join(out)


def source(name: str) -> str:
    if name == "sets":
        return sets_source()
    s = (LIB / f"{name}.ml").read_text(encoding="utf-8")
    if name == "larkita":                    # larkita.ml loads its parts itself
        i = s.index("Toploop.use_silently")
        a, b = s.rindex("\nlet () =", 0, i), s.index("\n;;", i)
        parts = [(LIB / part).read_text(encoding="utf-8") for part in re.findall(r"larkita_\w+\.ml", s[a:b])]
        s = s[:a] + "\n;;\n" + "\n;;\n".join(parts) + s[b:]
        s = re.sub(r"(?m)^let larkita_dir =\n.*\n.*\n", "", s)
        s = re.sub(r"(?m)^let \(\) = Larkita_grammar\.grammars_dir.*\n", "", s)
    return s


def main() -> None:
    version = subprocess.run(["ocamlfind", "ocamlc", "-version"], capture_output=True, text=True, check=True).stdout.strip()
    build = LIB / "_build" / version
    shutil.rmtree(build, ignore_errors=True)
    build.mkdir(parents=True)
    for name in LIBRARIES:
        s = source(name)
        directives = re.findall(r"(?m)^#(require|install_printer) (.*?)(?:;;)?\s*$", s)
        (build / f"nb_{name}.ml").write_text(re.sub(r"(?m)^#.*$", "", s), encoding="utf-8")
        opened = [x for b in (BASE[:BASE.index(name)] if name in BASE else [] if name == "short_names" else BASE) for x in ("-open", f"Nb_{b}")]
        r = subprocess.run(["ocamlfind", "ocamlc", "-g", "-w", "-a", "-package", PACKAGES, "-I", "+compiler-libs",
                            *opened, *(["-pp", PREPROCESSOR] if name == "unicode" else []), "-c", f"nb_{name}.ml"], cwd=build, capture_output=True, text=True)
        if r.returncode:
            shutil.rmtree(build)
            sys.exit(f"{name}: {r.stderr}")
        script = [f"#require {x};;" for d, x in directives if d == "require"]
        script.append(f'#load "nb_{name}.cmo";;')
        if name != "short_names":
            script.append(f"open Nb_{name};;")
        if name == "larkita":
            script.append('let () = Larkita_grammar.grammars_dir := Filename.concat lib_dir "grammars";;')
        script += [f"#install_printer {x};;" for d, x in directives if d == "install_printer"]
        (build / f"{name}.ml").write_text("\n".join(script) + "\n")
    (build / "stamp").write_text("")
    print("compiled", ", ".join(LIBRARIES), "for OCaml", version)


if __name__ == "__main__":
    main()
