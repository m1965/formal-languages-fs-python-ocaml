#!/usr/bin/env python3
"""
plain_benchmarks.py: Computing time of the Python and OCaml notebooks outside of Jupyter (Chapter 5).

Every notebook that exists in python/ and in ocaml/ is converted into one plain source file: all
notebooks and libraries it loads are inserted, graphics, external programs and the display in the
browser are replaced by functions that do nothing.  The Python file is run by CPython, the OCaml file is
compiled to bytecode (ocamlc, the code the notebooks run) and to native code (ocamlopt).

    python3 benchmarks/plain_benchmarks.py PYTHON [COMMIT]

PYTHON is a Python interpreter with larkita, pytunia, graphviz, matplotlib and ipython installed.  OCaml needs the
packages pcre2, yojson and uucp.  Everything happens in a temporary copy, the notebooks are not changed.

"work" is the computing time of the notebook itself: the time for loading libraries and other
notebooks and for starting the process is not included.  "total" is the time of the whole process.
The results (medians in milliseconds) are written to results/plain_benchmarks.json.

If a COMMIT is given, the OCaml notebooks of this commit are measured and the results are written to
results/plain_benchmarks_before.json.  The OCaml notebooks were made faster in January 2027; the paper
compares them with the commit e1bc35c, the last one before these changes.
"""
from __future__ import annotations

import json
import os
import re
import shlex
import shutil
import statistics
import subprocess
import sys
import tempfile
import threading
import time
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
RESULTS = ROOT / "benchmarks" / "results" / "plain_benchmarks.json"
RESULTS_BEFORE = ROOT / "benchmarks" / "results" / "plain_benchmarks_before.json"
RUNS = 7            # runs per program
SLOW_RUNS = 3       # runs of the LR table generators, which need several seconds
WORKERS = 3         # programs that are measured at the same time
SLOW = ("Chapter-10/LR-Table-Generator", "Chapter-10/LR-Table-Generator-Exam")
SETS = "Chapter-01/00-Finite-Sets-and-Dictionaries.ipynb"
PACKAGES = "unix,pcre2,yojson,uucp"
# reads the mathematical symbols and Greek letters of the notebooks
PREPROCESSOR = f"ocaml {shlex.quote(str(ROOT / 'ocaml/tools/unicode_pp.ml'))}"

# Cells that are left out in Python: the first one raises an exception, the second one runs the
# assembler, which is an external program in the OCaml notebook.
SKIP = {("Chapter-02/Regular-Expressions", "matches(parse('a·b'), 'ab')"),
        ("Chapter-13/Compiler", "pytunia.assemble('Primes.jas')")}
# These programs do not exist in the lecture directory or need the students' solution.
SKIP |= {("Chapter-08/Interpreter-Frame", f"main('{name}.sl')") for name in ("factorial", "e", "pi", "solve", "sum-for")}


def code_cells(path: Path) -> list[str]:
    cells = json.loads(path.read_text(encoding="utf-8"))["cells"]
    return ["".join(c["source"]) for c in cells
            if c["cell_type"] == "code" and "raises-exception" not in c["metadata"].get("tags", [])]


def simulated_input(work: Path, notebook: str) -> list[str]:
    "the strings the OCaml notebook passes to simulate_input; Python gets the same input"
    source = "\n".join(code_cells(work / "ocaml" / f"{notebook}.ipynb"))
    return [s for args in re.findall(r"simulate_input \[([^\]]*)\]", source) for s in re.findall(r'"([^"]*)"', args)]


# ------------------------------------------------------------------------------
# OCaml: notebook -> plain file
# ------------------------------------------------------------------------------
ML_TIMER = """let __work = ref 0.0 let __since = ref 0.0 let __depth = ref 1
let __resume () = decr __depth; if !__depth = 0 then __since := Unix.gettimeofday ()
let __pause () = (if !__depth = 0 then __work := !__work +. Unix.gettimeofday () -. !__since); incr __depth;;
"""
ML_END = '\n;;\nlet () = __pause (); flush stdout; Printf.eprintf "\\nWORK %.6f\\n" !__work\n'


def replace_between(s: str, start: str, end: str, new: str) -> str:
    a = s.index(start)
    return s[:a] + new + s[s.index(end, a):]


class OCamlConverter:
    def __init__(self, work: Path):
        self.dir = work / "ocaml"
        self.lib = self.dir / "lib"

    def notebook_library(self) -> str:
        "notebook.ml without graphics, browser output and external programs"
        s = (self.lib / "notebook.ml").read_text()
        s = replace_between(s, "let display mime s =", "let read_file name",
                            'let display (_ : string) (s : string) : unit = ignore s\n'
                            'let display_html s = display "h" s\nlet display_text s = display "t" s\n'
                            'let display_svg s = display "s" s\nlet display_vegalite _ = ()\n')
        s = replace_between(s, "let loaded_notebooks", "(* The toplevel and the format %S", "")
        s = replace_between(s, "let dot_to_svg", '(* run_notebook "X.ipynb"',
                            'let dot_to_svg ?(engine = "dot") (dot : string) : string = ignore (engine, dot); ""\n')
        s = replace_between(s, "let load_css ()", "(* Run the program dot", "let load_css () = ()\n")
        s = replace_between(s, "let shell (cmd", "(* squote s writes", "let shell (_ : string) : unit = ()\n")
        return re.sub(r"(?m)^#install_printer.*$", "", s)

    def library(self, name: str) -> str:
        s = (self.lib / name).read_text()
        if name == "larkita.ml":       # larkita.ml loads its parts with Toploop
            i = s.index("Toploop.use_silently")
            a, b = s.rindex("\nlet () =", 0, i), s.index("\n;;", i) + 3
            parts = [(self.lib / part).read_text() for part in re.findall(r"larkita_\w+\.ml", s[a:b])]
            s = s[:a] + "\n;;\n" + "\n;;\n".join(parts) + "\n;;\n" + s[b + 1:]
            s = re.sub(r"let larkita_dir =\n.*\n.*\n", f'let larkita_dir = "{self.lib}"\n', s)
        return s

    def convert(self, notebook: str) -> str:
        seen = {"nested.ml", "notebook.ml", Path(SETS).name}

        def module(s: str) -> str:
            return "open struct\n" + s + "\n;;\nend"

        def text(s: str, directory: Path) -> str:
            out = []
            for line in s.split("\n"):
                t = line.strip()
                m = re.match(r'(?:let \(\) = )?\(?(load_lib|run_notebook) "([^"]+)"\)?\s*;?;?$', t)
                if m and Path(m[2]).name in seen:
                    out.append(";;")
                elif m:
                    seen.add(Path(m[2]).name)
                    loaded = (module(text(self.library(m[2]), directory)) if m[1] == "load_lib"
                              else book(Path(os.path.normpath(directory / m[2]))))
                    out += [";;\nend;;\nlet () = __pause ();;", loaded, ";;\nlet () = __resume ();;\nopen struct"]
                elif re.match(r"#(use|install_printer|show|require|directory|remove_printer|print)", t) or t.startswith("load_css"):
                    out.append(";;")
                else:
                    out.append(line)
            return "\n".join(out)

        def book(path: Path) -> str:
            return "\n;;\n".join(module(text(c, path.parent)) for c in code_cells(path) if 'Sys.command "open' not in c)

        prelude = [ML_TIMER + self.notebook_library(), book(self.dir / SETS), text((self.lib / "nested.ml").read_text(), self.lib)]
        if (self.lib / "unicode.ml").exists():      # the symbols like ∪; old versions of the notebooks do not use them
            prelude.append(module((self.lib / "unicode.ml").read_text()))
        return "\n;;\n".join(prelude) + "\n;;\nlet () = __resume ();;\n" + book(self.dir / f"{notebook}.ipynb") + ML_END


# ------------------------------------------------------------------------------
# Python: notebook -> plain file
# ------------------------------------------------------------------------------
PY_START = """import time as __time, sys as __sys, os as __os
__work = 0.0; __since = 0.0; __depth = 1
def __resume():
    global __since, __depth
    __depth -= 1
    if __depth == 0: __since = __time.perf_counter()
def __pause():
    global __work, __depth
    if __depth == 0: __work += __time.perf_counter() - __since
    __depth += 1
def display(*a, **k): pass
__inputs = iter(%r)
def input(prompt=''):
    try: return next(__inputs)
    except StopIteration: raise EOFError
def exit(*a): pass
__resume()
"""
PY_END = '\n__pause(); __sys.stdout.flush(); print("\\nWORK %.6f" % __work, file=__sys.stderr)\n'


def convert_python(work: Path, notebook: str) -> str:
    def book(path: Path) -> str:
        name = str(path.relative_to(work / "python"))[:-len(".ipynb")]
        out = []
        for cell in code_cells(path):
            if any(name == n and marker in cell for n, marker in SKIP):
                continue
            for line in cell.split("\n"):
                t = line.strip()
                indent = line[:len(line) - len(line.lstrip())]
                run = re.match(r'%run\s+"?([^"]+\.ipynb)', t)
                cd = re.match(r"%cd\s+(\S+)", t)
                if run:
                    out += ["__pause()", book(Path(os.path.normpath(path.parent / run[1]))), "__resume()"]
                elif cd:
                    out.append(f"{indent}__os.chdir({cd[1]!r})")
                elif re.match(r"%(%\w+|load_ext|run|autoreload|matplotlib|reload_ext|unload)|!|\w+\?$", t):
                    out.append(indent + "pass")
                elif re.match(r"(import|from) [\w.]+", line) and line.count("(") == line.count(")") and '"""' not in line:
                    out += ["__pause()", line, "__resume()"]
                else:
                    out.append(line)
        return "\n".join(out)

    body = book(work / "python" / f"{notebook}.ipynb")
    future = "\n".join(sorted(set(re.findall(r"(?m)^from __future__ .*$", body))))
    body = re.sub(r"(?m)^from __future__ .*$", "pass", body)
    return future + "\n" + PY_START % (simulated_input(work, notebook),) + body + PY_END


# ------------------------------------------------------------------------------
# Larger inputs: name -> (notebook that defines the functions, OCaml code, Python code)
# Each pair computes the same result, which is printed after RES.
# ------------------------------------------------------------------------------
def minimize_input(n: int) -> tuple[str, str, str]:
    "a DFA with n states that is already minimal: a leads to the next state, b back to the first"
    ml = f"""let () =
  let n = {n} in
  let d = List.concat (List.init n (fun i -> [((i, 'a'), (i+1) mod n); ((i, 'b'), 0)])) in
  let r = minimize {{ states = FSet.of_list (List.init n Fun.id); sigma = FSet.of_list ['a'; 'b'];
                     delta = Dict.of_list d; start = 0; accepting = FSet.of_list [n-1] }} in
  Printf.printf "RES %d\\n" (FSet.cardinal r.states)"""
    py = f"""n = {n}
d = {{}}
for i in range(n):
    d[i, 'a'] = (i+1) % n; d[i, 'b'] = 0
print('RES', len(minimize((set(range(n)), {{'a', 'b'}}, d, 0, {{n-1}}))[0]))"""
    return "Chapter-04-05/07-Minimize", ml, py


def expression_input(notebook: str, n: int) -> tuple[str, str, str]:
    "parse an arithmetic expression with n summands and count the leaves of the syntax tree"
    ml = f"""let () =
  let tree = parse ("1" ^ String.concat "" (List.init {n} (fun _ -> " + 2 * (3 - 1)"))) in
  let rec size t = (match t with Leaf _ -> 1 | Node l -> List.fold_left (fun n c -> n + size c) 0 l) in
  Printf.printf "RES %d\\n" (size tree)"""
    py = f"""__sys.setrecursionlimit(100000)
def __size(t): return sum(map(__size, t)) if isinstance(t, tuple) else 1
print("RES", __size(parse("1" + " + 2 * (3 - 1)" * {n})))"""
    return notebook, ml, py


NFA_ML = """let () =
  let k = 10 in
  let d = ((0, Sym 'a'), FSet.of_list [0; 1]) :: ((0, Sym 'b'), FSet.of_list [0]) ::
    List.concat (List.init (k - 1) (fun i -> [((i+1, Sym 'a'), FSet.of_list [i+2]); ((i+1, Sym 'b'), FSet.of_list [i+2])])) in
  let r = nfa2dfa { states = FSet.of_list (List.init (k+1) Fun.id); sigma = FSet.of_list ['a'; 'b'];
                    delta = Dict.of_list d; start = 0; accepting = FSet.of_list [k] } in
  Printf.printf "RES %d\\n" (FSet.cardinal r.states)"""
NFA_PY = """k = 10
d = {(0, 'a'): {0, 1}, (0, 'b'): {0}}
for i in range(1, k):
    d[i, 'a'] = {i+1}; d[i, 'b'] = {i+1}
print('RES', len(nfa2dfa((set(range(k+1)), {'a', 'b'}, d, 0, {k}))[0]))"""
SCAN_ML = """let () =
  let text = String.concat "\\n" (List.init 5000 (fun _ -> "3 + 4 * 10 + 17 * (20 - 5)")) in
  Printf.printf "RES %d\\n" (Seq.length (tokenize text))"""
SCAN_PY = """print("RES", sum(1 for _ in tokenize("\\n".join(["3 + 4 * 10 + 17 * (20 - 5)"] * 5000))))"""

INPUTS = {"scanner-5000": ("Chapter-03/01-RegExp-Scanner", SCAN_ML, SCAN_PY),
          "nfa2dfa-1024": ("Chapter-04-05/01-NFA-2-DFA", NFA_ML, NFA_PY),
          "ebnf-parser-1000": expression_input("Chapter-06/2-EBNF-Parser-AST", 1000),
          "larkita-600": expression_input("Chapter-07/02-Differentiator", 600)}
INPUTS |= {f"minimize-{n}": minimize_input(n) for n in (10, 17, 20, 40, 80)}

# Variants of the OCaml code: name -> (programs, replacements)
VARIANTS = {
    # minimize as it was before January 2027: the set pairs is searched with FSet.mem
    "set-lookup": ([f"minimize-{n}" for n in (10, 17, 20, 40)],
                   [("  let separable = FSet.to_list pairs |> List.map (fun pair -> (pair, ())) |> Dict.of_list in\n  let open FSet in", "  let open FSet in"),
                    ("if Dict.mem (Dict.find (q1, c) δ, Dict.find (q2, c) δ) separable then", "if mem (Dict.find (q1, c) δ, Dict.find (q2, c) δ) pairs then")]),
    # PCRE2 checks before every match whether the whole text is valid UTF-8, as it did before January 2027
    "utf-check": (["scanner-5000", "Chapter-03/02-Regexp-Tutorial", "ebnf-parser-1000", "Chapter-04-05/10-Test-Equivalence"],
                     [("if s == !checked && starts_character s pos then", "if false then")]),
    # the LR generators search all grammar rules for the rules of a variable, as the Python version does
    "all-rules": (list(SLOW), [("(Dict.get c [] g.rules_of)", "g.rules")]),
}


# ------------------------------------------------------------------------------
# Compiling and measuring
# ------------------------------------------------------------------------------
def identifier(name: str) -> str:
    return "p_" + re.sub(r"\W", "_", name)


def compile_ocaml(directory: Path, ident: str) -> str:
    "compile ident.ml to bytecode and to native code, return the error message"
    for compiler, prefix in (("ocamlc", "byte"), ("ocamlopt", "native")):
        unit = f"{prefix}_{ident}"
        shutil.copy(directory / f"{ident}.ml", directory / f"{unit}.ml")
        (directory / f"{unit}.mli").write_text("")
        r = subprocess.run(["ocamlfind", compiler, "-pp", PREPROCESSOR, "-w", "-a", "-thread", "-package", PACKAGES, "-linkpkg",
                            f"{unit}.mli", f"{unit}.ml", "-o", f"{unit}.exe"], cwd=directory, capture_output=True, text=True)
        if r.returncode:
            return r.stderr.strip().splitlines()[-1]
    return ""


def main() -> None:
    python = os.path.abspath(sys.argv[1])
    commit = sys.argv[2] if len(sys.argv) > 2 else None
    env = {**os.environ, "MPLBACKEND": "Agg"}
    work = Path(tempfile.mkdtemp(prefix="plain-benchmarks-")).resolve()
    for language in ("python", "ocaml"):
        if language == "ocaml" and commit:
            archive = subprocess.run(["git", "archive", commit, "ocaml"], cwd=ROOT, check=True, capture_output=True).stdout
            subprocess.run(["tar", "-x", "-C", str(work)], input=archive, check=True)
            continue
        shutil.copytree(ROOT / language, work / language, ignore=shutil.ignore_patterns(".ipynb_checkpoints", "__pycache__"))
    notebooks = sorted({str(p.relative_to(work / "ocaml"))[:-6] for p in (work / "ocaml").glob("Chapter*/*.ipynb")}
                       & {str(p.relative_to(work / "python"))[:-6] for p in (work / "python").glob("Chapter*/*.ipynb")})
    ocaml = OCamlConverter(work)
    directories, variant_names = {}, {}

    def write(name: str, notebook: str, ml: str, py: str | None) -> None:
        directories[name] = os.path.dirname(notebook)
        (work / "ocaml" / directories[name] / f"{identifier(name)}.ml").write_text(ml)
        if py is not None:
            (work / "python" / directories[name] / f"{identifier(name)}.py").write_text(py)

    for name in notebooks:
        write(name, name, ocaml.convert(name), convert_python(work, name))
    for name, (notebook, ml, py) in INPUTS.items():
        a, b = ocaml.convert(notebook), convert_python(work, notebook)
        if "Σ" in a:      # the fields of the finite state machines have Greek names; old versions call them sigma and delta
            ml = ml.replace("sigma =", "Σ =").replace("delta =", "δ =")
        a = a[:-len(ML_END)] + "\n;;\nlet () = __work := 0.0; __since := Unix.gettimeofday ();;\n" + ml + ML_END
        b = b[:-len(PY_END)] + "\n__work = 0.0; __since = __time.perf_counter()\n" + py + PY_END
        write(name, notebook, a, b)
    for variant, (names, replacements) in ({} if commit else VARIANTS).items():
        for name in names:
            source = (work / "ocaml" / directories[name] / f"{identifier(name)}.ml").read_text()
            for old, new in replacements:
                assert source.count(old) == 1, (variant, name, old)
                source = source.replace(old, new)
            key = f"{name} ({variant})"
            variant_names[key] = name
            write(key, INPUTS[name][0] if name in INPUTS else name, source, None)

    names = list(directories)
    with ThreadPoolExecutor(8) as pool:
        errors = dict(zip(names, pool.map(lambda n: compile_ocaml(work / "ocaml" / directories[n], identifier(n)), names)))
    failed = {n: e for n, e in errors.items() if e}
    print(len(notebooks), "notebooks, not compiled:", failed, flush=True)

    # Notebooks write files like precedence.out, so only one program at a time may run in a directory.
    locks: dict = {}

    def run(job: tuple[str, str]) -> tuple[float, float, str]:
        name, kind = job
        ident = identifier(name)
        directory = work / ("python" if kind == "python" else "ocaml") / directories[name]
        command = {"python": [python, f"{ident}.py"], "toplevel": ["ocaml", "-w", "-a", f"top_{ident}.ml"]}.get(kind, [f"./{kind}_{ident}.exe"])
        with locks.setdefault(directory, threading.Lock()):
            start = time.perf_counter()
            r = subprocess.run(command, cwd=directory, env=env, stdin=subprocess.DEVNULL, capture_output=True, text=True, errors="replace")
            total = time.perf_counter() - start
        m = re.search(r"^WORK ([\d.]+)", r.stderr, re.M)
        if r.returncode or not m:
            raise RuntimeError(f"{job}: {r.stderr[-600:]}")
        result = re.findall(r"^RES (\d+)", r.stdout, re.M)
        return float(m[1]) * 1000, total * 1000, result[-1] if result else ""

    def measure(jobs: list[tuple[str, str]]) -> dict:
        samples: dict = {}
        with ThreadPoolExecutor(WORKERS) as pool:
            for job, sample in zip(jobs, pool.map(run, jobs)):
                samples.setdefault(job, []).append(sample)
        return samples

    def trial(name: str) -> str:
        "run every version of a program once and return the error message of the first one that fails"
        try:
            for kind in ("byte", "native") if name in variant_names else ("python", "byte", "native"):
                run((name, kind))
            return ""
        except RuntimeError as error:
            return str(error)

    candidates = [n for n in names if n not in failed and not n.startswith(SLOW)]
    with ThreadPoolExecutor(8) as pool:
        errors = dict(zip(candidates, pool.map(trial, candidates)))
    for name, error in errors.items():
        if error:
            failed[name] = error
            print("left out:", error, flush=True)
    usable = [n for n in names if n not in failed]
    jobs = [(n, kind) for i in range(RUNS) for n in usable if i < SLOW_RUNS or not n.startswith(SLOW)
            for kind in ("python", "byte", "native") if kind != "python" or n not in variant_names]
    samples = measure(jobs)
    print("measured", len(jobs), "runs", flush=True)

    # The same files in the toplevel, to check that compiled bytecode stands for the notebooks.
    def median(name: str, kind: str, i: int = 0) -> float:
        return statistics.median(s[i] for s in samples[name, kind])

    noticeable = [n for n in notebooks if n not in failed and max(median(n, "python"), median(n, "byte")) >= 1]
    for n in noticeable:
        directory = work / "ocaml" / directories[n]
        source = (directory / f"{identifier(n)}.ml").read_text()
        (directory / f"top_{identifier(n)}.ml").write_text('#use "topfind";;\n#require "unix,pcre2,yojson,uucp";;\n' + source)
    samples |= measure([(n, "toplevel") for _ in range(SLOW_RUNS) for n in noticeable])

    report: dict = {"notebooks": {}, "inputs": {}, "variants": {}}
    for (name, kind), values in samples.items():
        group = "variants" if name in variant_names else "inputs" if name in INPUTS else "notebooks"
        work_ms = [v[0] for v in values]
        report[group].setdefault(name, {})[kind] = {
            "work": round(statistics.median(work_ms), 3), "min": round(min(work_ms), 3), "max": round(max(work_ms), 3),
            "total": round(statistics.median(v[1] for v in values), 2), "runs": len(values), "result": values[0][2]}
    for name, kinds in report["inputs"].items():
        assert len({k["result"] for k in kinds.values()}) == 1, (name, kinds)
    version = subprocess.run([python, "-c", "import platform; print(platform.python_version())"], capture_output=True, text=True).stdout.strip()
    report["setup"] = {"python": version, "ocaml": subprocess.run(["ocamlfind", "ocamlopt", "-version"], capture_output=True, text=True).stdout.strip(),
                       "runs": RUNS, "slow_runs": SLOW_RUNS, "workers": WORKERS, "common_notebooks": len(notebooks), "left_out": failed,
                       "ocaml_commit": commit or "working tree"}
    results = RESULTS_BEFORE if commit else RESULTS
    results.write_text(json.dumps(report, indent=1, ensure_ascii=False) + "\n")
    shutil.rmtree(work)
    print("written to", results)


if __name__ == "__main__":
    main()
