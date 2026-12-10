"""One emitter and runner per system.

Each system writes a model in its own syntax into a case directory, runs
it under a time limit, and returns (status, seconds, answer, extra). The
answer is the query's probability, or for Souffle 1.0/0.0 for whether
the query tuple is derived. Binaries come from the environment that
setup.sh writes, so local and CI runs use the same ones.
"""

import csv
import json
import os
import re
import shutil
import subprocess
import time

from suites import Var

HERE = os.path.dirname(os.path.abspath(__file__))
TIMEOUT = 10
COMPILE_TIMEOUT = 120


def bench_home():
    return os.environ.get("PROBALOG_BENCH_HOME", os.path.expanduser("~/.cache/probalog-bench"))


def load_env():
    """The variables setup.sh exported, without needing to source it."""
    path = os.path.join(bench_home(), "env.sh")
    env = {}
    if os.path.exists(path):
        with open(path) as f:
            for line in f:
                m = re.match(r'export (\w+)="(.*)"$', line.strip())
                if m:
                    env[m.group(1)] = m.group(2)
    return env


ENV = load_env()


def prepend(env, var, value):
    if value:
        env[var] = value + (":" + env[var] if env.get(var) else "")


def tool_env(*libs):
    """The environment for a system built against setup.sh's toolchain:
    its binaries, libraries and headers ahead of the system's."""
    env = dict(os.environ)
    prepend(env, "PATH", ENV.get("BENCH_PATH", ""))
    for lib in (ENV.get("BENCH_LIB", ""), *libs):
        prepend(env, "LD_LIBRARY_PATH", lib)
        prepend(env, "LIBRARY_PATH", lib)
    prepend(env, "CPATH", ENV.get("BENCH_INCLUDE", ""))
    return env


def tool(name, default):
    return os.environ.get(name) or ENV.get(name) or default


def timed(cmd, timeout=TIMEOUT, cwd=None, env=None):
    t0 = time.perf_counter()
    try:
        r = subprocess.run(cmd, capture_output=True, text=True, timeout=timeout,
                           cwd=cwd, env=env)
    except subprocess.TimeoutExpired:
        return "timeout", None, ""
    except OSError:
        return "not found", None, ""
    elapsed = time.perf_counter() - t0
    if r.returncode != 0:
        return "error", None, (r.stdout + r.stderr).strip()[-1000:]
    return "ok", elapsed, r.stdout


def version(cmd, pattern=None):
    try:
        out = subprocess.run(cmd, capture_output=True, text=True, timeout=30, env=tool_env())
    except (OSError, subprocess.TimeoutExpired):
        return None
    lines = [l.strip() for l in (out.stdout + out.stderr).splitlines() if l.strip()]
    if pattern:
        lines = [l for l in lines if re.search(pattern, l)]
    return lines[0] if out.returncode == 0 and lines else None


# --------------------------------------------------------------------------
# Syntax

def lower(pred):
    return pred.lower()


def term_probalog(t):
    if isinstance(t, Var):
        return str(t)
    return f'"{t}"' if isinstance(t, str) else str(t)


def term_prolog(t):
    if isinstance(t, Var):
        return str(t).upper()
    if isinstance(t, str):
        return t if re.fullmatch(r"[a-z][A-Za-z0-9_]*", t) else "'" + t.replace("'", "\\'") + "'"
    return str(t)


def term_souffle(t):
    if isinstance(t, Var):
        return str(t)
    return f'"{t}"' if isinstance(t, str) else str(t)


def render(a, name, term):
    if not a[1] and term is term_prolog:
        return name(a[0])
    return f"{name(a[0])}({', '.join(term(t) for t in a[1])})"


def probalog_source(m, certain=False):
    out = ["#lang probalog"]
    for pred, args, pr in m.facts:
        fact = render((pred, args), str, term_probalog)
        out.append(f"{fact}." if certain or pr == 1 else f"{fact} :: {pr}.")
    for head, body in m.rules:
        out.append(f"{render(head, str, term_probalog)} :- "
                   + ", ".join(render(a, str, term_probalog) for a in body) + ".")
    out += [f"? {render(q, str, term_probalog)}." for q in queries(m)]
    return "\n".join(out) + "\n"


def prolog_clauses(m):
    out = []
    for pred, args, pr in m.facts:
        fact = render((pred, args), lower, term_prolog)
        out.append(f"{fact}." if pr == 1 else f"{pr}::{fact}.")
    for head, body in m.rules:
        out.append(f"{render(head, lower, term_prolog)} :- "
                   + ", ".join(render(a, lower, term_prolog) for a in body) + ".")
    return out


def souffle_decls(m):
    return [f".decl {lower(pred)}({', '.join(f'a{i}:{t}' for i, t in enumerate(ts))})"
            for pred, ts in m.types.items()]


def souffle_rules(m):
    return [f"{render(head, lower, term_souffle)} :- "
            + ", ".join(render(a, lower, term_souffle) for a in body) + "."
            for head, body in m.rules]


def queries(m):
    """A model's query atoms: one, or a list. A system's answer for a list
    is the sum of their probabilities."""
    return m.query if isinstance(m.query, list) else [m.query]


def query_tuple(q):
    return tuple(str(t) for t in q[1])


def total(xs):
    return None if not xs or None in xs else sum(xs)


def probalog_line(line):
    """#t / #f, or the probability that the queried fact holds."""
    m = re.search(r"#t ([0-9.eE+-]+)", line)
    if m:
        return float(m.group(1))
    if line.endswith(": #t"):
        return 1.0
    if line.endswith(": #f"):
        return 0.0
    return None


def probalog_answer(out, n=1):
    """The sum over the last n answer lines."""
    lines = (out or "").strip().splitlines()[-n:]
    return total([probalog_line(l) for l in lines]) if len(lines) == n else None


def prolog_answers(out, n):
    """The sum of the last n `atom: p` lines of ProbLog or tddlog."""
    hits = [re.search(r":\s*([0-9.eE+-]+)\s*$", l) for l in (out or "").strip().splitlines()]
    ps = [float(h.group(1)) for h in hits if h][-n:]
    return total(ps) if len(ps) == n else None


def prolog_queries(m):
    return [f"query({render(q, lower, term_prolog)})." for q in queries(m)]


def all_floats(text, n):
    ps = []
    for line in (text or "").splitlines():
        try:
            ps.append(float(line.strip()))
        except ValueError:
            continue
    return total(ps[-n:]) if len(ps) >= n else None


def failure(status, out):
    return dict(detail=out[-500:]) if status == "error" else {}


# --------------------------------------------------------------------------
# Systems

class System:
    name = None

    def available(self):
        return None

    def run(self, m, case_dir):
        raise NotImplementedError


class Probalog(System):
    def __init__(self, certain=False):
        self.certain = certain
        self.name = "probalog-certain" if certain else "probalog"
        self.racket = tool("RACKET", "racket")

    def available(self):
        return version([self.racket, "-e", "(display (version))"])

    def run(self, m, case_dir):
        path = os.path.join(case_dir, f"{self.name}.rkt")
        with open(path, "w") as fh:
            fh.write(probalog_source(m, self.certain))
        status, t, out = timed([self.racket, path])
        return status, t, probalog_answer(out, len(queries(m))) if status == "ok" else None, failure(status, out)


class ProbLog(System):
    name = "problog"

    def __init__(self):
        self.bin = tool("PROBLOG", "problog")
        # The interpreter of ProbLog's own environment, next to its command.
        python = os.path.join(os.path.dirname(self.bin), "python")
        self.cmd = ([python, os.path.join(HERE, "run-problog.py")]
                    if os.path.exists(python) else [self.bin])

    def available(self):
        return version([*self.cmd, "--version"])

    def run(self, m, case_dir):
        path = os.path.join(case_dir, "problog.pl")
        with open(path, "w") as fh:
            fh.write("\n".join(prolog_clauses(m) + prolog_queries(m)) + "\n")
        status, t, out = timed([*self.cmd, "-k", "sdd", path])
        if status != "ok":
            return status, None, None, failure(status, out)
        return status, t, prolog_answers(out, len(queries(m))), {}


class TddLog(System):
    name = "tddlog"

    def __init__(self):
        self.bin = tool("TDDLOG", shutil.which("tddlog") or os.path.expanduser("~/.cargo/bin/tddlog"))

    def available(self):
        return version([self.bin, "--version"], r"tddlog")

    def run(self, m, case_dir):
        path = os.path.join(case_dir, "tddlog.pl")
        with open(path, "w") as fh:
            fh.write("\n".join(prolog_clauses(m) + prolog_queries(m)) + "\n")
        status, t, out = timed([self.bin, "--precision", "15", path])
        if status != "ok":
            return status, None, None, failure(status, out)
        return status, t, prolog_answers(out, len(queries(m))), {}


class Pita(System):
    name = "pita"

    def __init__(self):
        self.bin = tool("SWIPL", "swipl")
        self.packs = tool("CPLINT_PACKS", "")
        self.env = tool_env()

    def attach(self):
        return f"attach_packs('{self.packs}', [])," if self.packs else ""

    def available(self):
        ok = subprocess.run([self.bin, "-g", f"{self.attach()}use_module(library(pita))", "-t", "halt"],
                            capture_output=True, env=self.env).returncode == 0 if shutil.which(self.bin) or os.path.exists(self.bin) else False
        return version([self.bin, "--version"]) if ok else None

    def run(self, m, case_dir):
        path = os.path.join(case_dir, "pita.pl")
        with open(path, "w") as fh:
            fh.write("\n".join([":- use_module(library(pita)).", ":- pita.", ":- begin_lpad."]
                               + prolog_clauses(m) + [":- end_lpad."]) + "\n")
        each = ", ".join(f"((prob({render(q, lower, term_prolog)},P{i})->true;P{i}=0.0), format('~w~n',[P{i}]))"
                         for i, q in enumerate(queries(m)))
        goal = f"{self.attach()}consult('{path}'), {each}"
        status, t, out = timed([self.bin, "-g", goal, "-t", "halt"], env=self.env)
        return status, t, all_floats(out, len(queries(m))) if status == "ok" else None, failure(status, out)


class Souffle(System):
    name = "souffle"

    def __init__(self):
        self.bin = tool("SOUFFLE", "souffle")

    def available(self):
        return version([self.bin, "--version"], r"[Vv]ersion")

    def run(self, m, case_dir):
        path = os.path.join(case_dir, "souffle.dl")
        out_dir = os.path.join(case_dir, "souffle-out")
        os.makedirs(out_dir, exist_ok=True)
        qrels = sorted({lower(q[0]) for q in queries(m)})
        lines = souffle_decls(m) + [f".output {r}" for r in qrels]
        lines += [f"{render((pred, args), lower, term_souffle)}." for pred, args, _ in m.facts]
        lines += souffle_rules(m)
        with open(path, "w") as fh:
            fh.write("\n".join(lines) + "\n")
        status, t, out = timed([self.bin, "-D", out_dir, path], env=tool_env())
        if status != "ok":
            return status, None, None, failure(status, out)
        tuples = {}
        for r in qrels:
            with open(os.path.join(out_dir, f"{r}.csv")) as fh:
                # a true nullary relation is written as the line "()"
                tuples[r] = {() if row == ["()"] else tuple(row)
                             for row in csv.reader(fh, delimiter="\t") if row}
        answer = sum(1.0 if query_tuple(q) in tuples[lower(q[0])] else 0.0 for q in queries(m))
        return status, t, answer, {}


PSOUFFLE_ANSWER = re.compile(r"^(\w+)\((.*)\)\s*:\s*([0-9.eE+-]+)\s*$")


class PSouffle(System):
    name = "psouffle"

    def __init__(self):
        self.bin = tool("PSOUFFLE", "")
        self.env = tool_env(tool("CUDD_LIB_DIR", ""))

    def available(self):
        return version([self.bin, "--version"], r"[Vv]ersion") if self.bin and os.access(self.bin, os.X_OK) else None

    def run(self, m, case_dir):
        work = os.path.join(case_dir, "psouffle")
        in_dir, out_dir = os.path.join(work, "input"), os.path.join(work, "output")
        os.makedirs(in_dir, exist_ok=True)
        os.makedirs(out_dir, exist_ok=True)
        qrels = sorted({lower(q[0]) for q in queries(m)})
        base = {pred for pred, _, _ in m.facts}
        lines = []
        for decl, pred in zip(souffle_decls(m), m.types):
            lines.append(decl)
            if pred in base:
                lines.append(f".input {lower(pred)}")
        lines += [f".output {r}" for r in qrels]
        lines += souffle_rules(m)
        lines += sorted({f"query({lower(q[0])}({', '.join('_' * len(q[1]))}))." for q in queries(m)})
        prog = os.path.join(work, "compute.dl")
        with open(prog, "w") as fh:
            fh.write("\n".join(lines) + "\n")
        rows = {}
        for pred, args, pr in m.facts:
            rows.setdefault(pred, []).append((args, pr))
        for pred, rs in rows.items():
            with open(os.path.join(in_dir, f"{lower(pred)}.facts"), "w") as fh:
                fh.write("".join("\t".join(str(a) for a in args) + "\n" for args, _ in rs))
            with open(os.path.join(in_dir, f"{lower(pred)}.prob"), "w") as fh:
                fh.write("".join(f"{pr}\n" for _, pr in rs))
        exe = os.path.join(work, "compute")
        cstatus, ct, cout = timed([self.bin, "-F", in_dir, "-D", out_dir, prog, "-o", exe],
                                  timeout=COMPILE_TIMEOUT, cwd=work, env=self.env)
        extra = dict(compile_status=cstatus, compile_seconds=ct)
        if cstatus != "ok":
            extra["compile_error"] = cout[-500:]
            return "compile " + cstatus, None, None, extra
        status, t, out = timed([exe, "-F", in_dir, "-D", out_dir, "--det-opt", "--rewrite",
                                "--logfile", "run"], env=self.env)
        if status != "ok":
            return status, None, None, dict(extra, **failure(status, out))
        found = {}
        path = os.path.join(out_dir, "facts.prob")
        if os.path.exists(path):
            with open(path) as fh:
                for line in fh:
                    hit = PSOUFFLE_ANSWER.match(line.strip())
                    if hit:
                        args = tuple(a.strip().strip('"') for a in hit.group(2).split(",") if a.strip())
                        found[(hit.group(1), args)] = float(hit.group(3))
        answer = sum(found.get((lower(q[0]), query_tuple(q)), 0.0) for q in queries(m))
        return status, t, answer, extra


class Engine(System):
    """probalog in-process, with magic sets, and the timing split."""

    def __init__(self, mode):
        self.mode = mode
        self.name = "engine"
        self.racket = tool("RACKET", "racket")

    def available(self):
        return version([self.racket, "-e", "(display (version))"])

    def run(self, m, case_dir):
        path = os.path.join(case_dir, "engine.rkt")
        if not os.path.exists(path):
            with open(path, "w") as fh:
                fh.write(probalog_source(m))
        # The helper's own limit cannot interrupt a long call into rsdd, so
        # the process is also killed past the limit, with room for loading
        # and the repeats of a short run.
        status, _, out = timed([self.racket, os.path.join(HERE, "collect-engine.rkt"),
                                "mode", self.mode, path], timeout=TIMEOUT + 5)
        if status == "timeout":
            return "timeout", None, None, dict(note="killed: a call into rsdd ran past the limit")
        if status != "ok":
            return "error", None, None, dict(detail=out)
        r = json.loads(out)
        extra = {k: val for k, val in r.items() if k not in ("status", "ms", "runs_ms", "answers")}
        answer = total([probalog_line("x: " + a) for a in r["answers"]]) if r.get("answers") else None
        runs = [ms / 1000 for ms in r.get("runs_ms", [])]
        return r["status"], (r["ms"] / 1000 if r["status"] == "ok" else None), answer, dict(extra, runs=runs)


def all_systems():
    return [Probalog(), Probalog(certain=True), ProbLog(), TddLog(), Pita(), Souffle(), PSouffle(),
            Engine("magic")]
