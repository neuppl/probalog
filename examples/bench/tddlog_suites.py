"""Benchmark families from tddlog's baselines branch that are positive
Datalog, as suites of models.

The programs are downloaded into the bench cache rather than kept here
(Biomine's graph is licensed for academic and non-commercial use only):

  python3 tddlog_suites.py fetch     # what setup.sh runs

Each instance is ProbLog's own program, or where the branch lacks it,
tddlog's template with its arguments filled in and its data inlined. A
probabilistic rule holds in each grounding of its variables
independently, as ProbLog defines it: over certain facts it is written as
a fact per grounding, otherwise as its rule joined to a fact of its own
per grounding. Every query is kept; a system's answer is their sum.
"""

import gzip
import json
import os
import posixpath
import re
import shlex
import sys
import urllib.error
import urllib.request

from model import Model, Var

COMMIT = "e7c02efe75e60c024e390efbee4fcbd59a42bcc8"
RAW = f"https://raw.githubusercontent.com/Tractables/tddlog/{COMMIT}/benchmarks"
FAMILIES = {
    "tdd-graphs": "std/graphs",
    "tdd-grid": "std/grids",
    "tdd-biomine": "biomine/biomine",
    "tdd-pdb": "lit/pdb",
    "tdd-liftsep": "lit/liftsep",
    "tdd-smokers": "std/smokers",
    "tdd-symsmokers": "std/symsmokers",
    "tdd-pgrid": "lit/pgrid",
    "tdd-cora": "std/cora",
    "tdd-problogex": "lit/problogex",
    "tdd-cplintpita": "lit/cplintpita",
}


def home():
    root = os.environ.get("PROBALOG_BENCH_HOME", os.path.expanduser("~/.cache/probalog-bench"))
    return os.path.join(root, "tddlog-programs", COMMIT[:12])


def get(url):
    with urllib.request.urlopen(url, timeout=120) as r:
        return r.read()


def whole(d, f):
    """A file's text, or None where the branch keeps only part of it."""
    # the index inlines a preview of a large file, or the file with a
    # header for the results page
    text = d["texts"].get(f["sha"])
    if text is None or len(text.encode()) != f["bytes"]:
        try:
            text = gzip.decompress(get(f"{RAW}/files/{f['sha'][:20]}.txt.gz")).decode()
        except urllib.error.HTTPError:
            pass
    # a header adds comment lines; a preview is shorter
    return text if text is not None and len(text.encode()) >= f["bytes"] else None


def expand(d, tab, line):
    """tddlog's template filled in from its command line: `$N` is the
    command's Nth argument after the program, and a consulted file is
    inlined."""
    words = shlex.split(line)
    names = {f["name"]: f for f in tab["files"]}
    prog = next(w for w in words if w in names and w.endswith(".pl"))
    args = words[words.index(prog) + 1:]
    text = whole(d, names[prog])
    if text is None:
        return None
    text = re.sub(r"\$(\d+)", lambda m: args[int(m.group(1)) - 1], text)

    def consult(m):
        path = posixpath.normpath(posixpath.join(posixpath.dirname(prog), m.group(1).strip("'")))
        f = names.get(path if path.endswith(".pl") else path + ".pl")
        data = f and whole(d, f)
        if data is None:
            raise LookupError(path)
        return data
    try:
        return re.sub(r"^:-\s*consult\(([^)]*)\)\.", consult, text, flags=re.M)
    except LookupError:
        return None


def program(d, ins):
    """The instance as one ProbLog program: ProbLog's own file, else
    tddlog's template filled in."""
    tabs = [(t, dict((c[0], c[1]) for c in t.get("cmds", []))) for t in ins["tabs"]]
    for t, cmd in tabs:
        if "ProbLog -k sdd" in cmd:
            f = next((f for f in t["files"] if f["name"] in cmd["ProbLog -k sdd"].split()), None)
            text = f and whole(d, f)
            if text is not None:
                return text
    for t, cmd in tabs:
        if "tddlog" in cmd:
            return expand(d, t, cmd["tddlog"])
    return None


def fetch():
    for fam, index in FAMILIES.items():
        dest = os.path.join(home(), fam)
        if os.path.exists(os.path.join(dest, ".complete")):
            continue
        os.makedirs(dest, exist_ok=True)
        d = json.loads(get(f"{RAW}/{index}.json"))
        kept = 0
        for ins in d["instances"]:
            text = program(d, ins)
            if text is None:
                continue
            try:
                read(text)
            except ValueError:
                continue
            with open(os.path.join(dest, ins["name"] + ".pl"), "w") as out:
                out.write(text)
            kept += 1
        open(os.path.join(dest, ".complete"), "w").close()
        print(f"fetched {fam}: {kept} of {len(d['instances'])} programs")


# --------------------------------------------------------------------------
# Reading the ProbLog subset

TOKEN = re.compile(r"\s*(?:(%[^\n]*)|(\d+\.\d+(?:[eE][-+]?\d+)?|\d+(?:[eE][-+]?\d+)?)|"
                   r"([A-Za-z_][A-Za-z0-9_]*)|'((?:[^'\\]|\\.)*)'|(::|:-|[(),.]))")


def tokens(text):
    pos, out = 0, []
    while pos < len(text):
        m = TOKEN.match(text, pos)
        if not m:
            if text[pos:].strip() == "":
                break
            raise ValueError(f"unsupported syntax near {text[pos:pos + 40]!r}")
        pos = m.end()
        comment, num, name, quoted, punct = m.groups()
        if comment is not None:
            continue
        if num is not None:
            out.append(("num", float(num) if re.search(r"[.eE]", num) else int(num)))
        elif name is not None:
            out.append(("var" if name[0].isupper() or name[0] == "_" else "name", name))
        elif quoted is not None:
            out.append(("name", quoted))
        else:
            out.append(("p", punct))
    return out


class Reader:
    def __init__(self, toks):
        self.toks, self.i, self.fresh = toks, 0, 0

    def peek(self):
        return self.toks[self.i] if self.i < len(self.toks) else ("eof", None)

    def take(self, kind=None, value=None):
        t = self.peek()
        if (kind and t[0] != kind) or (value and t[1] != value):
            raise ValueError(f"expected {value or kind}, found {t[1]!r}")
        self.i += 1
        return t

    def term(self):
        kind, v = self.take()
        if kind == "var":
            if v == "_":
                self.fresh += 1
                return Var(f"anon{self.fresh}")
            return Var(v.lower())
        if kind in ("num", "name"):
            if self.peek() == ("p", "("):
                raise ValueError("compound terms are not supported")
            return v
        raise ValueError(f"unexpected {v!r}")

    def atom(self):
        _, name = self.take("name")
        args = []
        if self.peek() == ("p", "("):
            self.take("p", "(")
            # query and evidence take an atom
            arg = self.atom if name in ("query", "evidence") else self.term
            args.append(arg())
            while self.peek() == ("p", ","):
                self.take("p", ",")
                args.append(self.term())
            self.take("p", ")")
        return (name, args)

    def clauses(self):
        while self.peek()[0] != "eof":
            prob = None
            if self.peek()[0] == "num":
                prob = self.take()[1]
                self.take("p", "::")
            head = self.atom()
            body = []
            if self.peek() == ("p", ":-"):
                self.take("p", ":-")
                body.append(self.atom())
                while self.peek() == ("p", ","):
                    self.take("p", ",")
                    body.append(self.atom())
            self.take("p", ".")
            yield prob, head, body


class Facts:
    """Tuples by predicate, indexed on demand by one argument."""
    def __init__(self, by_pred):
        self.by_pred, self.index = by_pred, {}

    def get(self, pred, default=()):
        return self.by_pred.get(pred, default)

    def matching(self, pred, args, s):
        for i, a in enumerate(args):
            v = s.get(a, a) if isinstance(a, Var) else a
            if not isinstance(v, Var):
                key = (pred, i)
                if key not in self.index:
                    idx = self.index[key] = {}
                    for t in self.by_pred.get(pred, ()):
                        idx.setdefault(t[i], []).append(t)
                return self.index[key].get(v, ())
        return self.by_pred.get(pred, ())


def ground(body, facts, delta=None, at=None, start=None):
    """Every substitution extending `start` under which the body's atoms
    are all facts (the atom at `at` a fact of `delta`); between/3 on
    integers counts as one."""
    if not isinstance(facts, Facts):
        facts = Facts({p: [tuple(a) for a in ts] for p, ts in facts.items()})
    subs = [dict(start or {})]
    for j, (pred, args) in enumerate(body):
        nxt = []
        src = delta if j == at else facts
        for s in subs:
            if pred == "between" and len(args) == 3:
                lo, hi, x = (s.get(a, a) for a in args)
                vals = range(lo, hi + 1) if isinstance(x, Var) else [x] if lo <= x <= hi else []
                nxt += [dict(s, **{x: v}) if isinstance(x, Var) else s for v in vals]
                continue
            for fargs in src.matching(pred, args, s):
                if len(fargs) != len(args):
                    continue
                t = dict(s)
                if all((t.setdefault(a, c) == c) if isinstance(a, Var) else a == c
                       for a, c in zip(args, fargs)):
                    nxt.append(t)
        subs = nxt
    return subs


def least_model(facts, rules):
    """Every atom derivable with every fact present, semi-naive."""
    model = {}
    for pred, args, _ in facts:
        model.setdefault(pred, set()).add(tuple(args))
    delta = {p: set(ts) for p, ts in model.items()}
    while delta:
        full = Facts({p: list(ts) for p, ts in model.items()})
        d = Facts({p: list(ts) for p, ts in delta.items()})
        new = {}
        for (h, hargs), body in rules:
            for at, (pred, _) in enumerate(body):
                if pred not in delta:
                    continue
                for s in ground(body, full, d, at):
                    t = tuple(s.get(a, a) for a in hargs)
                    if t not in model.get(h, ()):
                        new.setdefault(h, set()).add(t)
        for pred, ts in new.items():
            model.setdefault(pred, set()).update(ts)
        delta = new
    return Facts({p: list(ts) for p, ts in model.items()})


def relevant(queries, rules, derived, model):
    """The groundings of each rule, by index, that the queries can reach,
    each as the values of its variables in sorted order."""
    seen = {(q[0], tuple(q[1])) for q in queries}
    todo, uses = list(seen), {}
    while todo:
        pred, args = todo.pop()
        for k, ((h, hargs), body) in enumerate(rules):
            if h != pred or len(hargs) != len(args):
                continue
            s, ok = {}, True
            for a, c in zip(hargs, args):
                if isinstance(a, Var):
                    ok = s.setdefault(a, c) == c
                else:
                    ok = a == c
                if not ok:
                    break
            if not ok:
                continue
            vs = sorted({a for _, xs in [(h, hargs)] + body for a in xs if isinstance(a, Var)})
            for g in ground(body, model, start=s):
                uses.setdefault(k, set()).add(tuple(g[v] for v in vs))
                for b, bargs in body:
                    atom = (b, tuple(g.get(a, a) for a in bargs))
                    if b in derived and atom not in seen:
                        seen.add(atom)
                        todo.append(atom)
    return uses


def depends(preds, rules):
    need, todo = set(), list(preds)
    while todo:
        p = todo.pop()
        if p in need:
            continue
        need.add(p)
        for (h, _), body in rules:
            if h == p:
                todo.extend(b[0] for b in body)
    return need


def read(text):
    facts, rules, prob_rules, queries = [], [], [], []
    for prob, head, body in Reader(tokens(text)).clauses():
        if head[0] == "query":
            queries.append((head[1][0], body))
        elif head[0] == "evidence":
            raise ValueError("evidence is not supported")
        elif body and prob is not None:
            prob_rules.append((prob, head, body))
        elif body:
            rules.append((head, body))
        else:
            if any(isinstance(a, Var) for a in head[1]):
                raise ValueError(f"fact {head[0]} has variables")
            facts.append((head[0], head[1], 1 if prob is None else prob))
    if not queries:
        raise ValueError("no query")
    certain = {}
    derived = {h[0] for h, _ in rules} | {h[0] for _, h, _ in prob_rules}
    for pred, args, p in facts:
        if p == 1:
            certain.setdefault(pred, []).append(args)
    uncertain = {pred for pred, _, p in facts if p != 1}
    rules_before = len(rules)
    all_rules = rules + [(h, b) for _, h, b in prob_rules]
    model = None

    def possible():
        nonlocal model
        if model is None:
            model = least_model(facts, all_rules)
        return model
    # every query, a query rule's body ground over the certain facts, and
    # one with variables left asking for each atom it can match
    qs = []
    for (qpred, qargs), qbody in queries:
        for s in ground(qbody, certain) if qbody else [{}]:
            q = (qpred, [s.get(a, a) for a in qargs])
            if any(isinstance(a, Var) for a in q[1]):
                hits = {tuple(m.get(a, a) for a in q[1]) for m in ground([q], possible())}
                qs += [(qpred, list(t)) for t in sorted(hits, key=str) if (qpred, list(t)) not in qs]
            elif q not in qs:
                qs.append(q)
    need = depends({q[0] for q in qs}, all_rules)
    # a probabilistic rule holds in each of its groundings independently:
    # over certain facts, a fact per grounding; otherwise a fact of its
    # own per grounding of its variables, joined to the body
    switched = [k for k, (_, head, body) in enumerate(prob_rules)
                if head[0] in need and any(b[0] in derived or b[0] in uncertain for b in body)]
    uses = relevant(qs, all_rules, derived, possible()) if switched else {}
    for k, (p, head, body) in enumerate(prob_rules):
        if head[0] not in need:
            continue
        if k not in switched:
            for s in ground(body, certain):
                facts.append((head[0], [s.get(a, a) for a in head[1]], p))
            continue
        vs = sorted({a for _, args in [head] + body for a in args if isinstance(a, Var)})
        switch = (f"rule{k}_{head[0]}", vs or ["once"])
        for g in sorted(uses.get(rules_before + k, ()), key=str):
            facts.append((switch[0], list(g) or ["once"], p))
        rules.append((head, body + [switch]))
    rules = [r for r in rules if r[0][0] in need]
    used = need | {b[0] for _, body in rules for b in body}
    facts = [f for f in facts if f[0] in used]
    return name_and_type(facts, rules, qs)


def name_and_type(facts, rules, query):
    """Predicates as probalog spells them, and Souffle column types."""
    def cap(p):
        return p[0].upper() + p[1:]

    def kind(c):
        return "number" if isinstance(c, int) else "symbol"

    types = {}
    for pred, args, _ in facts:
        types.setdefault(cap(pred), [kind(a) for a in args])
    changed = True
    while changed:
        changed = False
        for (h, hargs), body in rules:
            env = {}
            for b, bargs in body:
                for a, t in zip(bargs, types.get(cap(b), ["symbol"] * len(bargs))):
                    if isinstance(a, Var):
                        env.setdefault(a, t)
            ts = [env.get(a, "symbol") if isinstance(a, Var) else kind(a) for a in hargs]
            if types.get(cap(h)) != ts and cap(h) not in types:
                types[cap(h)] = ts
                changed = True
    return Model([(cap(p), args, pr) for p, args, pr in facts],
                 [((cap(h), ha), [(cap(b), ba) for b, ba in body]) for (h, ha), body in rules],
                 [(cap(q[0]), q[1]) for q in query], types)


# --------------------------------------------------------------------------
# Suites

def instances(fam):
    d = os.path.join(home(), fam)
    if not os.path.exists(os.path.join(d, ".complete")):
        return []
    files = [f for f in os.listdir(d) if f.endswith(".pl")]
    return sorted(files, key=lambda f: os.path.getsize(os.path.join(d, f)))


def loader(fam):
    def gen(name):
        with open(os.path.join(home(), fam, name)) as f:
            return read(f.read())
    return gen


def suites():
    return {fam: dict(gen=loader(fam), ladder=[(n,) for n in instances(fam)])
            for fam in FAMILIES if instances(fam)}


if __name__ == "__main__":
    if sys.argv[1:] == ["fetch"]:
        fetch()
    else:
        sys.exit(__doc__)
