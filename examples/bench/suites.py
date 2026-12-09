"""The benchmark models, independent of any system's syntax.

A model is facts (pred, args, p), rules (head, body) over atoms
(pred, args), one query atom, and Souffle column types per predicate.
Variables in rules are `Var`; anything else is a constant. Predicate
names are written as probalog spells them; each emitter adapts them.
"""

import random

from model import Model, Var  # noqa: F401


def atom(pred, *args):
    return (pred, list(args))


def rule(head, *body):
    return (head, list(body))


x, y, z, z1, z2 = (Var(v) for v in ("x", "y", "z", "z1", "z2"))
u, v, o, b, f, p, c = (Var(n) for n in ("u", "v", "o", "b", "f", "p", "c"))

REACH = [rule(atom("Reach", x, y), atom("Edge", x, y)),
         rule(atom("Reach", x, z), atom("Reach", x, y), atom("Edge", y, z))]


def startup():
    return Model([("Edge", [0, 1], 0.5)], REACH, atom("Reach", 0, 1),
                 {"Edge": ["number"] * 2, "Reach": ["number"] * 2})


def ring(n, prob=0.99):
    facts = [("Edge", [i, (i + 1) % n], prob) for i in range(n)]
    return Model(facts, REACH, atom("Reach", 0, n // 2),
                 {"Edge": ["number"] * 2, "Reach": ["number"] * 2})


def chordring(n, chord=3, prob=0.85):
    facts = [("Edge", [i, (i + 1) % n], prob) for i in range(n)]
    facts += [("Edge", [i, (i + chord) % n], prob) for i in range(n)]
    return Model(facts, REACH, atom("Reach", 0, n // 2),
                 {"Edge": ["number"] * 2, "Reach": ["number"] * 2})


def dag(layers, width, prob=0.9):
    def node(l, i):
        return f"n{l}_{i}"
    edges = [("src", node(0, j)) for j in range(width)]
    for l in range(layers - 1):
        edges += [(node(l, a), node(l + 1, b2)) for a in range(width) for b2 in range(width)]
    edges += [(node(layers - 1, j), "sink") for j in range(width)]
    return Model([("Edge", [s, t], prob) for s, t in edges],
                 [rule(atom("Path", x, y), atom("Edge", x, y)),
                  rule(atom("Path", x, z), atom("Path", x, y), atom("Edge", y, z))],
                 atom("Path", "src", "sink"),
                 {"Edge": ["symbol"] * 2, "Path": ["symbol"] * 2})


def smokers(n, pstress=0.2, pinf=0.3):
    facts = [("Stress", [f"p{i}"], pstress) for i in range(n)]
    for i in range(n):
        j = (i + 1) % n
        facts += [("Friend", [f"p{i}", f"p{j}"], 1), ("Friend", [f"p{j}", f"p{i}"], 1),
                  ("Influences", [f"p{i}", f"p{j}"], pinf),
                  ("Influences", [f"p{j}", f"p{i}"], pinf)]
    return Model(facts,
                 [rule(atom("Smokes", x), atom("Stress", x)),
                  rule(atom("Smokes", x), atom("Friend", x, y), atom("Smokes", y),
                       atom("Influences", y, x))],
                 atom("Smokes", "p0"),
                 {"Stress": ["symbol"], "Friend": ["symbol"] * 2,
                  "Influences": ["symbol"] * 2, "Smokes": ["symbol"]})


def sg(depth, branch=2, prob=0.9):
    facts, frontier = [], ["r"]
    for _ in range(depth):
        nxt = []
        for parent in frontier:
            for k in range(branch):
                child = f"{parent}{k}"
                facts.append(("Up", [child, parent], prob))
                nxt.append(child)
        frontier = nxt
    facts.append(("Flat", ["r", "r"], prob))
    return Model(facts,
                 [rule(atom("Down", p, c), atom("Up", c, p)),
                  rule(atom("SameGen", x, y), atom("Flat", x, y)),
                  rule(atom("SameGen", x, y), atom("Up", x, z1), atom("SameGen", z1, z2),
                       atom("Down", z2, y))],
                 atom("SameGen", frontier[0], frontier[-1]),
                 {"Up": ["symbol"] * 2, "Flat": ["symbol"] * 2,
                  "Down": ["symbol"] * 2, "SameGen": ["symbol"] * 2})


def pointsto(n, prob=0.99):
    facts = [("AddressOf", ["v0", "o0"], prob)]
    for i in range(n):
        facts += [("Assign", [f"v{i+1}", f"v{i}"], prob),
                  ("AddressOf", [f"w{i}", f"o{i+1}"], prob),
                  ("Store", [f"v{i}", "f", f"w{i}"], prob),
                  ("Load", [f"u{i}", f"v{i+1}", "f"], prob)]
    return Model(facts,
                 [rule(atom("VarPointsTo", v, o), atom("AddressOf", v, o)),
                  rule(atom("VarPointsTo", v, o), atom("Assign", v, u), atom("VarPointsTo", u, o)),
                  rule(atom("VarPointsTo", v, o), atom("Load", v, u, f), atom("VarPointsTo", u, b),
                       atom("FieldPointsTo", b, f, o)),
                  rule(atom("FieldPointsTo", b, f, o), atom("Store", u, f, v),
                       atom("VarPointsTo", u, b), atom("VarPointsTo", v, o))],
                 atom("VarPointsTo", f"v{n}", "o0"),
                 {"AddressOf": ["symbol"] * 2, "Assign": ["symbol"] * 2,
                  "Store": ["symbol"] * 3, "Load": ["symbol"] * 3,
                  "VarPointsTo": ["symbol"] * 2, "FieldPointsTo": ["symbol"] * 3})


def taint(n, seed=1):
    """PSouffle's taint analysis at scale: a flow graph shaped like a
    program, with branches, joins and loops, sanitizers and sinks."""
    rnd = random.Random(seed)
    node = lambda i: f"n{i}"
    facts = [("Source", [node(i)], round(rnd.uniform(0.2, 0.6), 3)) for i in range(0, n, 40)]
    for i in range(n - 1):
        facts.append(("Flow", [node(i), node(i + 1)], round(rnd.uniform(0.7, 0.99), 3)))
        if rnd.random() < 0.3:
            facts.append(("Flow", [node(i), node(min(n - 1, i + rnd.randint(2, 6)))],
                          round(rnd.uniform(0.3, 0.9), 3)))
        if i > 10 and rnd.random() < 0.05:
            facts.append(("Flow", [node(i), node(i - rnd.randint(2, 10))], round(rnd.uniform(0.3, 0.9), 3)))
    facts += [("Passes", [node(i)], 1) for i in range(n) if rnd.random() > 0.1]
    sinks = list(range(n - 1, 0, -max(1, n // 8)))
    facts += [("Sink", [node(i)], 1) for i in sinks]
    facts += [("Fires", [node(i)], 0.8) for i in sinks]
    return Model(facts,
                 [rule(atom("Tainted", v), atom("Source", v)),
                  rule(atom("Tainted", u), atom("Tainted", v), atom("Flow", v, u), atom("Passes", u)),
                  rule(atom("Alarm", v), atom("Tainted", v), atom("Sink", v), atom("Fires", v))],
                 [atom("Alarm", node(i)) for i in sinks],
                 {"Source": ["symbol"], "Flow": ["symbol"] * 2, "Passes": ["symbol"],
                  "Sink": ["symbol"], "Fires": ["symbol"], "Tainted": ["symbol"], "Alarm": ["symbol"]})


def sidechannel(n, seed=1):
    """PSouffle's side-channel analysis at scale: n hidden values, each
    leaking through a few observations, and whether any critical
    observation is explained."""
    rnd = random.Random(seed)
    obs = max(4, n // 2)
    facts = [("Secret", [f"s{i}"], round(rnd.uniform(0.001, 0.02), 4)) for i in range(n)]
    for i in range(n):
        for k in rnd.sample(range(obs), 3):
            facts.append(("Mapping", [f"s{i}", f"o{k}"], round(rnd.uniform(0.3, 0.95), 3)))
    facts += [("Monitor", [f"o{k}"], round(rnd.uniform(0.5, 0.95), 3)) for k in range(obs)]
    facts += [("Critical", [f"o{k}"], 1) for k in range(0, obs, 3)]
    return Model(facts,
                 [rule(atom("Leak", o), atom("Secret", v), atom("Mapping", v, o)),
                  rule(atom("Explained", o), atom("Leak", o), atom("Monitor", o)),
                  rule(atom("Compromised", "system"), atom("Explained", o), atom("Critical", o))],
                 atom("Compromised", "system"),
                 {"Secret": ["symbol"], "Mapping": ["symbol"] * 2, "Monitor": ["symbol"],
                  "Critical": ["symbol"], "Leak": ["symbol"], "Explained": ["symbol"],
                  "Compromised": ["symbol"]})


def kg(n, seed=1, nqueries=20):
    """A knowledge graph of extracted facts, each with its extraction's
    confidence: places in a hierarchy with some wrong extra parents,
    organisations and the people who work for them. Asks whether 20
    people live in their first employer's country."""
    rnd = random.Random(seed)
    conf = lambda lo, hi: round(rnd.uniform(lo, hi), 3)
    countries = [f"country{i}" for i in range(max(2, n // 400))]
    regions = [f"region{i}" for i in range(max(4, n // 80))]
    cities = [f"city{i}" for i in range(max(8, n // 10))]
    facts, parent = [], {}
    for reg in regions:
        parent[reg] = rnd.choice(countries)
        facts.append(("PartOf", [reg, parent[reg]], conf(0.8, 0.99)))
    for city in cities:
        parent[city] = rnd.choice(regions)
        facts.append(("PartOf", [city, parent[city]], conf(0.8, 0.99)))
        if rnd.random() < 0.15:
            facts.append(("PartOf", [city, rnd.choice(regions)], conf(0.1, 0.4)))
    orgs = [f"org{i}" for i in range(max(4, n // 5))]
    for org in orgs:
        parent[org] = rnd.choice(cities)
        facts.append(("HQ", [org, parent[org]], conf(0.6, 0.99)))
        if rnd.random() < 0.2:
            facts.append(("HQ", [org, rnd.choice(cities)], conf(0.1, 0.5)))
    people = [f"person{i}" for i in range(n)]
    for person in people:
        parent[person] = rnd.sample(orgs, 2)
        for org in parent[person]:
            facts.append(("WorksFor", [person, org], conf(0.3, 0.95)))
    # each person's country through their first employer's headquarters
    qs = [atom("LivesIn", who, parent[parent[parent[parent[who][0]]]])
          for who in rnd.sample(people, min(nqueries, n))]
    return Model(facts,
                 [rule(atom("Within", x, y), atom("PartOf", x, y)),
                  rule(atom("Within", x, z), atom("PartOf", x, y), atom("Within", y, z)),
                  rule(atom("OrgIn", o, y), atom("HQ", o, x), atom("Within", x, y)),
                  rule(atom("LivesIn", p, y), atom("WorksFor", p, o), atom("OrgIn", o, y))],
                 qs,
                 {"PartOf": ["symbol"] * 2, "Within": ["symbol"] * 2, "HQ": ["symbol"] * 2,
                  "OrgIn": ["symbol"] * 2, "WorksFor": ["symbol"] * 2, "LivesIn": ["symbol"] * 2})


# Each ladder runs from sizes every system finishes to past where
# probalog times out, with at least three steps where probalog takes 1-10s.
SUITES = {
    "startup": dict(gen=startup, ladder=[()]),
    "ring": dict(gen=ring, ladder=[(n,) for n in (250, 500, 1000, 2000, 4000, 6000, 8000, 11000, 16000)]),
    "chordring": dict(gen=chordring, ladder=[(n,) for n in (12, 20, 30, 40, 50, 60, 70, 80)]),
    "dag": dict(gen=dag, ladder=[(6, w) for w in (3, 4, 5, 6)] + [(l, 6) for l in (7, 8, 9, 10, 12)]),
    "smokers": dict(gen=smokers, ladder=[(n,) for n in (20, 40, 60, 80, 100, 130, 160, 190)]),
    "sg": dict(gen=sg, ladder=[(d,) for d in (6, 8, 10, 11, 12, 13, 14, 15)]),
    "pointsto": dict(gen=pointsto, ladder=[(n,) for n in (50, 150, 300, 600, 1000, 1700, 2500, 4000, 6000, 9000)]),
    # past 204800, probalog's memory nears 2 GB
    "taint": dict(gen=taint, ladder=[(n,) for n in (400, 1600, 6400, 25600, 51200, 102400, 204800)]),
    "sidechannel": dict(gen=sidechannel, ladder=[(n,) for n in (10, 20, 30, 40, 50, 60, 80, 120, 160, 240, 320)]),
    "kg": dict(gen=kg, ladder=[(n,) for n in (800, 3200, 12800, 25600, 51200, 102400, 204800)]),
}

# tddlog's positive-Datalog families, where setup.sh has fetched them
from tddlog_suites import suites as tddlog_families  # noqa: E402
SUITES.update(tddlog_families())
