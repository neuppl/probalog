#!/usr/bin/env python3
"""Cactus plot of the probabilistic systems in data.json.

    python3 examples/bench/cactus.py [DATA_JSON] [-o OUT_HTML]

An instance counts as solved by a system when it finished inside the time
limit with the right answer: the answer of probalog, or failing that of
ProbLog or PITA. Each curve counts the instances a system solves within
each time limit, so a higher curve solved more and one further left solved
them sooner.
"""

import argparse
import json
import os

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
SYSTEMS = [
    ("probalog", "probalog",
     "This engine run end to end on the program file: Racket startup and loading included."),
    ("problog", "ProbLog",
     "ProbLog 2 (KU Leuven), in Python: grounds the relevant program and compiles it to an SDD (-k sdd)."),
    ("pita", "PITA",
     "PITA in cplint, on SWI-Prolog: tabled top-down resolution building BDDs with CUDD."),
    ("psouffle", "PSoufflé",
     "Soufflé with probabilities: compiles the program to C++ and builds BDDs with CUDD; compile time not counted."),
    ("tddlog", "tddlog",
     "Tractables' Rust engine: grounds and simplifies, then compiles bottom up into tree decision "
     "diagrams, racing several layouts."),
    ("engine", "probalog engine",
     "probalog's evaluation timed in-process: the same work as probalog without startup and loading."),
    ("engine-rounds", "probalog engine, rounds",
     "The engine before ground-first: guards rebuilt round after round until none changes. "
     "Timed in-process."),
    ("probalog-aytdd", "probalog, Aytdd",
     "probalog end to end with PROBALOG_BACKEND=aytdd: the Lean-verified Aytdd BDDs in place of CUDD."),
    ("engine-aytdd", "probalog engine, Aytdd",
     "probalog's engine timed in-process, with the Aytdd backend."),
]
# A variant takes its base system's colour and is drawn dashed (hollow on the
# speed page), so the palette's fixed order never runs past its hues.
SLOT = {"probalog-aytdd": 1, "engine-aytdd": 6}
DASHED = {"engine-rounds", "probalog-aytdd", "engine-aytdd"}
REFERENCES = ["probalog", "problog", "pita"]


def same(a, b):
    return abs(a - b) <= 1e-6 * max(abs(a), abs(b)) + 1e-300


def solved(data):
    cases = {}
    for r in data["runs"]:
        if r["suite"] != "startup":
            cases.setdefault((r["suite"], tuple(r["size"])), {})[r["system"]] = r
    out = {key: [] for key, *_ in SYSTEMS}
    wrong = {key: 0 for key, *_ in SYSTEMS}
    for (suite, size), rs in cases.items():
        truth = next((rs[s]["answer"] for s in REFERENCES
                      if s in rs and rs[s]["status"] == "ok" and rs[s].get("answer") is not None), None)
        for key, *_ in SYSTEMS:
            r = rs.get(key)
            if not r or r["status"] != "ok" or r.get("answer") is None:
                continue
            if truth is not None and not same(r["answer"], truth):
                wrong[key] += 1
                continue
            out[key].append({"t": r["seconds"], "case": f"{suite} {list(size)}"})
    for key in out:
        out[key].sort(key=lambda x: x["t"])
    return out, wrong, len(cases)


PAGE = r"""<!doctype html>
<html lang="en"><head><meta charset="utf-8">
<title>probalog cactus plot</title>
<style>
.viz-root {
  color-scheme: light;
  --surface-1: #fcfcfb; --surface-2: #f0efec; --grid: #e4e3df;
  --text-primary: #0b0b0b; --text-secondary: #52514e; --text-muted: #77766f;
  --series-1: #2a78d6; --series-2: #eb6834; --series-3: #1baf7a; --series-4: #eda100; --series-5: #e87ba4; --series-6: #008300; --series-7: #77766f;
}
@media (prefers-color-scheme: dark) {
  :root:where(:not([data-theme="light"])) .viz-root {
    color-scheme: dark;
    --surface-1: #1a1a19; --surface-2: #262624; --grid: #33332f;
    --text-primary: #f0efec; --text-secondary: #c3c2b7; --text-muted: #9a998f;
    --series-1: #3987e5; --series-2: #d95926; --series-3: #199e70; --series-4: #c98500; --series-5: #d55181; --series-6: #008300; --series-7: #9a998f;
  }
}
:root[data-theme="dark"] .viz-root {
  color-scheme: dark;
  --surface-1: #1a1a19; --surface-2: #262624; --grid: #33332f;
  --text-primary: #f0efec; --text-secondary: #c3c2b7; --text-muted: #9a998f;
  --series-1: #3987e5; --series-2: #d95926; --series-3: #199e70; --series-4: #c98500; --series-5: #d55181; --series-6: #008300;
}
body { margin: 0; }
.viz-root { background: var(--surface-1); color: var(--text-primary);
  font: 14px/1.4 system-ui, -apple-system, "Segoe UI", sans-serif; padding: 24px; min-height: 100vh; box-sizing: border-box; }
h1 { font-size: 18px; font-weight: 600; margin: 0 0 4px; }
.sub { color: var(--text-secondary); margin: 0 0 16px; max-width: 760px; }
.legend { display: flex; gap: 6px 14px; flex-wrap: wrap; margin: 0 0 8px; color: var(--text-secondary); }
.legend button { position: relative; display: inline-flex; align-items: center; gap: 6px; font: inherit;
  color: inherit; background: none; border: 0; border-radius: 4px; padding: 4px 6px; cursor: pointer; }
.legend button:hover, .legend button:focus-visible { background: var(--surface-2); outline: none; }
.legend button[aria-pressed="false"] { opacity: .45; text-decoration: line-through; }
.legend i { display: inline-block; width: 16px; height: 2px; border-radius: 1px; }
i.dash { background: repeating-linear-gradient(90deg, var(--c) 0 5px, transparent 5px 8px) !important; }
.legend .desc { display: none; position: absolute; left: 0; top: calc(100% + 4px); z-index: 2; width: 280px;
  text-align: left; text-decoration: none; background: var(--surface-2); color: var(--text-primary);
  border-radius: 6px; padding: 8px 10px; font-size: 12px; box-shadow: 0 2px 8px rgba(0,0,0,.15); }
.legend button:hover .desc, .legend button:focus-visible .desc { display: block; }
.hitline { cursor: pointer; }
.scale { display: flex; gap: 0; margin: 0 0 8px; font-size: 12px; align-items: center; color: var(--text-secondary); }
.scale span { margin-right: 8px; }
.scale button { font: inherit; color: var(--text-secondary); background: none; border: 1px solid var(--grid);
  padding: 3px 10px; cursor: pointer; }
.scale button:first-of-type { border-radius: 6px 0 0 6px; }
.scale button:last-of-type { border-radius: 0 6px 6px 0; }
.scale button + button { border-left: none; }
.controls { display: flex; gap: 24px; flex-wrap: wrap; }
.scale button[aria-pressed="true"] { background: var(--surface-2); color: var(--text-primary); }
.chart { position: relative; max-width: 900px; }
svg { display: block; width: 100%; height: auto; overflow: visible; }
.tick text, .axis-label { fill: var(--text-muted); font-size: 12px; }
.grid line { stroke: var(--grid); stroke-width: 1; }
.endlabel { fill: var(--text-secondary); font-size: 12px; }
.tooltip { position: absolute; pointer-events: none; background: var(--surface-2); color: var(--text-primary);
  border-radius: 6px; padding: 8px 10px; font-size: 12px; box-shadow: 0 2px 8px rgba(0,0,0,.15);
  display: none; min-width: 180px; }
.tooltip .row { display: flex; align-items: center; gap: 6px; white-space: nowrap; }
.tooltip .row i { width: 12px; height: 2px; border-radius: 1px; display: inline-block; }
.tooltip strong { font-weight: 600; }
.tooltip .muted { color: var(--text-muted); }
details { margin-top: 20px; max-width: 900px; }
summary { cursor: pointer; color: var(--text-secondary); }
table { border-collapse: collapse; margin-top: 8px; font-size: 12px; }
th, td { padding: 3px 10px; text-align: right; border-bottom: 1px solid var(--grid); }
th:first-child, td:first-child { text-align: left; }
th { color: var(--text-secondary); font-weight: 600; }
.foot { color: var(--text-muted); font-size: 12px; margin-top: 12px; max-width: 900px; }
</style></head>
<body><div class="viz-root">
<h1>Instances solved within the time limit</h1>
<p class="sub" id="sub"></p>
<div class="legend" id="legend"></div>
<div class="controls"><div class="scale" role="group" aria-label="Time axis scale"><span>Time axis</span><button type="button" data-scale="log">Log</button><button type="button" data-scale="linear">Linear</button></div></div>
<div class="chart" id="chart"><div class="tooltip" id="tip" role="status"></div></div>
<p class="foot" id="foot"></p>
<details><summary>Table view</summary><div id="table"></div></details>
</div>
<script>
const DATA = __DATA__;
const W = 900, H = 460, M = {l: 56, r: 120, t: 12, b: 44};
const NS = "http://www.w3.org/2000/svg";
const el = (n, a = {}, p) => { const e = document.createElementNS(NS, n);
  for (const k in a) e.setAttribute(k, a[k]); if (p) p.appendChild(e); return e; };
const txt = (s) => document.createTextNode(s);
const fmt = (t) => t < 1 ? t.toFixed(2) + "s" : t.toFixed(1) + "s";

let logScale = true;
const floor = 0.2;
const sub = document.getElementById("sub");
function caption() { sub.replaceChildren(txt(
  `Instances each system solves within a given time per instance: a higher curve solves more, one further left solves them sooner` +
  `; times under ${floor}s are drawn at ${floor}s, as tddlog's results do. ` +
  `${DATA.total} instances across ${DATA.suites} suites; ${DATA.timeout}s limit per run; wall clock including startup` +
  (DATA.systems.some(s => s.key.startsWith("engine")) ? `, but probalog engine is probalog's engine timed in-process.` : `.`))); }
// legend entries are toggles; hovering one describes the system
const hidden = new Set();
const legend = document.getElementById("legend");
function toggle(key) { hidden.has(key) ? hidden.delete(key) : hidden.add(key); render(); }
DATA.systems.forEach(s => { const b = document.createElement("button"); b.type = "button";
  b.dataset.key = s.key; b.setAttribute("aria-pressed", "true");
  b.setAttribute("aria-label", `${s.label}, ${s.solved.length} solved: ${s.desc} Click to hide or show.`);
  const k = document.createElement("i"); k.style.background = `var(--series-${s.slot})`;
  k.style.setProperty("--c", `var(--series-${s.slot})`); if (s.dashed) k.className = "dash";
  const d = document.createElement("span"); d.className = "desc"; d.setAttribute("aria-hidden", "true");
  d.appendChild(txt(s.desc));
  b.append(k, txt(`${s.label} (${s.solved.length})`), d);
  b.addEventListener("click", () => toggle(s.key)); legend.appendChild(b); });

const chart = document.getElementById("chart");
const svg = el("svg", {viewBox: `0 0 ${W} ${H}`, role: "img",
  "aria-label": "Instances solved within each time limit, per system"});
chart.insertBefore(svg, chart.firstChild);
const pw = W - M.l - M.r, ph = H - M.t - M.b;
const tmax = DATA.timeout;
const lo = () => floor;
const tmin = () => logScale ? lo() : 0;
const at = (t) => Math.max(t, floor);
const x = (t) => M.l + (logScale ? Math.log10(Math.max(t, lo()) / lo()) / Math.log10(tmax / lo()) : t / tmax) * pw;
const tAt = (f) => logScale ? lo() * Math.pow(tmax / lo(), f) : f * tmax;
const y = (n) => M.t + ph - (n / DATA.total) * ph;

const grid = el("g", {class: "grid"}, svg);
const ticks = el("g", {class: "tick"}, svg);
const step = DATA.total > 60 ? 20 : 10;
for (let n = 0; n <= DATA.total; n += step) {
  el("line", {x1: M.l, x2: M.l + pw, y1: y(n), y2: y(n)}, grid);
  const lab = el("text", {x: M.l - 8, y: y(n) + 4, "text-anchor": "end"}, ticks);
  lab.appendChild(txt(String(n))); }
const xticks = el("g", {class: "tick"}, svg);
el("line", {x1: M.l, x2: M.l + pw, y1: M.t + ph, y2: M.t + ph, stroke: "var(--grid)"}, svg);
const xl = el("text", {class: "axis-label", x: M.l + pw / 2, y: H - 6, "text-anchor": "middle"}, svg);
function xAxis() {
  xticks.replaceChildren();
  const ts = logScale ? [...new Set([lo(), 0.1, 1, 10, 100])].filter(t => t >= lo() && t <= tmax && (t === lo() || t >= 1.5 * lo()))
                      : Array.from({length: 6}, (_, i) => i * tmax / 5);
  ts.forEach(t => { const lab = el("text", {x: x(t), y: M.t + ph + 18, "text-anchor": "middle"}, xticks);
    lab.appendChild(txt(+t.toFixed(2) + "s")); });
  xl.replaceChildren(txt(`time limit per instance (${logScale ? "log" : "linear"} scale)`));
}
const yl = el("text", {class: "axis-label", x: 14, y: M.t + ph / 2, "text-anchor": "middle",
  transform: `rotate(-90 14 ${M.t + ph / 2})`}, svg);
yl.appendChild(txt("instances solved"));

// crosshair and one tooltip for every shown system at the hovered time limit
const cross = el("line", {y1: M.t, y2: M.t + ph, stroke: "var(--text-muted)", "stroke-width": 1,
  visibility: "hidden"}, svg);
el("rect", {x: M.l, y: M.t, width: pw, height: ph, fill: "transparent"}, svg);
const series = el("g", {}, svg);
const tip = document.getElementById("tip");
const shown = () => DATA.systems.filter(s => !hidden.has(s.key));

// each curve steps up at every solved instance's time and runs on to the limit;
// clicking a curve hides it, as its legend entry does
function render() {
  series.replaceChildren();
  legend.querySelectorAll("button").forEach(b => b.setAttribute("aria-pressed", String(!hidden.has(b.dataset.key))));
  const ends = [];
  shown().forEach(s => {
    const n = s.solved.length;
    const pts = [`${x(tmin())},${y(0)}`];
    s.solved.forEach((p, k) => pts.push(`${x(at(p.t))},${y(k)}`, `${x(at(p.t))},${y(k + 1)}`));
    pts.push(`${x(tmax)},${y(n)}`);
    el("polyline", {points: pts.join(" "), fill: "none", stroke: `var(--series-${s.slot})`, "stroke-width": 2,
      "stroke-dasharray": s.dashed ? "6 4" : "none", "stroke-linejoin": "round", "stroke-linecap": "round"}, series);
    const hitline = el("polyline", {points: pts.join(" "), fill: "none", stroke: "transparent", "stroke-width": 12,
      class: "hitline", "pointer-events": "stroke"}, series);
    hitline.addEventListener("click", () => toggle(s.key));
    el("circle", {cx: x(tmax), cy: y(n), r: 4, fill: `var(--series-${s.slot})`,
      stroke: "var(--surface-1)", "stroke-width": 2}, series);
    ends.push({cx: x(tmax), cy: y(n), label: `${s.label} ${n}`});
  });
  // labels sit right of their end dot; ones that would collide step down
  ends.sort((a, b) => a.cy - b.cy);
  let lastY = -Infinity;
  ends.forEach(e => { const ly = Math.max(e.cy + 4, lastY + 15); lastY = ly;
    if (Math.abs(ly - (e.cy + 4)) > 2) el("line", {x1: e.cx + 5, y1: e.cy, x2: e.cx + 10, y2: ly - 4,
      stroke: "var(--text-muted)", "stroke-width": 1}, series);
    const t = el("text", {class: "endlabel", x: e.cx + 12, y: ly}, series); t.appendChild(txt(e.label)); });
}
const scaleButtons = document.querySelectorAll("[data-scale]");
function redraw() {
  scaleButtons.forEach(b => b.setAttribute("aria-pressed", String((b.dataset.scale === "log") === logScale)));
  caption(); xAxis(); render();
}
scaleButtons.forEach(b => b.addEventListener("click", () => { logScale = b.dataset.scale === "log"; redraw(); }));
redraw();

function show(evt) {
  const r = svg.getBoundingClientRect(), sx = (evt.clientX - r.left) * W / r.width;
  const f = Math.min(1, Math.max(0, (sx - M.l) / pw));
  const t = tAt(f);
  cross.setAttribute("x1", x(t)); cross.setAttribute("x2", x(t)); cross.setAttribute("visibility", "visible");
  tip.replaceChildren();
  const h = document.createElement("div"); h.className = "muted"; h.appendChild(txt(`solved within ${fmt(t)}`)); tip.appendChild(h);
  shown().forEach(s => { const row = document.createElement("div"); row.className = "row";
    const k = document.createElement("i"); k.style.background = `var(--series-${s.slot})`;
    k.style.setProperty("--c", `var(--series-${s.slot})`); if (s.dashed) k.className = "dash"; row.appendChild(k);
    const within = s.solved.filter(p => at(p.t) <= t);
    const v = document.createElement("strong"); v.appendChild(txt(String(within.length))); row.appendChild(v);
    row.appendChild(txt(` ${s.label}`));
    if (within.length) { const c = document.createElement("span"); c.className = "muted";
      c.appendChild(txt(` slowest ${within[within.length - 1].case}`)); row.appendChild(c); }
    tip.appendChild(row); });
  tip.style.display = "block";
  const cx = (x(t) / W) * r.width, left = cx + 16 + 260 > r.width ? cx - 16 - tip.offsetWidth : cx + 16;
  tip.style.left = left + "px"; tip.style.top = "16px";
}
svg.addEventListener("pointermove", show);
svg.addEventListener("pointerleave", () => { tip.style.display = "none"; cross.setAttribute("visibility", "hidden"); });

const wrongs = DATA.systems.filter(s => s.wrong).map(s => `${s.label} gave ${s.wrong} wrong answers, not counted as solved`);
document.getElementById("foot").appendChild(txt(
  [`Data: ${DATA.source}, commit ${DATA.commit}, ${DATA.generated}.`].concat(wrongs).join(" ")));

const table = document.createElement("table");
const head = table.insertRow(); ["system", "solved", "wrong", "median", "slowest"].forEach(h => {
  const th = document.createElement("th"); th.appendChild(txt(h)); head.appendChild(th); });
DATA.systems.forEach(s => { const r = table.insertRow(); const ts = s.solved.map(p => p.t);
  [s.label, `${ts.length} / ${DATA.total}`, String(s.wrong), ts.length ? fmt(ts[Math.floor(ts.length / 2)]) : "—",
   ts.length ? fmt(ts[ts.length - 1]) : "—"].forEach(v => r.insertCell().appendChild(txt(v))); });
document.getElementById("table").appendChild(table);
const detail = document.createElement("table");
const dh = detail.insertRow(); ["instance"].concat(DATA.systems.map(s => s.label)).forEach(h => {
  const th = document.createElement("th"); th.appendChild(txt(h)); dh.appendChild(th); });
DATA.cases.forEach(c => { const r = detail.insertRow(); r.insertCell().appendChild(txt(c.case));
  DATA.systems.forEach(s => r.insertCell().appendChild(txt(c[s.key] ?? "—"))); });
document.getElementById("table").appendChild(detail);
</script></body></html>
"""


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("data", nargs="?", default=os.path.join(ROOT, "data.json"))
    ap.add_argument("-o", "--output", default=os.path.join(os.path.dirname(os.path.abspath(__file__)), "plots", "cactus.html"))
    args = ap.parse_args()
    with open(args.data) as f:
        data = json.load(f)
    out, wrong, total = solved(data)
    cases = {}
    for key, *_ in SYSTEMS:
        for p in out[key]:
            cases.setdefault(p["case"], {"case": p["case"]})[key] = f"{p['t']:.2f}s"
    # systems with no runs are left out; each keeps its colour slot
    ran = {r["system"] for r in data["runs"]}
    payload = {
        "systems": [{"key": k, "label": l, "desc": desc, "slot": SLOT.get(k, i + 1), "dashed": k in DASHED,
                     "solved": out[k], "wrong": wrong[k]}
                    for i, (k, l, desc) in enumerate(SYSTEMS) if k in ran],
        "total": total,
        "suites": len({r["suite"] for r in data["runs"]} - {"startup"}),
        "timeout": data["meta"].get("timeout_s", 10),
        "source": os.path.basename(args.data),
        "commit": (data["meta"].get("commit") or "")[:12],
        "generated": data["meta"].get("generated_at", ""),
        "cases": sorted(cases.values(), key=lambda c: c["case"]),
    }
    with open(args.output, "w") as f:
        f.write(PAGE.replace("__DATA__", json.dumps(payload)))
    print(f"wrote {args.output}: " + ", ".join(f"{s['label']} {len(s['solved'])}" for s in payload["systems"])
          + f" of {total} in {payload['suites']} suites")


if __name__ == "__main__":
    main()
