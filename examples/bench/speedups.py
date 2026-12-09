#!/usr/bin/env python3
"""Relative speed of the systems in data.json, on the instances they all solve.

    python3 examples/bench/speedups.py [DATA_JSON] [-o OUT_HTML]

Pick any systems and a baseline: each instance that every picked system
solves (with the reference answer, as in cactus.py) gives each system's
time over the baseline's, and a system's factor is the geometric mean of
those ratios.
"""

import argparse
import json
import os

from cactus import DASHED, ROOT, SLOT, SYSTEMS, solved

PAGE = r"""<!doctype html>
<html lang="en"><head><meta charset="utf-8">
<title>probalog: relative speed</title>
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
  --series-1: #3987e5; --series-2: #d95926; --series-3: #199e70; --series-4: #c98500; --series-5: #d55181; --series-6: #008300; --series-7: #9a998f;
}
body { margin: 0; }
.viz-root { background: var(--surface-1); color: var(--text-primary);
  font: 14px/1.4 system-ui, -apple-system, "Segoe UI", sans-serif; padding: 24px; min-height: 100vh; box-sizing: border-box; }
h1 { font-size: 18px; font-weight: 600; margin: 0 0 4px; }
h2 { font-size: 14px; font-weight: 600; margin: 24px 0 4px; }
.sub { color: var(--text-secondary); margin: 0 0 16px; max-width: 820px; }
.controls { display: flex; gap: 12px 28px; flex-wrap: wrap; align-items: center; margin: 0 0 12px; max-width: 960px; }
.group { display: flex; align-items: center; gap: 4px 8px; flex-wrap: wrap; color: var(--text-secondary); font-size: 13px; }
.group > span { margin-right: 2px; }
.pick button { display: inline-flex; align-items: center; gap: 6px; font: inherit; color: var(--text-secondary);
  background: none; border: 1px solid var(--grid); border-radius: 6px; padding: 3px 8px; cursor: pointer; }
.pick button[aria-pressed="true"] { background: var(--surface-2); color: var(--text-primary); }
.pick button[aria-pressed="false"] i { opacity: .35; }
.pick i { display: inline-block; width: 10px; height: 10px; border-radius: 50%; box-sizing: border-box; }
.pick i.hollow { background: none !important; border: 2px solid var(--c); }
.dot.hollow { fill-opacity: 0; stroke-width: 1.5; stroke-opacity: .7; }
.dot.hollow:hover, .dot.hollow.on { fill-opacity: 1; stroke-opacity: 1; }
select { font: inherit; color: var(--text-primary); background: var(--surface-1); border: 1px solid var(--grid);
  border-radius: 6px; padding: 3px 6px; }
.seg button { font: inherit; color: var(--text-secondary); background: none; border: 1px solid var(--grid);
  padding: 3px 10px; cursor: pointer; }
.seg button:first-of-type { border-radius: 6px 0 0 6px; }
.seg button:last-of-type { border-radius: 0 6px 6px 0; }
.seg button + button { border-left: none; }
.seg button[aria-pressed="true"] { background: var(--surface-2); color: var(--text-primary); }
button:focus-visible, select:focus-visible { outline: 2px solid var(--series-1); outline-offset: 1px; }
.headline { color: var(--text-secondary); margin: 0 0 8px; }
.headline strong { color: var(--text-primary); font-weight: 600; }
.chart { position: relative; max-width: 960px; }
svg { display: block; width: 100%; height: auto; overflow: visible; }
.tick text { fill: var(--text-muted); font-size: 12px; }
.grid line { stroke: var(--grid); stroke-width: 1; }
.one { stroke: var(--text-muted); stroke-width: 1; stroke-dasharray: 3 3; }
.name { fill: var(--text-primary); font-size: 13px; }
.value { fill: var(--text-secondary); font-size: 12px; }
.value tspan.big { fill: var(--text-primary); font-weight: 600; }
.side { fill: var(--text-muted); font-size: 12px; }
.dot { fill-opacity: .5; }
.dot:hover, .dot.on { fill-opacity: 1; stroke: var(--surface-1); stroke-width: 2; }
.mean { stroke: var(--surface-1); stroke-width: 2; }
.empty { color: var(--text-muted); padding: 40px 0; }
.tooltip { position: absolute; pointer-events: none; background: var(--surface-2); color: var(--text-primary);
  border-radius: 6px; padding: 8px 10px; font-size: 12px; box-shadow: 0 2px 8px rgba(0,0,0,.15);
  display: none; min-width: 200px; }
.tooltip .row { display: flex; align-items: center; gap: 6px; white-space: nowrap; }
.tooltip .row i { width: 8px; height: 8px; border-radius: 50%; display: inline-block; }
.tooltip strong { font-weight: 600; }
.tooltip .muted { color: var(--text-muted); }
table { border-collapse: collapse; margin-top: 8px; font-size: 12px; }
th, td { padding: 3px 10px; text-align: right; border-bottom: 1px solid var(--grid); white-space: nowrap; }
th:first-child, td:first-child { text-align: left; }
th { color: var(--text-secondary); font-weight: 600; }
td.muted { color: var(--text-muted); }
details { margin-top: 20px; max-width: 960px; }
summary { cursor: pointer; color: var(--text-secondary); }
.foot { color: var(--text-muted); font-size: 12px; margin-top: 12px; max-width: 960px; }
</style></head>
<body><div class="viz-root">
<h1>How much slower or faster than a baseline</h1>
<p class="sub">Each dot is one instance that every selected system solves, placed at that system's time over the
baseline's time on it. The bar marks the geometric mean of those ratios, the factor a system is slower (or faster)
by overall.</p>
<div class="controls">
  <div class="group pick" id="pick" role="group" aria-label="Systems"><span>Systems</span></div>
  <div class="group"><label for="base">Baseline</label><select id="base"></select></div>
  <div class="group seg" role="group" aria-label="Short runs"><span>Short runs</span>
    <button type="button" data-floor="0">As measured</button><button type="button" data-floor="0.2">Floor at 0.2s</button></div>
</div>
<p class="headline" id="headline"></p>
<div class="chart" id="chart"><div class="tooltip" id="tip" role="status"></div></div>
<h2>By suite</h2>
<p class="sub" style="margin-bottom:0">Geometric mean of time over the baseline's, per suite, on the same instances; n is how many.</p>
<div id="suites"></div>
<details><summary>Table view: every instance</summary><div id="table"></div></details>
<p class="foot" id="foot"></p>
</div>
<script>
const DATA = __DATA__;
const NS = "http://www.w3.org/2000/svg";
const el = (n, a = {}, p) => { const e = document.createElementNS(NS, n);
  for (const k in a) e.setAttribute(k, a[k]); if (p) p.appendChild(e); return e; };
const h = (n, a = {}, kids = []) => { const e = document.createElement(n);
  for (const k in a) e.setAttribute(k, a[k]); kids.forEach(c => e.append(c)); return e; };
const col = (s) => `var(--series-${s.slot})`;
const fmtT = (t) => t < 0.1 ? t.toFixed(3) + "s" : t < 10 ? t.toFixed(2) + "s" : t.toFixed(1) + "s";
const fmtR = (r) => r >= 1 ? (r < 10 ? r.toFixed(1) : r.toFixed(0)) + "× slower"
                           : (1 / r < 10 ? (1 / r).toFixed(1) : (1 / r).toFixed(0)) + "× faster";
const short = (r) => (r >= 10 ? Math.round(r).toString() : r < 0.1 ? r.toPrecision(2) : r.toFixed(r < 1 ? 2 : 1)) + "×";
const gmean = (xs) => Math.exp(xs.reduce((a, x) => a + Math.log(x), 0) / xs.length);
const median = (xs) => { const s = [...xs].sort((a, b) => a - b), m = s.length >> 1;
  return s.length % 2 ? s[m] : Math.sqrt(s[m - 1] * s[m]); };
const hash = (s) => { let x = 2166136261; for (const c of s) x = Math.imul(x ^ c.charCodeAt(0), 16777619);
  return ((x >>> 0) % 1000) / 1000; };

const sys = DATA.systems;
let picked = new Set(sys.map(s => s.key).filter(k => DATA.defaults.includes(k)));
if (picked.size < 2) picked = new Set(sys.map(s => s.key));
let base = sys.some(s => s.key === "tddlog") ? "tddlog" : sys[0].key;
let floor = 0;
// state in the URL: #systems=a,b&base=a&floor=0.2
const q = new URLSearchParams(location.hash.slice(1));
if (q.get("systems")) { const ks = q.get("systems").split(",").filter(k => sys.some(s => s.key === k));
  if (ks.length) picked = new Set(ks); }
if (q.get("base") && sys.some(s => s.key === q.get("base"))) base = q.get("base");
if (q.get("floor")) floor = +q.get("floor") || 0;

const pick = document.getElementById("pick");
sys.forEach(s => {
  const b = h("button", {type: "button", "aria-pressed": "true", title: s.desc});
  const i = h("i", {class: s.hollow ? "hollow" : ""}); i.style.background = col(s); i.style.setProperty("--c", col(s));
  b.append(i, s.label);
  b.onclick = () => { picked.has(s.key) ? picked.delete(s.key) : picked.add(s.key); render(); };
  s.btn = b; pick.append(b);
});
const baseSel = document.getElementById("base");
baseSel.onchange = () => { base = baseSel.value; render(); };
document.querySelectorAll("[data-floor]").forEach(b => b.onclick = () => { floor = +b.dataset.floor; render(); });

function render() {
  sys.forEach(s => s.btn.setAttribute("aria-pressed", picked.has(s.key)));
  document.querySelectorAll("[data-floor]").forEach(b => b.setAttribute("aria-pressed", +b.dataset.floor === floor));
  const chosen = sys.filter(s => picked.has(s.key));
  if (!picked.has(base) && chosen.length) base = chosen[0].key;
  history.replaceState(null, "", `#systems=${chosen.map(s => s.key).join(",")}&base=${base}` + (floor ? `&floor=${floor}` : ""));
  baseSel.replaceChildren(...chosen.map(s => { const o = h("option", {value: s.key}, [s.label]);
    if (s.key === base) o.selected = true; return o; }));
  const chart = document.getElementById("chart"), tip = document.getElementById("tip");
  chart.replaceChildren(tip); tip.style.display = "none";
  const hl = document.getElementById("headline");
  const suitesDiv = document.getElementById("suites"), tableDiv = document.getElementById("table");
  suitesDiv.replaceChildren(); tableDiv.replaceChildren();
  if (chosen.length < 2) {
    hl.replaceChildren(); chart.append(h("div", {class: "empty"}, ["Select at least two systems."])); return; }
  const cases = DATA.cases.filter(c => chosen.every(s => c in s.times));
  hl.replaceChildren(h("strong", {}, [String(cases.length)]),
    ` of ${DATA.cases.length} instances are solved by ${chosen.length === 2 ? "both" : "all " + chosen.length} selected systems` +
    (floor ? `; times under ${floor}s count as ${floor}s.` : `; times as measured.`));
  if (!cases.length) { chart.append(h("div", {class: "empty"}, ["No instance is solved by every selected system."])); return; }
  const bs = chosen.find(s => s.key === base);
  const t = (s, c) => Math.max(s.times[c], floor, 1e-4);
  const rows = chosen.map(s => {
    const rs = cases.map(c => ({c, r: t(s, c) / t(bs, c)}));
    return {s, rs, g: gmean(rs.map(x => x.r)), m: median(rs.map(x => x.r))};
  });
  // the baseline first, then fastest to slowest
  rows.sort((a, b) => (a.s === bs ? -1 : b.s === bs ? 1 : a.g - b.g));

  const RH = 52, W = 960, M = {l: 140, r: 200, t: 8, b: 40};
  const H = M.t + rows.length * RH + M.b;
  const all = rows.flatMap(r => r.rs.map(x => x.r));
  let lo = Math.log10(Math.min(...all, 1)), hi = Math.log10(Math.max(...all, 1));
  lo = Math.floor(lo * 2) / 2 - 0.1; hi = Math.ceil(hi * 2) / 2 + 0.1;
  if (hi - lo < 1) { lo -= 0.5; hi += 0.5; }
  const X = (r) => M.l + (Math.log10(r) - lo) / (hi - lo) * (W - M.l - M.r);
  const svg = el("svg", {viewBox: `0 0 ${W} ${H}`, role: "img",
    "aria-label": `Time over ${bs.label}'s on ${cases.length} instances, per system`}, chart);
  const g = el("g", {class: "grid"}, svg), tk = el("g", {class: "tick"}, svg);
  const steps = [1, 2, 5];
  for (let e = Math.floor(lo); e <= Math.ceil(hi); e++) for (const m of steps) {
    const v = m * Math.pow(10, e), lv = Math.log10(v);
    if (lv < lo || lv > hi) continue;
    if (m !== 1 && hi - lo > 3) continue;
    el("line", {x1: X(v), x2: X(v), y1: M.t, y2: H - M.b}, g);
    const tx = el("text", {x: X(v), y: H - M.b + 18, "text-anchor": "middle"}, tk);
    tx.textContent = v >= 1 ? `${+v.toPrecision(3)}×` : `1/${+(1 / v).toPrecision(3)}×`;
  }
  el("line", {class: "one", x1: X(1), x2: X(1), y1: M.t, y2: H - M.b}, svg);
  const ax = el("text", {class: "side", x: X(1), y: H - 6, "text-anchor": "middle"}, svg);
  ax.textContent = `← faster than ${bs.label} · time over ${bs.label}'s · slower →`;

  const showTip = (ev, s, x) => {
    const r = chart.getBoundingClientRect();
    tip.replaceChildren(
      h("div", {}, [h("strong", {}, [x.c])]),
      h("div", {class: "row"}, [h("i", {style: s.hollow ? `border:2px solid ${col(s)};box-sizing:border-box` : `background:${col(s)}`}), `${s.label}: ${fmtT(s.times[x.c])}`]),
      h("div", {class: "row"}, [h("i", {style: `background:${col(bs)}`}), `${bs.label}: ${fmtT(bs.times[x.c])}`]),
      h("div", {class: "muted"}, [s === bs ? "the baseline" : fmtR(x.r) + (floor ? ` (floor ${floor}s)` : "")]));
    tip.style.display = "block";
    const tx = ev.clientX - r.left + 14, ty = ev.clientY - r.top + 14;
    tip.style.left = Math.min(tx, r.width - 220) + "px"; tip.style.top = ty + "px";
  };
  rows.forEach((row, i) => {
    const y = M.t + i * RH + RH / 2;
    const name = el("text", {class: "name", x: M.l - 16, y: y + 4, "text-anchor": "end"}, svg);
    name.textContent = row.s.label;
    if (i) el("line", {x1: M.l, x2: W - M.r, y1: y - RH / 2, y2: y - RH / 2, stroke: "var(--grid)"}, svg);
    if (row.s !== bs) row.rs.forEach(x => {
      const d = el("circle", {class: row.s.hollow ? "dot hollow" : "dot", cx: X(x.r),
        cy: y + (hash(x.c) - 0.5) * (RH - 20), r: 4, fill: col(row.s), stroke: row.s.hollow ? col(row.s) : "none",
        tabindex: -1}, svg);
      d.addEventListener("mousemove", ev => showTip(ev, row.s, x));
      d.addEventListener("mouseleave", () => { tip.style.display = "none"; });
    });
    if (row.s !== bs) {
      el("rect", {class: "mean", x: X(row.g) - 3, y: y - RH / 2 + 6, width: 6, height: RH - 12, rx: 3,
        fill: "var(--text-primary)"}, svg);
    }
    const v = el("text", {class: "value", x: W - M.r + 16, y: y + 4}, svg);
    if (row.s === bs) {
      v.textContent = "baseline";
      el("rect", {class: "mean", x: X(1) - 3, y: y - RH / 2 + 6, width: 6, height: RH - 12, rx: 3, fill: col(bs)}, svg);
    }
    else {
      const big = el("tspan", {class: "big"}, v); big.textContent = fmtR(row.g);
      const rest = el("tspan", {}, v); rest.textContent = `  median ${short(row.m)}`;
    }
  });

  // by suite
  const suites = [...new Set(cases.map(c => DATA.suite[c]))].sort();
  const others = rows.filter(r => r.s !== bs);
  const st = h("table");
  st.append(h("tr", {}, [h("th", {}, ["suite"]), h("th", {}, ["n"]), ...others.map(r => h("th", {}, [r.s.label]))]));
  suites.forEach(su => {
    const cs = cases.filter(c => DATA.suite[c] === su);
    st.append(h("tr", {}, [h("td", {}, [su]), h("td", {class: "muted"}, [String(cs.length)]),
      ...others.map(r => h("td", {}, [short(gmean(cs.map(c => t(r.s, c) / t(bs, c))))]))]));
  });
  st.append(h("tr", {}, [h("td", {}, [h("strong", {}, ["all"])]), h("td", {class: "muted"}, [String(cases.length)]),
    ...others.map(r => h("td", {}, [h("strong", {}, [short(r.g)])]))]));
  suitesDiv.append(st);

  // every instance
  const tt = h("table");
  tt.append(h("tr", {}, [h("th", {}, ["instance"]), ...rows.map(r => h("th", {}, [r.s.label]))]));
  cases.forEach(c => tt.append(h("tr", {}, [h("td", {}, [c]), ...rows.map(r => h("td", {}, [fmtT(r.s.times[c])]))])));
  tableDiv.append(tt);
}
document.getElementById("foot").textContent =
  `From ${DATA.source}` + (DATA.commit ? ` at ${DATA.commit}` : "") + (DATA.generated ? `, ${DATA.generated}` : "") +
  `. Wall-clock times, ${DATA.timeout}s limit per run; an instance counts for a system when it finished in time ` +
  `with the reference answer (probalog's, or else ProbLog's or PITA's). Hover a system's button to read what it times.`;
render();
</script></body></html>
"""


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("data", nargs="?", default=os.path.join(ROOT, "data.json"))
    ap.add_argument("-o", "--output",
                    default=os.path.join(os.path.dirname(os.path.abspath(__file__)), "plots", "speedups.html"))
    args = ap.parse_args()
    with open(args.data) as f:
        data = json.load(f)
    out, _, _ = solved(data)
    ran = {r["system"] for r in data["runs"]}
    systems = [{"key": k, "label": l, "desc": desc, "slot": SLOT.get(k, i + 1), "hollow": k in DASHED,
                "times": {p["case"]: p["t"] for p in out[k]}}
               for i, (k, l, desc) in enumerate(SYSTEMS) if k in ran]
    suite = {}
    for r in data["runs"]:
        if r["suite"] != "startup":
            suite[f"{r['suite']} {list(r['size'])}"] = r["suite"]
    payload = {
        "systems": systems,
        "defaults": ["probalog", "tddlog"],
        "cases": sorted(suite),
        "suite": suite,
        "timeout": data["meta"].get("timeout_s", 10),
        "source": os.path.basename(args.data),
        "commit": (data["meta"].get("commit") or "")[:12],
        "generated": data["meta"].get("generated_at", ""),
    }
    os.makedirs(os.path.dirname(os.path.abspath(args.output)), exist_ok=True)
    with open(args.output, "w") as f:
        f.write(PAGE.replace("__DATA__", json.dumps(payload)))
    print(f"wrote {args.output}: {len(systems)} systems, {len(suite)} instances")


if __name__ == "__main__":
    main()
