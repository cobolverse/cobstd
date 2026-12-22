import { $, $$, esc, cobol, json } from "./kit.js";

const site = await json("data/site.json");
$("[data-commit]").textContent = site.commit.slice(0, 7);
$("[data-commit]").href = `https://github.com/cobolverse/cobstd/commit/${site.commit}`;
$("#grow").innerHTML = cobol("COPY MAP OF COBSTD\n    REPLACING ==1009== BY ==20011==.");

const ABOUT = {
  STR: ["strings", "Split, join, replace, find, count, pad."],
  DATE: ["dates", "Add days and months, compare dates, weekdays, ISO weeks, leap years."],
  MAP: ["hash map", "Text keys to text values, with open addressing."],
  SORT: ["sorting", "Any table of fixed-length records, in place, on up to 8 keys."],
  JSON: ["documents", "Parse strictly, ask by path, build and write."],
  REGEX: ["patterns", "Groups, classes, alternation, greedy and lazy repeats. The tests' answers come from Python's re module."],
};
$("#drawers").innerHTML = site.modules.map((m) => `<button class="drawer" role="tab" aria-controls="card" id="t-${m.name}"><span class="label">${m.name}<small>${ABOUT[m.name][0]}</small></span></button>`).join("");

function open(name, focus) {
  const m = site.modules.find((m) => m.name === name) ?? site.modules[0];
  $$(".drawer").forEach((b) => {
    const on = b.id === `t-${m.name}`;
    b.setAttribute("aria-selected", on);
    b.tabIndex = on ? 0 : -1;
    if (on && focus) b.focus();
  });
  $("#card").setAttribute("aria-labelledby", `t-${m.name}`);
  $("#card").innerHTML = `<div class="main"><h2>COPY ${m.name} OF COBSTD.</h2>
    <p class="sub">CALL "STD-${m.name}" USING STD-${m.name}. ${esc(ABOUT[m.name][1])}</p>
    <details><summary>The whole reference</summary><pre>${esc(m.doc)}</pre></details>
    <details><summary>The record it declares</summary><pre>${cobol(m.record)}</pre></details>
    <p class="dim"><a href="https://github.com/cobolverse/cobstd/blob/main/src/${m.name.toLowerCase()}.cbl">${m.lines.toLocaleString("en")} lines of COBOL</a></p></div>` +
    m.examples.map((e, i) => `<div class="eg"><h3>${esc(e.title)}</h3><div class="pane"><pre tabindex="0">${m.data && !i ? cobol(m.data) + "\n" : ""}${cobol(e.code)}</pre></div><pre class="out" tabindex="0" aria-label="What it prints">${esc(e.out)}</pre></div>`).join("");
}

$("#drawers").addEventListener("click", (e) => {
  const b = e.target.closest(".drawer");
  if (!b) return;
  history.replaceState(null, "", `#${b.id.slice(2)}`);
  open(b.id.slice(2));
});
$("#drawers").addEventListener("keydown", (e) => {
  const by = { ArrowRight: 1, ArrowLeft: -1 }[e.key];
  if (!by) return;
  const i = site.modules.findIndex((m) => e.target.id === `t-${m.name}`);
  open(site.modules.at((i + by) % site.modules.length).name, true);
});
open(location.hash.slice(1));
