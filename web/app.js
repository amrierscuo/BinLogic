// The page. All the work is done by the OCaml code in binlogic.js.
"use strict";

const $ = id => document.getElementById(id);
const SPEEDS = [1, 2, 4, 8, 16, 32, 64, 250, 1000, 10000, Infinity]; // steps per second
const CELL = 44;
const CUSTOM = "Your program";
const calm = matchMedia("(prefers-reduced-motion: reduce)");

let running = false, changed = true, due = 0, before = 0, lastPosition = 0;

// ---------- Turing machine ----------

function load() {
  stop();
  const result = binlogic.load($("program").value.replaceAll("\r", ""), $("input").value, $("oneWay").checked, $("nondeterministic").checked);
  changed = false;
  show(false);
  if (result.error) {
    changed = true;
    say(`Line ${result.line}: ${result.error}`, true);
    mark(result.line, true);
    return false;
  }
  return true;
}

function say(text, error = false) {
  $("message").textContent = text;
  $("message").className = error ? "error" : "";
}

function show(slide) {
  const radius = Math.ceil($("tape").clientWidth / 2 / CELL) + 2, now = binlogic.view(radius);
  const cells = $("cells"), oneWay = $("oneWay").checked;
  while (cells.children.length > now.cells.length) cells.lastChild.remove();
  while (cells.children.length < now.cells.length) cells.append(document.createElement("span"));
  now.cells.forEach((symbol, i) => {
    const cell = cells.children[i], outside = oneWay && now.position - radius + i < 0;
    cell.textContent = symbol === "_" ? "" : symbol;
    cell.className = outside ? "edge" : "";
  });

  const moved = now.position - lastPosition, rest = -(radius + 0.5) * CELL;
  lastPosition = now.position;
  cells.getAnimations().forEach(a => a.cancel());
  cells.style.transform = `translateX(${rest}px)`;
  if (slide && moved && Math.abs(moved) === 1 && !calm.matches)
    cells.animate([{ transform: `translateX(${rest + moved * CELL}px)` }, { transform: `translateX(${rest}px)` }], { duration: 130, easing: "ease-out" });

  $("tape").setAttribute("aria-label", `Tape: ${now.contents || "blank"}`);
  $("state").textContent = now.state;
  $("steps").textContent = now.steps.toLocaleString("en");
  $("undo").disabled = !now.undo;
  if (now.reason) say(now.contents ? `${now.reason}. Tape: ${now.contents}` : now.reason);
  else say("");
  mark(now.line, false);
  return now;
}

function start() {
  if (changed && !load()) return;
  if (binlogic.view(0).reason && !load()) return; // finished: start again
  running = true;
  due = 1;
  before = performance.now();
  $("run").textContent = "Pause";
  requestAnimationFrame(tick);
}

function stop() {
  running = false;
  $("run").textContent = "Run";
}

function tick(now) {
  if (!running) return;
  const speed = SPEEDS[$("speed").value];
  let reason = "", steps = 0;
  if (speed === Infinity) {
    const end = performance.now() + 12;
    do { reason = binlogic.run(2000); } while (!reason && performance.now() < end);
    steps = 2;
  } else {
    due = Math.min(due + (now - before) / 1000 * speed, speed);
    steps = Math.floor(due);
    due -= steps;
    if (steps) reason = binlogic.run(steps);
  }
  before = now;
  if (steps) show(steps === 1);
  if (reason) {
    stop();
    if (!$("message").textContent) say(reason);
  } else requestAnimationFrame(tick);
}

function step() {
  stop();
  if (changed && !load()) return;
  const reason = binlogic.run(1);
  show(true);
  if (reason && !$("message").textContent) say(reason);
}

// ---------- program ----------

let markedLine = 0;

function numbers() {
  const count = $("program").value.split("\n").length;
  if (Number($("gutter").dataset.count) === count) return;
  $("gutter").dataset.count = count;
  $("gutter").textContent = Array.from({ length: count }, (_, i) => i + 1).join("\n") + "\n\n\n";
  scrolled();
}

function scrolled() {
  $("gutter").scrollTop = $("program").scrollTop;
  $("mark").style.transform = `translateY(${(markedLine - 1) * rowHeight() - $("program").scrollTop}px)`;
}

function rowHeight() { return parseFloat(getComputedStyle($("program")).lineHeight); }

function mark(line, error) {
  $("mark").hidden = !line;
  $("mark").className = error ? "mark error" : "mark";
  if (line && line !== markedLine) {
    const area = $("program"), top = (line - 1) * rowHeight();
    if (top < area.scrollTop || top + 2 * rowHeight() > area.scrollTop + area.clientHeight) area.scrollTop = Math.max(0, top - area.clientHeight / 2);
  }
  markedLine = line;
  scrolled();
}

function open(program, input, oneWay, nondeterministic) {
  $("program").value = program;
  $("input").value = input;
  $("oneWay").checked = oneWay;
  $("nondeterministic").checked = nondeterministic;
  $("program").scrollTop = 0;
  numbers();
  load();
}

function edited() {
  stop();
  changed = true;
  numbers();
  mark(0, false);
  say("");
}

// ---------- links ----------

function encode(value) {
  const bytes = new TextEncoder().encode(JSON.stringify(value));
  return btoa(Array.from(bytes, b => String.fromCharCode(b)).join("")).replaceAll("+", "-").replaceAll("/", "_").replace(/=+$/, "");
}

function decode(text) {
  try {
    const bytes = Uint8Array.from(atob(text.replaceAll("-", "+").replaceAll("_", "/")), c => c.charCodeAt(0));
    const value = JSON.parse(new TextDecoder().decode(bytes));
    return typeof value.p === "string" && typeof value.i === "string" ? value : null;
  } catch { return null; }
}

async function share() {
  const link = new URL(location.href);
  link.hash = "machine=" + encode({ p: $("program").value, i: $("input").value, w: $("oneWay").checked, n: $("nondeterministic").checked });
  history.replaceState(null, "", link);
  try { await navigator.clipboard.writeText(link.href); say("Link copied"); }
  catch { say("The link is in the address bar"); }
}

// ---------- logic ----------

function answer(action) {
  const text = $("expression").value.trim();
  if (action === "machine") {
    const result = binlogic.machineOf(text);
    if (result.error) { $("answer").textContent = `Error: ${result.error}`; return; }
    $("answer").textContent = "";
    choose("Turing");
    $("example").value = CUSTOM;
    open(result.program, result.input, false, false);
    return;
  }
  $("answer").textContent = binlogic.command(`${action} ${text}`.trim());
}

function choose(name) {
  for (const other of ["Turing", "Logic", "Demo"]) {
    $(`tab${other}`).setAttribute("aria-selected", other === name);
    $(other.toLowerCase()).hidden = other !== name;
  }
  stop();
  demoStop();
  if (name === "Turing" && !changed) show(false); // an error message stays where it was
}

// ---------- bytecode demo ----------

let demoBytes = null, demoTimer = 0;

function demoSay(text, error = false) {
  $("demoMessage").textContent = text;
  $("demoMessage").className = error ? "error" : "";
}

async function demoProject() {
  demoStop();
  try {
    const response = await fetch("hello.byte");
    if (!response.ok) throw new Error(response.status);
    demoOpen("hello.byte", new Uint8Array(await response.arrayBuffer()));
  } catch { demoSay("hello.byte could not be loaded. Use Open file.", true); }
}

function demoOpen(name, bytes) {
  demoStop();
  const result = binlogic.demoLoad(Array.from(bytes, b => String.fromCharCode(b)).join(""));
  if (result.error) {
    demoSay(`${name}: ${result.error}`, true);
    demoBytes = null;
    result.rows = [];
  } else {
    demoBytes = bytes;
    demoSay("");
  }
  $("demoName").textContent = demoBytes ? `${name}, ${bytes.length} bytes` : "";
  $("demoRows").replaceChildren(...result.rows.map(row => {
    const line = document.createElement("tr");
    if (row.section === "CODE") line.className = "code-row";
    for (const text of [row.section, row.bytes, row.meaning]) line.insertCell().textContent = text;
    return line;
  }));
  $("demoSave").disabled = !demoBytes;
  $("demoSave").dataset.name = name;
  demoShow();
}

function demoShow() {
  const now = binlogic.demoView();
  $("demoSteps").textContent = now.steps ?? 0;
  $("demoOutput").textContent = now.output ?? "";
  $("demoAccumulator").textContent = now.accumulator ?? "";
  $("demoStack").textContent = now.stack?.length ? now.stack.join("\n") : "empty";
  $("demoRows").querySelectorAll(".code-row").forEach((row, i) => {
    row.classList.toggle("next", i === now.next);
    if (i === now.next && now.steps) row.scrollIntoView({ block: "nearest" });
  });
  $("demoRun").disabled = $("demoReset").disabled = !demoBytes;
  $("demoStep").disabled = now.finished;
  if (demoBytes && now.finished && !$("demoMessage").textContent) demoSay("Finished without errors");
  return now;
}

function demoStep() {
  const error = binlogic.demoStep();
  if (error) demoSay(error, true);
  if (demoShow().finished || error) demoStop();
}

function demoRun() {
  if (demoTimer) { demoStop(); return; }
  demoSay("");
  if (binlogic.demoView().finished) binlogic.demoReset();
  demoTimer = setInterval(demoStep, 250);
  $("demoRun").textContent = "Pause";
  demoStep();
}

function demoStop() {
  clearInterval(demoTimer);
  demoTimer = 0;
  $("demoRun").textContent = "Run";
}

function demoSave() {
  const link = document.createElement("a");
  link.href = URL.createObjectURL(new Blob([demoBytes], { type: "application/octet-stream" }));
  link.download = $("demoSave").dataset.name;
  link.click();
  setTimeout(() => URL.revokeObjectURL(link.href), 10000);
}

// ---------- start ----------

$("run").onclick = () => { if (running) { stop(); show(false); } else start(); };
$("step").onclick = step;
$("undo").onclick = () => { stop(); binlogic.undo(); show(true); };
$("reset").onclick = load;
$("share").onclick = share;
$("speed").oninput = () => { const s = SPEEDS[$("speed").value]; $("speedText").textContent = s === Infinity ? "full speed" : `${s.toLocaleString("en")} per second`; };
$("program").oninput = () => { $("example").value = CUSTOM; edited(); };
$("program").onscroll = scrolled;
for (const id of ["input", "oneWay", "nondeterministic"]) $(id).oninput = () => { edited(); load(); };
$("tabTuring").onclick = () => choose("Turing");
$("tabLogic").onclick = () => choose("Logic");
$("tabDemo").onclick = () => { choose("Demo"); if (!demoBytes) demoProject(); };
$("demoRun").onclick = demoRun;
$("demoStep").onclick = () => { demoStop(); demoStep(); };
$("demoReset").onclick = () => { demoStop(); binlogic.demoReset(); demoSay(""); demoShow(); };
$("demoProject").onclick = demoProject;
$("demoOpen").onclick = () => $("demoFile").click();
$("demoFile").onchange = async () => {
  const file = $("demoFile").files[0];
  if (!file) return;
  if (file.size > 1e6) { demoSay("This file is too big for the demo", true); return; }
  demoOpen(file.name, new Uint8Array(await file.arrayBuffer()));
  $("demoFile").value = ""; // so the same file can be opened again
};
$("demoSave").onclick = demoSave;
$("logicForm").onsubmit = e => { e.preventDefault(); answer(e.submitter?.value ?? ""); };
new ResizeObserver(() => { if (!$("turing").hidden && !running) { const text = $("message").textContent, error = $("message").className, line = markedLine; show(false); if (error || !$("message").textContent) { say(text, Boolean(error)); mark(line, Boolean(error)); } } }).observe($("tape"));

for (const example of binlogic.examples) $("example").append(new Option(example.title));
$("example").append(new Option(CUSTOM));
$("example").onchange = () => {
  const example = binlogic.examples.find(e => e.title === $("example").value);
  if (example) open(example.program, example.input, example.oneWay, example.nondeterministic);
};

$("speed").oninput();
answer("");
const shared = location.hash.startsWith("#machine=") ? decode(location.hash.slice(9)) : null;
if (shared) {
  $("example").value = CUSTOM;
  open(shared.p, shared.i, Boolean(shared.w), Boolean(shared.n));
} else $("example").onchange();
