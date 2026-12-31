"use strict";
// Auld Lang Syne in G. Seven notes, all of them white keys: D E G A B, and D E again an octave higher.
const NOTES = [
  { name: "D", hue: "one", midi: 62 }, { name: "E", hue: "two", midi: 64 }, { name: "G", hue: "three", midi: 67 }, { name: "A", hue: "four", midi: 69 },
  { name: "B", hue: "five", midi: 71 }, { name: "D", hue: "one", midi: 74, hi: true }, { name: "E", hue: "two", midi: 76, hi: true },
];
const [D, E, G, A, B, d, e] = [0, 1, 2, 3, 4, 5, 6];
// A line is eight beats. It begins with the last beat of a bar: "Should".
const LINES = [
  [["Should", D, 1], ["auld", G, 1.5], ["ac-", G, .5], ["quain-", G, 1], ["tance", B, 1], ["be", A, 1.5], ["for-", G, .5], ["got", A, 1]],
  [["and", B, 1], ["nev-", G, 1.5], ["er", G, .5], ["brought", B, 1], ["to", d, 1], ["mind?", e, 3]],
  [["Should", e, 1], ["auld", d, 1.5], ["ac-", B, .5], ["quain-", B, 1], ["tance", G, 1], ["be", A, 1.5], ["for-", G, .5], ["got", A, 1]],
  [["and", B, 1], ["auld", G, 1.5], ["", E, .5], ["lang", E, 1], ["", D, 1], ["syne?", G, 3]],
  [["For", e, 1], ["auld", d, 1.5], ["", B, .5], ["lang", B, 1], ["", G, 1], ["syne,", A, 1.5], ["my", G, .5], ["dear,", A, 1]],
  [["for", e, 1], ["auld", d, 1.5], ["", B, .5], ["lang", B, 1], ["", d, 1], ["syne,", e, 3]],
  [["we’ll", e, 1], ["take", d, 1.5], ["a", B, .5], ["cup", B, 1], ["of", G, 1], ["kind-", A, 1.5], ["ness", G, .5], ["yet,", A, 1]],
  [["for", B, 1], ["auld", G, 1.5], ["", E, .5], ["lang", E, 1], ["", D, 1], ["syne.", G, 3]],
];
// Chords, by the beat of the line they come on.
const CHORDS = [
  { 1: "G", 5: "D" }, { 1: "G", 5: "C" }, { 1: "G", 5: "D" }, { 1: "C", 3: "D", 5: "G" },
  { 1: "G", 5: "D" }, { 1: "G", 5: "C" }, { 1: "G", 5: "D" }, { 1: "C", 3: "D", 5: "G" },
];
// The simpler versions. Two notes: G and A alone, one every two beats, and they fit under the tune. Easy: the tune without its quick notes.
const LEVELS = ["Two notes", "Easy", "All notes"], join = words => words.filter(Boolean).reduce((all, w) => all.endsWith("-") ? all.slice(0, -1) + w : `${all} ${w}`);
function easy(line) {
  const out = [];
  for (const [word, n, beats] of line) if (beats < 1) { const o = out[out.length - 1]; o[0] = join([o[0], word]); o[2] += beats; } else out.push([word, n, beats]);
  return out;
}
function two(line, chords) {
  const out = [[line[0][0], null, 1]];
  let beat = 0, chord;
  for (const [word, , beats] of line) {
    if (beat >= 1) {
      chord = chords[beat] || chord;
      const o = out[out.length - 1], fresh = out.length === 1 || o[2] >= 2;
      if (fresh) out.push([word, chord === "D" ? A : G, beats]); else { o[0] = join([o[0], word]); o[2] += beats; }
    }
    beat += beats;
  }
  return out;
}
const PARTS = [LINES.map((l, i) => two(l, CHORDS[i])), LINES.map(easy), LINES];
const BASS = { G: 55, C: 48, D: 50 };
const SPEEDS = [["Slow", 56], ["Medium", 76], ["As sung", 98]];

const $ = s => document.querySelector(s), $$ = s => [...document.querySelectorAll(s)];
const hue = n => `var(--${NOTES[n].hue})`, tone = n => NOTES[n].hue === "two" ? "#2a1c12" : "#fff";
const small = () => matchMedia("(max-width: 760px)").matches;
const dotted = (text, hi) => hi ? `<span class="dot">${text}</span>` : text;

let tab = "together", line = 0, speed = 0, whole = false, playing = null, simple = Number(localStorage.getItem("auld-level") ?? 0);
const grade = () => ["drums", "sing"].includes(tab) ? 2 : simple, inUse = () => grade() ? [0, 1, 2, 3, 4, 5, 6] : [G, A];

// ---------------------------------------------------------------- Drawings
const DEFS = `<defs>
  <linearGradient id="wood" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#b9743a"/><stop offset=".5" stop-color="#9a5a29"/><stop offset="1" stop-color="#6f3d1a"/></linearGradient>
  <linearGradient id="steel" x1="0" y1="0" x2="1" y2="0"><stop offset="0" stop-color="#8b938f"/><stop offset=".45" stop-color="#f1f3ee"/><stop offset="1" stop-color="#98a09b"/></linearGradient>
  <linearGradient id="steelh" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#f4f5ef"/><stop offset=".5" stop-color="#b9c0ba"/><stop offset="1" stop-color="#7f8883"/></linearGradient>
  <linearGradient id="ivory" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#e9dfc8"/><stop offset=".12" stop-color="#fffaf0"/><stop offset="1" stop-color="#f1e6cf"/></linearGradient>
  <linearGradient id="clay" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#5f93a5"/><stop offset="1" stop-color="#2e5b6d"/></linearGradient>
  <radialGradient id="lamp"><stop offset="0" stop-color="#fff" stop-opacity=".75"/><stop offset="1" stop-color="#fff" stop-opacity="0"/></radialGradient>
</defs>`;
/** A note as it lies on an instrument: its colour, its label, and a brass ring and a dot if it's one of the high two. */
function spot(n, x, y, r, label = NOTES[n].name, dot = NOTES[n].hi) {
  const s = r * (String(label).length > 2 ? .78 : 1.05);
  return `<g class="n" data-n="${n}"><circle class="glow" cx="${x}" cy="${y}" r="${r * 2}" fill="url(#lamp)"/><g class="spot">
    <circle cx="${x}" cy="${y}" r="${r}" fill="${hue(n)}" ${NOTES[n].hi ? `stroke="#e7c67c" stroke-width="${r * .15}"` : `stroke="#0003" stroke-width="2"`}/>
    <text x="${x}" y="${y + s * .35 + (dot ? r * .1 : 0)}" font-size="${s}" text-anchor="middle" fill="${tone(n)}">${label}</text>
    ${dot ? `<circle cx="${x}" cy="${y - r * .56}" r="${r * .1}" fill="${tone(n)}"/>` : ""}</g></g>`;
}
const svg = (w, h, body) => `<svg viewBox="0 0 ${w} ${h}" preserveAspectRatio="xMidYMid meet">${DEFS}${body}</svg>`;

const WHITE = [0, 2, 4, 5, 7, 9, 11];
/** Keys from one midi note to another. `left`: where the left hand goes. */
function keys(from, to, { left = [], x = 0, y = 0, w = 80, h = 330 } = {}) {
  let whites = "", blacks = "", marks = "", i = 0;
  for (let m = from; m <= to; m++) {
    const n = NOTES.findIndex(n => n.midi === m), at = x + i * w, l = left.find(l => l[1] === m);
    if (WHITE.includes(m % 12)) {
      whites += `<rect x="${at + 1.5}" y="${y}" width="${w - 3}" height="${h}" rx="7" fill="url(#ivory)" ${n >= 0 ? `class="n" data-n="${n}"` : ""}/>`;
      if (n >= 0) marks += spot(n, at + w / 2, y + h - w * .58, w * .39);
      if (l) marks += hand(l[0], at + w / 2, y + h - w * .58, w * .36);
      i++;
    } else {
      blacks += `<rect x="${at - w * .3}" y="${y}" width="${w * .6}" height="${h * .6}" rx="5" fill="#1b1512"/><rect x="${at - w * .22}" y="${y}" width="${w * .44}" height="${h * .55}" rx="4" fill="#3a302a"/>`;
      if (l) marks += hand(l[0], at, y + h * .6 - w * .42, w * .29);
    }
  }
  return whites + blacks + marks;
}
const hand = (name, x, y, r) => `<g class="b" data-b="${name}"><rect class="spot" x="${x - r}" y="${y - r}" width="${2 * r}" height="${2 * r}" rx="${r * .3}" fill="#3b2a1c" stroke="#e7c67c" stroke-width="3"/><text x="${x}" y="${y + r * .38}" font-size="${r * 1.1}" text-anchor="middle" fill="#e7c67c">${name}</text></g>`;

function piano() {
  if (small()) return svg(800, 330, keys(60, 76, { w: 80 }));
  const w = 84, all = 17 * w + 60;
  return svg(all, 452, `<rect width="${all}" height="92" rx="14" fill="url(#wood)"/><rect y="60" width="${all}" height="386" rx="10" fill="#5a3015"/>
    <text x="${30 + 2.5 * w}" y="58" font-size="36" text-anchor="middle" fill="#f3e7cd">${grade() ? "left hand" : ""}</text><text x="${30 + 12.5 * w}" y="58" font-size="36" text-anchor="middle" fill="#f3e7cd">${grade() ? "right hand: the tune" : ""}</text>
    ${keys(48, 76, { left: grade() ? [["C", 48], ["D", 50], ["G", 55]] : [], x: 30, y: 84, w, h: 348 })}`);
}
// A melodion in G: the button, counted from the chin, and whether one pushes (or pulls). An octave above the others, where the
// row has every note. A one-row in G and the G row of a D/G are the same here: https://forum.melodeon.net/index.php?page=keyboard_1_row
const BUTTONS = [[5, 1], [5, 0], [6, 1], [7, 0], [7, 1], [8, 1], [9, 0]];
const squeeze = push => `<path d="${push ? "M0 9H11V3L20 12L11 21V15H0ZM44 9H33V3L24 12L33 21V15H44Z" : "M20 9H9V3L0 12L9 21V15H20ZM24 9H35V3L44 12L35 21V15H24Z"}" fill="currentColor"/>`;
const pushed = push => `<svg viewBox="0 0 44 24" style="height:.62em;width:auto">${squeeze(push)}</svg>`;
function melodion() {
  const w = 104, x0 = small() ? 30 : 470, X = b => x0 + (b - .5) * w, y = 226;
  let out = `<rect x="${x0 - 24}" y="140" width="${10 * w + 48}" height="172" rx="24" fill="url(#wood)"/><rect x="${x0 - 12}" y="152" width="${10 * w + 24}" height="148" rx="16" fill="none" stroke="#e7c67c" stroke-width="3"/>`;
  for (let b = 1; b <= 10; b++) {
    const used = inUse().some(n => BUTTONS[n][0] === b);
    out += `<g opacity="${used ? 1 : .42}"><circle cx="${X(b)}" cy="${y + 4}" r="37" fill="#0005"/><circle cx="${X(b)}" cy="${y}" r="37" fill="url(#ivory)" stroke="#e7c67c" stroke-width="5"/><text x="${X(b)}" y="${y + 15}" font-size="42" text-anchor="middle" fill="#2a1c12">${b}</text></g>`;
  }
  BUTTONS.forEach(([b, push], n) => out += `<g class="n" data-n="${n}"><path d="M${X(b) - 5} ${push ? 100 : 268}h10v84h-10z" fill="${hue(n)}"/></g>` + spot(n, X(b), push ? 60 : 392, 46));
  const say = (push, y) => `<svg x="${X(1) - 36}" y="${y - 40}" width="88" height="48" viewBox="0 0 44 24" color="#f3e7cd">${squeeze(push)}</svg><text x="${X(1) + 72}" y="${y}" font-size="54" fill="#f3e7cd">${push ? "push" : "pull"}</text>`;
  out += say(1, 78) + say(0, 410);
  if (small()) return svg(1100, 450, out);
  const pleats = Array.from({ length: 7 }, (_, i) => `<path d="M${130 + i * 20} 124l10 -12l10 12V336l-10 12l-10 -12z" fill="${i % 2 ? "#a5322a" : "#8c2f24"}" stroke="#e7c67c" stroke-width="2"/>`).join("");
  return svg(1540, 450, `<g class="box"><g class="pleats">${pleats}</g><g class="end"><rect x="40" y="104" width="90" height="250" rx="16" fill="url(#wood)"/><rect x="50" y="114" width="70" height="230" rx="10" fill="none" stroke="#e7c67c" stroke-width="3"/><circle cx="85" cy="206" r="11" fill="url(#ivory)"/><circle cx="85" cy="246" r="11" fill="url(#ivory)"/></g>
    <rect x="270" y="104" width="104" height="250" rx="16" fill="url(#wood)"/><rect x="280" y="114" width="84" height="230" rx="10" fill="none" stroke="#e7c67c" stroke-width="3"/>${Array.from({ length: 10 }, (_, i) => `<circle cx="336" cy="${132 + i * 21.5}" r="7.5" fill="url(#ivory)"/>`).join("")}
    <text x="336" y="86" font-size="34" text-anchor="middle" fill="#f3e7cd">chin</text><text x="336" y="396" font-size="34" text-anchor="middle" fill="#f3e7cd">knee</text></g>${out}`);
}
function marimba() {
  const w = 128, bars = [60, 62, 64, 65, 67, 69, 71, 72, 74, 76];
  let front = "", back = "", pipes = "";
  bars.forEach((m, i) => {
    const n = NOTES.findIndex(n => n.midi === m), x = 30 + i * w, h = 262 - i * 10, y = 116 + i * 4;
    pipes += `<rect x="${x + 34}" y="${y + h - 10}" width="${w - 80}" height="${60 - i * 5}" rx="12" fill="url(#steel)" opacity=".5"/>`;
    front += `<g ${n >= 0 ? `class="n" data-n="${n}"` : `opacity=".55"`}><rect x="${x}" y="${y}" width="${w - 12}" height="${h}" rx="12" fill="url(#wood)"/><rect x="${x + 8}" y="${y + 6}" width="${w - 28}" height="10" rx="5" fill="#fff2"/>
      <circle cx="${x + w / 2 - 6}" cy="${y + 26}" r="6" fill="#3c2210"/><circle cx="${x + w / 2 - 6}" cy="${y + h - 26}" r="6" fill="#3c2210"/></g>${n >= 0 ? spot(n, x + w / 2 - 6, y + h / 2, 44) : ""}`;
    if ([61, 63, 66, 68, 70, 73, 75].includes(m + 1)) back += `<rect x="${x + w * .56}" y="${6 + i * 4}" width="${w * .78}" height="122" rx="12" fill="#5d3317"/>`;
  });
  return svg(1330, 440, pipes + back + front);
}
// The tines of a 17-key kalimba in C, from left to right, as steps of its scale: the longest is in the middle.
const TINES = [[2, 2], [7, 1], [5, 1], [3, 1], [1, 1], [6, 0], [4, 0], [2, 0], [1, 0], [3, 0], [5, 0], [7, 0], [2, 1], [4, 1], [6, 1], [1, 2], [3, 2]];
const TINE = { "2,0": D, "3,0": E, "5,0": G, "6,0": A, "7,0": B, "2,1": d, "3,1": e };
function kalimba() {
  const w = 62;
  let out = `<path d="M40 40Q40 0 90 0H1090Q1140 0 1140 40V360Q1140 480 1000 480H180Q40 480 40 360Z" fill="url(#wood)"/><circle cx="590" cy="428" r="34" fill="#26150a"/>
    <rect x="50" y="66" width="1080" height="20" rx="10" fill="url(#steelh)"/>`;
  TINES.forEach(([step, up], i) => {
    const n = TINE[`${step},${up}`], x = 64 + i * w, far = Math.abs(i - 8), h = 300 - far * 21;
    out += `<g ${n !== undefined ? `class="n" data-n="${n}"` : `opacity=".5"`}><rect x="${x + 8}" y="18" width="${w - 16}" height="${h + 72}" rx="16" fill="url(#steel)"/>`;
    out += n === undefined ? `<text x="${x + w / 2}" y="${h + 66}" font-size="28" text-anchor="middle" fill="#5b625e">${step}</text>` : "";
    out += "</g>" + (n !== undefined ? spot(n, x + w / 2, h + 52, 33, step) : "");
  });
  out += `<rect x="50" y="90" width="1080" height="14" rx="8" fill="#26150a" opacity=".5"/>
    <text x="250" y="440" font-size="38" text-anchor="middle" fill="#f6ead0">left thumb</text><text x="930" y="440" font-size="38" text-anchor="middle" fill="#f6ead0">right thumb</text>`;
  return svg(1180, 480, out);
}
// String (0 is G, the thickest) and fret.
const FRETS = [[1, 0], [1, 2], [1, 5], [2, 0], [2, 2], [2, 5], [3, 0]], STRINGS = ["G", "D", "A", "E"];
function mandolin() {
  const top = 70, gap = 88, x0 = 250, w = 138, y = s => top + (3 - s) * gap, X = f => f ? x0 + (f - .5) * w : x0 - 78;
  let out = `<path d="M${x0 - 8} 20H${x0 + 7 * w + 20}V${top + 3 * gap + 50}H${x0 - 8}Z" fill="#4a2a16"/><rect x="${x0 - 14}" y="18" width="16" height="${3 * gap + 104}" rx="4" fill="#f3e7cd"/>`;
  for (let f = 1; f <= 7; f++) out += `<rect x="${x0 + f * w - 4}" y="20" width="7" height="${3 * gap + 100}" fill="url(#steel)"/><text x="${x0 + (f - .5) * w}" y="${top + 3 * gap + 96}" font-size="34" text-anchor="middle" fill="#f3e7cd" opacity="${[2, 5].includes(f) ? 1 : .45}">${f}</text>`;
  for (const f of [5, 7]) out += `<circle cx="${x0 + (f - .5) * w}" cy="${top + 1.5 * gap}" r="7" fill="#f3e7cd" opacity=".75"/>`;
  STRINGS.forEach((s, i) => { const t = 6 - i; out += `<rect x="${x0 - 14}" y="${y(i) - 9 - t / 2}" width="${7 * w + 34}" height="${t}" fill="#dfe3dc"/><rect x="${x0 - 14}" y="${y(i) + 9 - t / 2}" width="${7 * w + 34}" height="${t}" fill="#dfe3dc"/><text x="80" y="${y(i) + 15}" font-size="46" text-anchor="middle" fill="#f3e7cd">${s}</text>`; });
  out += `<text x="${X(0)}" y="${top + 3 * gap + 96}" font-size="34" text-anchor="middle" fill="#f3e7cd">open</text>`;
  FRETS.forEach(([s, f], n) => out += spot(n, X(f), y(s), 36));
  if (small() || !grade()) return svg(1240, 440, out);
  const box = (name, frets, at) => `<g transform="translate(${at} 74)"><text x="60" y="-22" font-size="46" text-anchor="middle" fill="#e7c67c">${name}</text><rect x="0" y="0" width="120" height="9" fill="#f3e7cd"/>
    ${[0, 1, 2, 3].map(s => `<path d="M${s * 40} 0V245" stroke="#f3e7cd" stroke-width="3"/>`).join("")}${[1, 2, 3, 4, 5].map(f => `<path d="M0 ${f * 49}H120" stroke="#f3e7cd88" stroke-width="2.5"/>`).join("")}
    ${frets.map((f, s) => f ? `<circle cx="${s * 40}" cy="${f * 49 - 22}" r="17" fill="#e7c67c"/>` : `<circle cx="${s * 40}" cy="270" r="9" fill="none" stroke="#f3e7cd" stroke-width="3"/>`).join("")}</g>`;
  return svg(1860, 440, out + box("G", [0, 0, 2, 3], 1330) + box("C", [0, 2, 3, 0], 1510) + box("D", [2, 0, 0, 2], 1690));
}
// Hole, and whether one blows (or draws).
const HOLES = [[1, 0], [2, 1], [3, 1], [3, 0], [4, 0], [5, 0], [6, 1]];
const way = (blow, colour = "currentColor") => `<svg viewBox="0 0 20 24" style="height:.72em;width:auto"><path d="${blow ? "M10 1L19 12H13V23H7V12H1Z" : "M10 23L19 12H13V1H7V12H1Z"}" fill="${colour}"/></svg>`;
function harmonica() {
  const w = 96, x0 = 70, X = h => x0 + (h - .5) * w;
  let out = `<rect x="10" y="126" width="${12 * w + 140}" height="200" rx="52" fill="url(#steelh)"/><rect x="${12 * w + 142}" y="196" width="60" height="54" rx="14" fill="url(#steelh)"/><rect x="${x0 - 16}" y="182" width="${12 * w + 32}" height="88" rx="20" fill="#1b1512"/>`;
  for (let h = 1; h <= 12; h++) {
    const used = inUse().some(n => HOLES[n][0] === h);
    out += `<rect x="${X(h) - 34}" y="196" width="68" height="60" rx="12" fill="${used ? "#f6ead0" : "#4b443c"}"/><text x="${X(h)}" y="241" font-size="44" text-anchor="middle" fill="${used ? "#2a1c12" : "#a79e8d"}">${h}</text>`;
  }
  HOLES.forEach(([h, blow], n) => {
    const y = blow ? 48 : 404, tip = blow ? 104 : 348, up = blow ? 1 : -1;
    out += `<g class="n" data-n="${n}"><path d="M${X(h)} ${tip}l30 ${34 * up}h-17v${26 * up}h-26v${-26 * up}h-17z" fill="${hue(n)}"/></g>` + spot(n, X(h), y, 46);
  });
  const arrow = (up, x, y) => `<svg x="${x}" y="${y}" width="40" height="48" viewBox="0 0 20 24"><path d="${up ? "M10 1L19 12H13V23H7V12H1Z" : "M10 23L19 12H13V1H7V12H1Z"}" fill="#f3e7cd"/></svg>`;
  out += `${arrow(true, X(8) - 40, 26)}<text x="${X(8) + 20}" y="68" font-size="54" fill="#f3e7cd">blow</text>${arrow(false, X(8) - 40, 382)}<text x="${X(8) + 20}" y="424" font-size="54" fill="#f3e7cd">breathe in</text>`;
  return svg(1370, 450, out);
}
// Which holes are covered, on a 12-hole ocarina in C: left index, middle, ring, little finger; right index, middle, ring, little finger; left thumb,
// right thumb. Checked against https://pureocarinas.com/ocarina-fingering-system
const COVER = ["1111 1110 11", "1111 1100 11", "1111 0000 11", "1101 0000 11", "1001 0000 11", "0001 0000 01", "0001 0000 00"].map(s => [...s.replace(/ /g, "")].map(Number));
const HOLE = [[112, 40, 11], [139, 56, 14], [168, 70, 12.5], [200, 82, 12.5], [172, 116, 14], [207, 124, 12.5], [241, 131, 13], [270, 146, 10.5]];
function ocarina1(n, plain) {
  const on = COVER[n], full = plain ? "#1b1512" : hue(n), rim = plain ? "#1b1512" : "#f6ead0";
  const hole = ([x, y, r], k) => `<circle cx="${x}" cy="${y}" r="${r}" fill="${on[k] ? full : "#fbf4e2"}" stroke="${rim}" stroke-width="${on[k] ? 3.5 : 3}"/>`;
  return `<path d="M62 22C58 6 72 2 88 6C150 16 268 78 318 138C330 156 312 166 290 162C246 156 206 146 168 142C140 140 120 148 98 160L62 178C54 182 48 178 44 170L38 154C36 146 38 142 46 138L82 118C96 108 92 92 86 78Z" fill="${plain ? "#f6ead0" : "url(#clay)"}" stroke="${plain ? "#1b1512" : "#9cc3cf"}" stroke-width="3"/>
    <circle cx="118" cy="74" r="4.5" fill="#fbf4e2" stroke="${rim}" stroke-width="2"/><circle cx="228" cy="103" r="4.5" fill="#fbf4e2" stroke="${rim}" stroke-width="2"/>
    ${HOLE.map(hole).join("")}${hole([26, 84, 15], 8)}${hole([124, 192, 15], 9)}`;
}
function ocarina() {
  const cell = (n, x, y, k) => `<g class="n" data-n="${n}" transform="translate(${x} ${y}) scale(${k})"><circle class="glow" cx="170" cy="100" r="230" fill="url(#lamp)"/><g class="spot">${ocarina1(n)}</g></g>${spot(n, x + 300 * k, y + 34 * k, 34 * k)}`;
  if (!grade()) return small() ? svg(760, 330, cell(G, 10, 40, 1.02) + cell(A, 395, 40, 1.02)) : svg(1660, 520, cell(G, 90, 30, 2.05) + cell(A, 880, 30, 2.05));
  if (small()) return svg(760, 1020, NOTES.map((_, n) => cell(n, (n % 2) * 385 + 10, Math.floor(n / 2) * 256 + 6, 1.02)).join("") + `<g fill="#f3e7cd" font-size="27"><text x="410" y="860">Round and full:</text><text x="410" y="892">cover it.</text><text x="410" y="940">Far left: left thumb.</text><text x="410" y="972">Below: right thumb.</text></g>`);
  const at = [[0, 0], [1, 0], [2, 0], [3, 0], [.5, 1], [1.5, 1], [2.5, 1]];
  return svg(1660, 520, at.map(([x, y], n) => cell(n, x * 420 + 20, y * 268 + 6, 1.12)).join(""));
}

const KIT = [["Hi-hat", "var(--two)"], ["Snare", "var(--four)"], ["Kick", "var(--one)"]];
const BEATS = [["Start", [[], [], [0, 4]]], ["Then", [[], [2, 6], [0, 4]]], ["All of it", [[0, 1, 2, 3, 4, 5, 6, 7], [2, 6], [0, 4]]]];
let level = 0;
function drums() {
  const now = BEATS[level][1];
  const lit = (k, shape) => `<g class="part" data-k="${k}">${shape("", 1)}<g class="lit">${shape("#fff", 0)}</g></g>`;
  const e = (x, y, rx, ry, fill, extra = "") => `<ellipse cx="${x}" cy="${y}" rx="${rx}" ry="${ry}" fill="${fill}" ${extra}/>`;
  const kit = `<svg viewBox="0 0 640 430" preserveAspectRatio="xMidYMid meet">${DEFS}
    <path d="M130 150V400M90 412L130 372L170 412M520 96V400M480 412L520 372L560 412" stroke="#b9c0ba" stroke-width="8" fill="none" stroke-linecap="round"/>
    ${lit(2, (f) => `<circle cx="340" cy="270" r="138" fill="${f || "#8c2f24"}"/><circle cx="340" cy="270" r="116" fill="${f || "#f6ead0"}"/>${f ? "" : `<circle cx="340" cy="270" r="138" fill="none" stroke="#e7c67c" stroke-width="7"/>`}`)}
    ${e(270, 104, 72, 24, "#f6ead0")}<path d="M198 104V150Q270 190 342 150V104Q270 146 198 104Z" fill="#8c2f24"/>${e(416, 104, 72, 24, "#f6ead0")}<path d="M344 104V150Q416 190 488 150V104Q416 146 344 104Z" fill="#8c2f24"/>
    ${lit(1, (f) => `<path d="M86 256V312Q168 352 250 312V256Q168 300 86 256Z" fill="${f || "#b9c0ba"}"/>${e(168, 256, 82, 27, f || "#fffaf0", `stroke="#e7c67c" stroke-width="5"`)}`)}
    ${lit(0, (f) => `${e(130, 160, 88, 15, f || "#a97f37")}${e(130, 146, 88, 15, f || "#e7c67c")}`)}
    ${e(520, 92, 104, 17, "#e7c67c", `transform="rotate(9 520 92)"`)}</svg>`;
  const cells = KIT.map(([name, colour], k) => `<span>${name}</span>` + Array.from({ length: 8 }, (_, i) => `<i data-k="${k}" data-i="${i}" style="--k:${colour}" class="${now[k].includes(i) ? "hit" : ""}"></i>`).join("")).join("");
  return `<div class="kit">${kit}<div class="grid"><span></span>${["1", "&", "2", "&", "3", "&", "4", "&"].map((b, i) => `<b class="${i % 2 ? "off" : ""}">${b}</b>`).join("")}${cells}
    <div class="steps">${BEATS.map(([name], i) => `<button data-level="${i}" ${i === level ? "aria-current=true" : ""}>${name}</button>`).join("")}</div></div></div>`;
}

const plain = n => NOTES[n].name;
const TABS = {
  together: { name: "Together", voice: "piano", draw() {
    const row = (name, f) => `<span>${name}</span>` + inUse().map(n => `<button class="cell ${NOTES[n].hi ? "hi" : ""}" data-n="${n}" style="--c:${hue(n)};--t:${tone(n)}">${f(n)}</button>`).join("");
    return `<div class="chart" style="--n:${inUse().length}">${row("Piano · Marimba", n => dotted(NOTES[n].name, NOTES[n].hi))}
      ${row("Melodion", n => `<span class="way">${BUTTONS[n][0]}${pushed(BUTTONS[n][1])}</span>`)}
      ${row("Kalimba", n => dotted([2, 3, 5, 6, 7, 2, 3][n], NOTES[n].hi))}
      ${row("Mandolin", n => `<span>${STRINGS[FRETS[n][0]]} <small>${FRETS[n][1] || "open"}</small></span>`)}
      ${row("Harmonica", n => `<span class="way">${HOLES[n][0]}${way(HOLES[n][1])}</span>`)}
      ${row("Ocarina", n => `<svg viewBox="4 -2 326 216">${ocarina1(n, true)}</svg>`)}</div>`;
  }, first: ["Only <b>G</b> and <b>A</b>", "Play on every <b>second beat</b>", "It fits under the <b>whole song</b>"], tips: ["Same colour, <b>same note</b>", "Long shape, <b>long note</b>", "Everything is in <b>G</b>"] },
  piano: { name: "Piano", voice: "piano", draw: piano, first: ["<b>Two keys</b>, two fingers", "Hold each one until the <b>next</b>"], tips: ["Right thumb on <b>G</b>, little finger on the high <b>D</b>", "Left hand: <b>one note</b>, the letter over the tune"] },
  melodion: { name: "Melodion", voice: "box", draw: melodion, label: n => `<span class="way">${BUTTONS[n][0]}${pushed(BUTTONS[n][1])}</span>`, first: ["<b>6 push</b>, <b>7 pull</b>", "Count the buttons from your <b>chin</b>", "Two rows? The <b>G row</b>"], tips: ["Count the buttons from your <b>chin</b>", "Two rows? The <b>G row</b>", "Tune first, <b>left hand later</b>"] },
  marimba: { name: "Marimba", voice: "wood", draw: marimba, first: ["<b>One mallet each</b>", "Hit the <b>middle</b> of the bar"], tips: ["Two mallets, <b>taking turns</b>", "Hit the <b>middle</b> of the bar", "Long note: <b>many quick little hits</b>"] },
  kalimba: { name: "Kalimba", voice: "tine", draw: kalimba, label: n => [2, 3, 5, 6, 7, 2, 3][n], first: ["Right thumb: <b>5</b>", "Left thumb: <b>6</b>", "Slide the nail <b>down and off</b>"], tips: [`Left thumb: <b>2 6 <span class="dot">3</span></b>`, `Right thumb: <b>3 5 7 <span class="dot">2</span></b>`, "Slide the nail <b>down and off</b>"] },
  mandolin: { name: "Mandolin", voice: "pluck", draw: mandolin, label: n => `${STRINGS[FRETS[n][0]]}${FRETS[n][1]}`, first: ["G: ring finger on <b>D string, fret 5</b>", "A: <b>no finger</b>, just the A string"], tips: ["Fret 2: <b>first finger</b>", "Fret 5: <b>ring finger</b>", "<b>D2</b>: D string, fret 2. <b>D0</b>: open"] },
  harmonica: { name: "Harmonica", voice: "reed", draw: harmonica, label: n => `<span class="way">${HOLES[n][0]}${way(HOLES[n][1])}</span>`, first: ["Stay on <b>hole 3</b>", "Out is <b>G</b>, in is <b>A</b>", "Leave the <b>button</b> alone"], tips: ["Leave the <b>button</b> alone", "Only holes <b>1 to 6</b>", "Lips round <b>one hole</b>, as if to whistle"] },
  ocarina: { name: "Ocarina", voice: "flute", draw: ocarina, first: ["From G to A: <b>lift one finger</b>", "Coloured: <b>covered</b>. White: <b>open</b>", "Far left: <b>left thumb</b>. Below: <b>right thumb</b>"], tips: ["Coloured: <b>covered</b>. White: <b>open</b>", "Far left: <b>left thumb</b>. Below: <b>right thumb</b>", "Blow low notes softly"] },
  drums: { name: "Drums", voice: "piano", draw: drums, tips: ["Count <b>1 2 3</b>, and “Should” is <b>4</b>", "No drums? <b>Foot, clap, and tap the table</b>", "Crash on <b>“For AULD”</b>"] },
  sing: { name: "Sing", voice: "piano", draw: () => `<div class="words"><p><em>First</em>Should auld acquaintance be forgot,
    and never brought to mind?
    Should auld acquaintance be forgot,
    and auld lang syne?</p><p><em>Chorus</em>For auld lang syne, my dear,
    for auld lang syne,
    we’ll take a cup of kindness yet,
    for auld lang syne.</p><p><em>Last</em>And there’s a hand, my trusty friend,
    and give a hand of thine,
    and we’ll take a right good-willie waught,
    for auld lang syne.</p></div>`.replace(/\n +/g, "\n"), tips: ["Say <b>sign</b>, not zyne", "It means <b>times long gone</b>", "<b>Waught</b>: a good long drink", "Cross your arms only at <b>“And there’s a hand”</b>"] },
};

// ---------------------------------------------------------------- What is on
function paintScore() {
  const label = TABS[tab].label || plain;
  let beat = 0;
  $("#notes").style.gridTemplateColumns = PARTS[grade()][line].map(n => small() ? `minmax(0,${.9 + n[2] * .35}fr)` : `minmax(0,${n[2] * .85 + .15}fr)`).join(" ");
  $("#notes").innerHTML = PARTS[grade()][line].map(([word, n, beats], i) => {
    if (n === null) { beat += beats; return `<div class="note rest"><span class="word">${word}</span></div>`; }
    const chord = grade() && CHORDS[line][beat]; beat += beats;
    return `<button class="note ${NOTES[n].hi ? "hi" : ""} ${beats < 1 ? "short" : ""}" data-n="${n}" data-i="${i}" aria-label="${word} ${NOTES[n].name}" style="--c:${hue(n)};--t:${tone(n)};--h:${n}">
      ${chord ? `<span class="chord">${chord}</span>` : ""}<span class="pill">${dotted(label(n), NOTES[n].hi && !["mandolin", "harmonica", "melodion"].includes(tab))}</span><span class="word">${word}</span></button>`;
  }).join("");
  $$("#lines button").forEach((b, i) => i === line ? b.setAttribute("aria-current", "true") : b.removeAttribute("aria-current"));
}
function paintControls() {
  $("#levels").hidden = ["drums", "sing"].includes(tab);
  $$("#levels button").forEach((b, i) => i === simple ? b.setAttribute("aria-current", "true") : b.removeAttribute("aria-current"));
  $("#speed").textContent = SPEEDS[speed][0];
  $("#loop").textContent = whole ? "Whole song" : "This line";
  $("#go").innerHTML = playing ? `<svg viewBox="0 0 20 20"><rect width="20" height="20" rx="3" fill="currentColor"/></svg>Stop` : `<svg viewBox="0 0 20 20"><path d="M2 0L20 10L2 20Z" fill="currentColor"/></svg>Play`;
}
function paint() {
  $$("#tabs button").forEach(b => b.dataset.tab === tab ? b.setAttribute("aria-current", "page") : b.removeAttribute("aria-current"));
  const t = TABS[tab];
  $("#stage").innerHTML = `<div class="pic">${t.draw()}</div><ul class="tips">${(grade() ? t.tips : t.first).map(t => `<li>${t}</li>`).join("")}</ul>`;
  $$("#stage .pic g.n").forEach(g => g.classList.toggle("away", !inUse().includes(Number(g.dataset.n))));
  paintScore(); paintControls();
}
function show(name) {
  tab = TABS[name] ? name : "together";
  if (location.hash.slice(1) !== tab) history.replaceState(null, "", "#" + tab);
  paint();
  $(`#tabs [data-tab=${tab}]`).scrollIntoView({ inline: "center", block: "nearest" });
}
function light(n, i) {
  $$("#stage .on, #notes .on").forEach(e => e.classList.remove("on"));
  if (n === null) return;
  $(".box")?.setAttribute("class", `box ${BUTTONS[n][1] ? "push" : "pull"}`);
  $$(`#stage [data-n="${n}"]`).forEach(e => e.classList.add("on"));
  if (i !== undefined) $(`#notes [data-i="${i}"]`)?.classList.add("on");
}

// ---------------------------------------------------------------- Sound
let ctx, out;
function wake() {
  if (!ctx) {
    ctx = new (window.AudioContext || window.webkitAudioContext)();
    out = ctx.createDynamicsCompressor(); out.connect(ctx.destination);
  }
  if (ctx.state !== "running") ctx.resume();
  if (!wake.lock) { wake.lock = true; navigator.wakeLock?.request("screen").catch(() => wake.lock = false); }
}
const hz = m => 440 * 2 ** ((m - 69) / 12);
// Overtones: how high, how loud, how soon gone. `hold`: as long as one blows.
const VOICES = {
  piano: { parts: [[1, .5, 1.5], [2, .2, 1], [3, .09, .7], [4, .05, .4]] },
  wood: { parts: [[1, .7, .75], [3.93, .16, .14], [9.2, .05, .05]] },
  tine: { parts: [[1, .6, 1.5], [5.8, .07, .12], [2, .06, .8]] },
  pluck: { parts: [[1, .3, .7], [2, .24, .55], [3, .15, .4], [4, .1, .3], [5, .06, .2], [1.004, .28, .7]] },
  reed: { hold: true, parts: [[1, .2], [2, .13], [3, .1], [4, .05], [5, .04], [1.003, .14]] },
  box: { hold: true, up: 12, parts: [[.5, .15], [1, .1], [1.005, .08], [1.5, .05], [2, .035], [3, .015]] },
  flute: { hold: true, up: 12, parts: [[1, .4], [2, .03], [3, .02]] },
};
let live = [];
function sound(voice, midi, at, long, loud = 1) {
  const v = VOICES[voice];
  for (const [ratio, gain, fades] of v.parts) {
    const o = ctx.createOscillator(), g = ctx.createGain(), end = v.hold ? at + long : at + Math.max(fades * 2.2, .1);
    o.frequency.value = hz(midi + (v.up || 0)) * ratio;
    g.gain.setValueAtTime(0, at);
    g.gain.linearRampToValueAtTime(gain * loud * .5, at + (v.hold ? .05 : .005));
    if (v.hold) { g.gain.setValueAtTime(gain * loud * .5, Math.max(at + .05, end - .07)); g.gain.linearRampToValueAtTime(0, end); }
    else g.gain.setTargetAtTime(0, at + .006, fades / 2.6);
    o.connect(g).connect(out); o.start(at); o.stop(end + .1);
    live.push(o); o.onended = () => live = live.filter(l => l !== o);
  }
}
let hiss;
function hit(k, at, loud = 1) {
  const g = ctx.createGain(); g.connect(out);
  if (k === 2) {
    const o = ctx.createOscillator(); o.frequency.setValueAtTime(130, at); o.frequency.exponentialRampToValueAtTime(45, at + .12);
    g.gain.setValueAtTime(.8 * loud, at); g.gain.exponentialRampToValueAtTime(.001, at + .28); o.connect(g); o.start(at); o.stop(at + .3); live.push(o); return;
  }
  if (!hiss) { hiss = ctx.createBuffer(1, ctx.sampleRate * .3, ctx.sampleRate); const a = hiss.getChannelData(0); for (let i = 0; i < a.length; i++) a[i] = Math.random() * 2 - 1; }
  const s = ctx.createBufferSource(), f = ctx.createBiquadFilter(); s.buffer = hiss;
  f.type = k === 1 ? "bandpass" : "highpass"; f.frequency.value = k === 1 ? 1900 : 8000; f.Q.value = .6;
  const long = k === 1 ? .16 : .05; g.gain.setValueAtTime((k === 1 ? .5 : .16) * loud, at); g.gain.exponentialRampToValueAtTime(.001, at + long);
  s.connect(f).connect(g); s.start(at); s.stop(at + long + .02); live.push(s);
}
function tick(at, high) { const o = ctx.createOscillator(), g = ctx.createGain(); o.type = "square"; o.frequency.value = high ? 1300 : 950; g.gain.setValueAtTime(.09, at); g.gain.exponentialRampToValueAtTime(.001, at + .06); o.connect(g).connect(out); o.start(at); o.stop(at + .07); live.push(o); }

/** Plays one line after the other, each put in a little before its time. */
function play() {
  wake(); stop();
  const beat = 60 / SPEEDS[speed][1], from = ctx.currentTime + .15;
  for (let b = 0; b < 3; b++) tick(from + b * beat, b === 0);
  playing = { beat, next: from + 3 * beat, line, events: [0, 1, 2].map(b => ({ at: from + b * beat, count: b + 1 })), timer: 0, frame: 0, sounds: [] };
  const fill = () => {
    while (playing && playing.next < ctx.currentTime + .4) {
      const at = playing.next, l = playing.line, voice = TABS[tab].voice;
      let b = 0;
      if (!grade()) { let q = 0; for (const [, n, beats] of LINES[l]) { sound("piano", NOTES[n].midi, at + q * beat, beats * beat, .3); q += beats; } }
      PARTS[grade()][l].forEach(([, n, beats], i) => {
        const t = at + b * beat; if (n === null) { b += beats; return; }
        sound(voice, NOTES[n].midi, t, beats * beat * .96, 1);
        playing.events.push({ at: t, n, i, line: l }); b += beats;
      });
      const chords = Object.entries(CHORDS[l]).map(([b, name]) => [Number(b), name]);
      for (let b = 1; b < 8; b += 2) { const name = chords.filter(c => c[0] <= b).pop()[1]; if (tab !== "drums") sound("piano", BASS[name], at + b * beat, beat, grade() ? .5 : .3); playing.events.push({ at: at + b * beat, bass: name }); }
      for (let h = 0; h < 16; h++) {
        const i = (h + 6) % 8, t = at + h * beat / 2; playing.events.push({ at: t, step: i });
        if (tab === "drums") BEATS[level][1].forEach((steps, k) => steps.includes(i) && hit(k, t));
      }
      playing.next += 8 * beat;
      if (whole) playing.line = (l + 1) % LINES.length;
    }
  };
  fill(); playing.timer = setInterval(fill, 100);
  const frame = () => {
    if (!playing) return;
    const now = ctx.currentTime - (ctx.outputLatency || 0);
    playing.events.sort((a, b) => a.at - b.at);
    while (playing.events.length && playing.events[0].at <= now) {
      const e = playing.events.shift();
      if (e.count) $("#go").textContent = e.count;
      if (e.n !== undefined) {
        if (e.line !== line) { line = e.line; paintScore(); }
        if (/^\d$/.test($("#go").textContent)) paintControls();
        light(e.n, e.i);
      }
      if (e.bass) $$("#stage .b").forEach(b => b.classList.toggle("on", b.dataset.b === e.bass));
      if (e.step !== undefined && tab === "drums") {
        $$(".grid i").forEach(c => c.classList.toggle("now", Number(c.dataset.i) === e.step));
        $$(".part").forEach(p => { const yes = BEATS[level][1][p.dataset.k].includes(e.step); p.classList.toggle("on", yes); if (yes) setTimeout(() => p.classList.remove("on"), 140); });
      }
    }
    playing.frame = requestAnimationFrame(frame);
  };
  paintControls(); frame();
}
function stop() {
  if (!playing) return;
  clearInterval(playing.timer); cancelAnimationFrame(playing.frame); playing = null;
  for (const o of live) try { o.stop(); } catch { /* it has ended by itself */ }
  live = []; light(null); $$(".b.on, .now").forEach(e => e.classList.remove("on", "now")); paintControls();
}
const again = () => { if (playing) play(); };
function go(to) { const on = playing; stop(); line = (to + LINES.length) % LINES.length; paintScore(); if (on) play(); }

// ---------------------------------------------------------------- Hands
$("#tabs").innerHTML = Object.entries(TABS).map(([id, t]) => `<button data-tab="${id}">${t.name}</button>`).join("");
$("#levels").innerHTML = LEVELS.map((name, i) => `<button data-simple="${i}">${name}</button>`).join("");
$("#lines").innerHTML = LINES.map((_, i) => `${i === 0 ? "<i>Verse</i>" : i === 4 ? "<i>Chorus</i>" : ""}<button data-line="${i}" aria-label="Line ${i + 1}">${i + 1}</button>`).join("");
document.addEventListener("click", e => {
  const b = e.target.closest("[data-tab], [data-line], [data-level], [data-simple], [data-n]");
  if (!b) return;
  if (b.dataset.tab) { const on = playing; stop(); show(b.dataset.tab); if (on) play(); }
  else if (b.dataset.line) go(Number(b.dataset.line));
  else if (b.dataset.simple) { const on = playing; stop(); simple = Number(b.dataset.simple); localStorage.setItem("auld-level", simple); paint(); if (on) play(); }
  else if (b.dataset.level) { level = Number(b.dataset.level); paint(); }
  else if (!playing) {
    wake(); const n = Number(b.dataset.n); light(n, b.dataset.i); sound(TABS[tab].voice, NOTES[n].midi, ctx.currentTime + .01, .7);
    clearTimeout(light.off); light.off = setTimeout(() => !playing && light(null), 700);
  }
});
$("#go").onclick = () => playing ? stop() : play();
$("#speed").onclick = () => { speed = (speed + 1) % SPEEDS.length; paintControls(); again(); };
$("#loop").onclick = () => { whole = !whole; $("#loop").setAttribute("aria-pressed", String(!whole)); paintControls(); };
document.addEventListener("keydown", e => {
  if (e.metaKey || e.ctrlKey || e.altKey) return;
  const names = Object.keys(TABS), at = names.indexOf(tab);
  if (e.key === " ") { e.preventDefault(); if (!e.repeat) playing ? stop() : play(); }
  else if (e.key === "ArrowRight") go(line + 1);
  else if (e.key === "ArrowLeft") go(line - 1);
  else if (e.key === "ArrowDown" || e.key === "ArrowUp") { e.preventDefault(); $(`[data-tab=${names[(at + (e.key === "ArrowDown" ? 1 : names.length - 1)) % names.length]}]`).click(); }
});
document.addEventListener("keyup", e => { if (e.key === " ") e.preventDefault(); });
let wasSmall = small();
addEventListener("resize", () => { if (small() !== wasSmall) { wasSmall = small(); paint(); } });
addEventListener("hashchange", () => show(location.hash.slice(1)));
show(location.hash.slice(1));
