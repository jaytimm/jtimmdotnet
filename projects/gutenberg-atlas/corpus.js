"use strict";

// Search over tagged sentence strings. Each sentence line looks like
//   the/DET ~{old/ADJ house/NOUN} smelled/VERB
// where "~" = no space before, "{" / "}" = noun-phrase boundaries.
// A query is translated into one regular expression; the browser does the matching.

const DATA = "data/howells/";
const PAGE = 50;
const MAX_HITS = 50000;
const CONTEXT = 14;
const TAGS = new Set(["ADJ", "ADP", "ADV", "AUX", "CCONJ", "DET", "INTJ", "NOUN", "NUM", "PART", "PRON", "PROPN", "PUNCT", "SCONJ", "SYM", "VERB", "X"]);
const WORDCHAR = "[^ \\n/{}~]";

// Named word lists, used as @NAME anywhere a word can go (including NP:@NAME).
const LISTS = {
  SMELL: "smell|smells|odor|odors|odour|odours|scent|scents|perfume|perfumes|fragrance|fragrances|stench|stenches|reek|whiff|whiffs|aroma|aromas|savor|savour|fumes|stink|effluvium|effluvia",
  EMIT: "exhal*|diffus*|emit*|gave|give|gives|giving|sent|send|sends|sending|breath*|waft*|shed|sheds|threw|throw*|cast|casts|issu*|stole|steal*|pour*|spread*|yield*",
  FILL: "fill*|pervad*|hung|hang*|linger*|cling*|clung|haunt*|mingl*|mix*|permeat*|saturat*|steep*",
  SOUND: "sound|sounds|noise|noises|voice|voices|cry|cries|murmur*|whisper*|roar*|clatter*|rustl*|hum|humming|ring|ringing|clang*|crash*|din|echo*|tone|tones|music|song|songs",
  HEAR: "hear|hears|heard|hearing|listen*",
  LIGHT: "light|lights|glow*|gleam*|glitter*|shine|shining|sparkl*|shadow|shadows|color|colors|colour|colours|hue|hues|tint|tints|radiance|lustre|luster",
  SEE: "see|sees|saw|seen|seeing|look|looks|looked|looking|gaz*|glanc*|watch*|behold|beheld",
  TASTE: "taste|tastes|tasted|flavor|flavors|flavour|flavours|savor|savour|relish",
  TOUCH: "touch|touches|touched|feel|feels|felt|feeling|warmth|chill|softness|roughness|smoothness|texture",
};

const EXAMPLES = [
  ["Smell, broad", [
    ["NP:@SMELL", "any noun phrase ending in a smell word"],
    ["NP:@SMELL of NP", "a faint, fresh smell of mortar"],
    ["@EMIT *? NP:@SMELL", "exhaled a faint fragrance, sent up a pleasant smell"],
    ["@FILL NP with NP:@SMELL", "filled the kitchen with the fragrant smell"],
    ["NP:@SMELL *{0,4} in the air", "a savory smell of cooking was in the air"],
    ["NP smel* ADV? ADJ", "the place smelt musty"],
    ["smel* *? of|like NP", "smelt strongly of …"],
  ]],
  ["Smell, simple", [
    ["smell of NP", "the smell of …"],
    ["ADJ @SMELL", "adjective + smell word"],
    ["whiff|breath|waft of NP", "a whiff of …"],
    ["PRON could smell NP", "she could smell …"],
  ]],
  ["Sound", [
    ["NP:@SOUND of NP", "the dull roar of the street"],
    ["@HEAR NP:@SOUND", "heard a low murmur"],
    ["sound* ADV? ADJ", "sounded strange"],
  ]],
  ["Sight", [
    ["look* ADV? ADJ", "looked pale"],
    ["NP:@LIGHT of NP", "the soft light of the lamps"],
    ["ADJ ADJ? @LIGHT", "soft, warm light; dull red glow"],
  ]],
  ["Taste and touch", [
    ["NP:@TASTE of NP", "the bitter taste of …"],
    ["tast* *? of NP", "tasted faintly of …"],
    ["felt ADV? ADJ", "felt cold"],
    ["ADJ to the touch", "… to the touch"],
  ]],
  ["Grammar", [
    ["ADJ+ NOUN", "one or more adjectives + noun"],
    ["NP of NP", "noun phrase of noun phrase"],
    ["as ADJ as NP", "as pale as death"],
    ["very ADJ", "very + adjective"],
  ]],
];

const el = (id) => document.getElementById(id);
let meta = null;
let books = [];            // manifest entries, each gets .text, .lineStarts, .paraStarts once loaded
let loaded = null;         // promise for all shards
let hits = [];             // [bookIndex, line, tokenStart, tokenCount]
let shown = 0;
let lastQuery = "";
let perBook = [];
let truncated = false;

function escapeHtml(value) {
  return String(value ?? "").replaceAll("&", "&amp;").replaceAll("<", "&lt;")
    .replaceAll(">", "&gt;").replaceAll('"', "&quot;").replaceAll("'", "&#039;");
}
const fmt = (n) => n.toLocaleString("en-US");

/* ---------- loading ---------- */

async function readJson(url) {
  const response = await fetch(url);
  if (!response.ok) throw new Error(`${url}: ${response.status}`);
  const bytes = new Uint8Array(await response.arrayBuffer());
  let text;
  if (bytes[0] === 0x1f && bytes[1] === 0x8b) {
    const stream = new Blob([bytes]).stream().pipeThrough(new DecompressionStream("gzip"));
    text = await new Response(stream).text();
  } else {
    text = new TextDecoder().decode(bytes);   // server already removed the gzip layer
  }
  return JSON.parse(text);
}

function indexBook(book, shard) {
  book.text = shard.text;
  const starts = [0];
  for (let i = shard.text.indexOf("\n"); i !== -1; i = shard.text.indexOf("\n", i + 1)) starts.push(i + 1);
  book.lineStarts = Int32Array.from(starts);
  const paraStarts = [];
  let line = 0;
  for (const count of shard.paras) { paraStarts.push(line); line += count; }
  book.paraStarts = Int32Array.from(paraStarts);
}

async function loadAll() {
  let done = 0;
  const queue = books.map((book, i) => i);
  const worker = async () => {
    while (queue.length) {
      const i = queue.shift();
      indexBook(books[i], await readJson(DATA + books[i].file));
      done += 1;
      el("corpus-status").textContent = `Loading books ${done}/${books.length}…`;
    }
  };
  await Promise.all(Array.from({ length: 6 }, worker));
  el("corpus-status").textContent = `${books.length} books · ${fmt(meta.token_count)} words`;
}

/* ---------- query → regular expression ---------- */

function wordPattern(word) {
  return word.split("|").filter(Boolean).map((alt) => {
    if (alt.startsWith("@")) {
      const list = LISTS[alt.slice(1).toUpperCase()];
      if (!list) throw new Error(`Unknown word list “${alt}”. Try ${Object.keys(LISTS).map((k) => "@" + k).join(", ")}.`);
      return wordPattern(list);
    }
    return alt.replace(/[.+?^${}()[\]\\]/g, "\\$&").replaceAll("*", `${WORDCHAR}*`);
  }).join("|");
}

function termPattern(term) {
  if (term === "NP") return "~?\\{[^{}\\n]*\\}";
  if (term.startsWith("NP:")) {
    // A noun phrase whose last word matches: {… … word/TAG}
    const words = wordPattern(term.slice(3));
    if (!words) throw new Error(`Add a word after “NP:”.`);
    return `~?\\{(?:[^ \\n{}]+ )*~?(?:${words})/[A-Z]+\\}`;
  }
  if (term === "*") return "[^ \\n]+";
  if (TAGS.has(term)) return `~?\\{?${WORDCHAR}+/${term}\\}?`;
  let word = term;
  let tag = "[A-Z]+";
  const slash = term.lastIndexOf("/");
  if (slash > 0 && TAGS.has(term.slice(slash + 1).toUpperCase())) {
    word = term.slice(0, slash);
    tag = term.slice(slash + 1).toUpperCase();
  }
  const words = wordPattern(word);
  if (!words) throw new Error(`Can't read “${term}”.`);
  return `~?\\{?(?:${words})/${tag}\\}?`;
}

const PUNCT = /([,.;:!"“”‘()]|—|--)/g;
const REPEAT = /^(.+?)(\?|\+|\{(\d+),(\d+)\})$/;

function splitTerms(query) {
  // Punctuation becomes its own term (as the tagger does), except inside {a,b}.
  return query.trim().split(/\s+/).filter(Boolean).flatMap((raw) => {
    const rep = raw.match(/\{\d+,\d+\}$/);
    const head = rep ? raw.slice(0, -rep[0].length) : raw;
    const parts = /^NP:/.test(head) ? [head] : head.replace(PUNCT, " $1 ").trim().split(/\s+/).filter(Boolean);
    if (rep) parts[parts.length - 1] += rep[0];
    return parts;
  });
}

function compile(query) {
  const terms = splitTerms(query);
  if (!terms.length) return null;
  let required = 0;
  const body = terms.map((term) => {
    const rep = term.length > 1 ? term.match(REPEAT) : null;
    const base = rep ? rep[1] : term;
    let min = 1, max = 1;
    if (rep) {
      if (rep[2] === "?") { min = 0; }
      else if (rep[2] === "+") { max = Infinity; }
      else { min = Number(rep[3]); max = Number(rep[4]); }
      if (min > max || (max !== Infinity && max > 20)) throw new Error(`Bad repeat in “${term}” (use up to {0,20}).`);
    }
    if (min > 0 && base !== "*") required += 1;
    const unit = `(?:${termPattern(base)}(?: |$))`;
    if (min === 1 && max === 1) return unit;
    return `${unit}{${min},${max === Infinity ? "" : max}}`;
  }).join("");
  if (!required) throw new Error("Add at least one required word, tag or NP.");
  return new RegExp(`(?<=^| )${body}`, "gmi");
}

/* ---------- search ---------- */

function countSpaces(text, from, to) {
  let n = 0;
  for (let i = from; i < to; i++) if (text.charCodeAt(i) === 32) n++;
  return n;
}

function lineOf(starts, offset) {
  let lo = 0, hi = starts.length - 1;
  while (lo < hi) {
    const mid = (lo + hi + 1) >> 1;
    if (starts[mid] <= offset) lo = mid; else hi = mid - 1;
  }
  return lo;
}

function runSearch(regex) {
  hits = [];
  truncated = false;
  perBook = books.map(() => 0);
  books.forEach((book, b) => {
    regex.lastIndex = 0;
    let m;
    while ((m = regex.exec(book.text))) {
      const matched = m[0].trimEnd();
      if (!matched) { regex.lastIndex += 1; continue; }
      perBook[b] += 1;
      if (hits.length < MAX_HITS) {
        const line = lineOf(book.lineStarts, m.index);
        const start = countSpaces(book.text, book.lineStarts[line], m.index);
        hits.push([b, line, start, countSpaces(matched, 0, matched.length) + 1]);
      } else truncated = true;
    }
  });
}

/* ---------- rendering ---------- */

function lineText(book, line) {
  const end = line + 1 < book.lineStarts.length ? book.lineStarts[line + 1] - 1 : book.text.length;
  return book.text.slice(book.lineStarts[line], end);
}

function decode(token) {
  const glue = token.startsWith("~");
  const bare = token.replace(/^~?\{?/, "").replace(/\}$/, "");
  const slash = bare.lastIndexOf("/");
  return { glue, word: bare.slice(0, slash), tag: bare.slice(slash + 1) };
}

function tokensHtml(tokens, from, to, markFrom = -1, markTo = -1) {
  let out = "";
  for (let i = from; i < to; i++) {
    const t = decode(tokens[i]);
    if (i > from && !t.glue) out += " ";
    const word = `<span title="${t.tag}">${escapeHtml(t.word)}</span>`;
    if (i === markFrom) out += "<mark>";
    out += word;
    if (i === markTo - 1) out += "</mark>";
  }
  return out;
}

function hitHtml(hit, index) {
  const [b, line, start, count] = hit;
  const book = books[b];
  const tokens = lineText(book, line).split(" ");
  const end = start + count;
  const left = tokensHtml(tokens, Math.max(0, start - CONTEXT), start);
  const kwic = tokensHtml(tokens, start, end);
  const right = tokensHtml(tokens, end, Math.min(tokens.length, end + CONTEXT));
  return `
    <details class="hit" data-hit="${index}">
      <summary>
        <span class="hit-age">age ${book.age}</span>
        <span class="hit-left"><span class="ltr">${start > CONTEXT ? "… " : ""}${left}</span></span>
        <span class="hit-kwic">${kwic}</span>
        <span class="hit-right${end < tokens.length && tokens[end].startsWith("~") ? " glued" : ""}">${right}${end + CONTEXT < tokens.length ? " …" : ""}</span>
        <span class="hit-book">${escapeHtml(book.title)} · ${book.year}</span>
      </summary>
      <div class="hit-context"></div>
    </details>`;
}

function contextHtml(hit) {
  const [b, line, start, count] = hit;
  const book = books[b];
  const p = lineOf(book.paraStarts, line);
  const first = book.paraStarts[p];
  const last = p + 1 < book.paraStarts.length ? book.paraStarts[p + 1] : book.lineStarts.length;
  const parts = [];
  for (let l = first; l < last; l++) {
    const tokens = lineText(book, l).split(" ");
    parts.push(l === line ? tokensHtml(tokens, 0, tokens.length, start, start + count) : tokensHtml(tokens, 0, tokens.length));
  }
  const pg = `https://www.gutenberg.org/ebooks/${book.pg_id}`;
  return `<p>${parts.join(" ")}</p>
    <div class="hit-source"><a href="${pg}" target="_blank" rel="noopener">${escapeHtml(book.title)}</a> · ${book.year} · Howells aged ${book.age} · PG ${book.pg_id}${book.date_flag ? ` · <span class="flag">date flag: ${escapeHtml(book.date_flag)}</span>` : ""}</div>`;
}

function filters() {
  const min = Number(el("age-min").value) || 0;
  const max = Number(el("age-max").value) || 200;
  const book = el("book-filter").value;
  return (b) => books[b].age >= min && books[b].age <= max && (book === "all" || String(books[b].pg_id) === book);
}

function visibleHits() {
  const keep = filters();
  return hits.filter((hit) => keep(hit[0]));
}

function renderHits(reset = true) {
  const list = visibleHits();
  const container = el("hits");
  if (reset) { container.innerHTML = ""; shown = 0; }
  const next = list.slice(shown, shown + PAGE);
  container.insertAdjacentHTML("beforeend", next.map((hit, i) => hitHtml(hit, shown + i)).join(""));
  container._list = list;
  shown += next.length;
  el("more-hits").hidden = shown >= list.length;

  const keep = filters();
  const total = perBook.reduce((sum, n, b) => sum + (keep(b) ? n : 0), 0);
  const nBooks = perBook.filter((n, b) => n && keep(b)).length;
  el("corpus-count").textContent = `${fmt(total)} hit${total === 1 ? "" : "s"} in ${nBooks} book${nBooks === 1 ? "" : "s"}`;
  el("corpus-note").textContent = truncated ? `showing the first ${fmt(MAX_HITS)} hits` : "ordered by Howells’s age";
  if (!list.length) container.innerHTML = `<div class="empty">No matches${total ? " with these filters" : ""}.</div>`;
}

/* ---------- chart: hits per 100k words by age ---------- */

function renderChart() {
  const byAge = new Map();
  books.forEach((book, b) => {
    const row = byAge.get(book.age) || { age: book.age, hits: 0, tokens: 0, books: [] };
    row.hits += perBook[b];
    row.tokens += book.tokens;
    row.books.push(book);
    byAge.set(book.age, row);
  });
  const rows = [...byAge.values()].sort((a, b) => a.age - b.age);
  rows.forEach((r) => { r.rate = r.hits / r.tokens * 1e5; });
  const rawMax = Math.max(...rows.map((r) => r.rate)) || 1;
  const unit = 10 ** Math.floor(Math.log10(rawMax));
  const maxRate = [1, 2, 2.5, 4, 5, 10].map((f) => f * unit).find((v) => v >= rawMax);
  const minAge = 29, maxAge = 79;
  const W = 900, H = 170, padL = 34, padR = 8, padT = 10, padB = 26;
  const step = (W - padL - padR) / (maxAge - minAge + 1);
  const barW = Math.max(3, step - 2);
  const y = (v) => padT + (H - padT - padB) * (1 - v / maxRate);
  const keep = filters();
  const niceTop = maxRate;
  let svg = `<svg viewBox="0 0 ${W} ${H}" role="img" aria-label="Hits per 100,000 words by Howells's age">`;
  [0, 0.5, 1].forEach((f) => {
    const v = niceTop * f;
    svg += `<line class="grid" x1="${padL}" x2="${W - padR}" y1="${y(v)}" y2="${y(v)}"/>`;
    svg += `<text class="axis" x="${padL - 6}" y="${y(v) + 3}" text-anchor="end">${+v.toFixed(2)}</text>`;
  });
  for (let age = 30; age <= maxAge; age += 10) {
    const x = padL + (age - minAge) * step + step / 2;
    svg += `<text class="axis" x="${x}" y="${H - 8}" text-anchor="middle">${age}</text>`;
  }
  rows.forEach((r) => {
    const x = padL + (r.age - minAge) * step + (step - barW) / 2;
    const top = y(r.rate);
    const h = Math.max(0, H - padB - top);
    const dim = r.books.some((book) => keep(books.indexOf(book))) ? "" : " dim";
    const radius = Math.min(4, barW / 2, h);
    const path = h > 0
      ? `M${x},${H - padB} V${top + radius} Q${x},${top} ${x + radius},${top} H${x + barW - radius} Q${x + barW},${top} ${x + barW},${top + radius} V${H - padB} Z`
      : "";
    svg += `<g class="bar-group${dim}" data-age="${r.age}">`;
    svg += `<rect class="hit-area" x="${padL + (r.age - minAge) * step}" y="${padT}" width="${step}" height="${H - padT - padB}"/>`;
    if (path) svg += `<path class="bar" d="${path}"/>`;
    else svg += `<line class="zero" x1="${x}" x2="${x + barW}" y1="${H - padB}" y2="${H - padB}"/>`;
    svg += `</g>`;
  });
  svg += `<line class="baseline" x1="${padL}" x2="${W - padR}" y1="${H - padB}" y2="${H - padB}"/></svg>`;
  const wrap = el("age-chart");
  wrap.innerHTML = svg;
  wrap._rows = new Map(rows.map((r) => [String(r.age), r]));
  el("age-chart-section").hidden = false;
}

function showTip(event) {
  const group = event.target.closest(".bar-group");
  const tip = el("chart-tip");
  if (!group) { tip.hidden = true; return; }
  const r = el("age-chart")._rows.get(group.dataset.age);
  const years = [...new Set(r.books.map((b) => b.year))].join(", ");
  tip.innerHTML = `<strong>Age ${r.age}</strong> · ${years}<br>${fmt(r.hits)} hits in ${fmt(r.tokens)} words<br><b>${r.rate.toFixed(1)}</b> per 100,000 words<br><span>${r.books.map((b) => escapeHtml(b.title)).join("<br>")}</span>`;
  const box = el("age-chart").getBoundingClientRect();
  const bar = group.getBoundingClientRect();
  tip.hidden = false;
  const left = Math.min(bar.left - box.left + bar.width / 2 + 10, box.width - tip.offsetWidth);
  tip.style.left = `${Math.max(0, left)}px`;
}

/* ---------- wiring ---------- */

async function search(query) {
  query = query.trim();
  if (!query) return;
  let regex;
  try {
    regex = compile(query);
  } catch (error) {
    el("corpus-count").textContent = error.message;
    return;
  }
  lastQuery = query;
  history.replaceState(null, "", `#q=${encodeURIComponent(query)}`);
  el("corpus-count").textContent = "Searching…";
  await loaded;
  const t0 = performance.now();
  runSearch(regex);
  renderChart();
  renderHits();
  el("corpus-note").textContent += ` · ${Math.round(performance.now() - t0)} ms`;
}

function refilter() {
  if (!lastQuery) return;
  renderChart();
  renderHits();
}

async function init() {
  const examples = el("corpus-examples");
  for (const [group, items] of EXAMPLES) {
    const og = document.createElement("optgroup");
    og.label = group;
    for (const [query, label] of items) {
      const option = document.createElement("option");
      option.value = query;
      option.textContent = `${query}   (${label})`;
      og.append(option);
    }
    examples.append(og);
  }
  examples.addEventListener("change", () => {
    if (!examples.value) return;
    el("corpus-query").value = examples.value;
    search(examples.value);
  });
  el("corpus-form").addEventListener("submit", (event) => {
    event.preventDefault();
    examples.value = "";
    search(el("corpus-query").value);
  });
  el("more-hits").addEventListener("click", () => renderHits(false));
  el("hits").addEventListener("toggle", (event) => {
    const details = event.target;
    if (!details.open) return;
    const box = details.querySelector(".hit-context");
    if (!box.innerHTML) box.innerHTML = contextHtml(el("hits")._list[Number(details.dataset.hit)]);
  }, true);
  ["age-min", "age-max", "book-filter"].forEach((id) => el(id).addEventListener("change", refilter));
  el("filter-reset").addEventListener("click", () => {
    el("age-min").value = ""; el("age-max").value = ""; el("book-filter").value = "all";
    refilter();
  });
  const chart = el("age-chart");
  chart.addEventListener("mousemove", showTip);
  chart.addEventListener("mouseleave", () => { el("chart-tip").hidden = true; });
  chart.addEventListener("click", (event) => {
    const group = event.target.closest(".bar-group");
    if (!group) return;
    el("age-min").value = group.dataset.age;
    el("age-max").value = group.dataset.age;
    el("book-filter").value = "all";
    refilter();
  });

  meta = await readJson(DATA + "manifest.json");
  books = meta.books;
  const bookFilter = el("book-filter");
  for (const book of books) {
    const option = document.createElement("option");
    option.value = book.pg_id;
    option.textContent = `${book.age} · ${book.year} · ${book.title}`;
    bookFilter.append(option);
  }
  loaded = loadAll();

  const fromHash = new URLSearchParams(location.hash.slice(1)).get("q");
  const initial = fromHash || EXAMPLES[0][1][0][0];
  el("corpus-query").value = initial;
  search(initial);
}

init().catch((error) => {
  el("corpus-status").textContent = "Corpus failed to load";
  el("corpus-count").textContent = String(error.message || error);
});
