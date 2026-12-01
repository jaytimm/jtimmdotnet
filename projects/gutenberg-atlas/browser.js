"use strict";

const PAGE_SIZE = 30;
let authors = [];
let filtered = [];
let page = 1;

const el = (id) => document.getElementById(id);
const form = el("search-form");

function escapeHtml(value) {
  return String(value ?? "").replaceAll("&", "&amp;").replaceAll("<", "&lt;")
    .replaceAll(">", "&gt;").replaceAll('"', "&quot;").replaceAll("'", "&#039;");
}

function normal(value) { return String(value ?? "").toLocaleLowerCase(); }
function shown(value, fallback = "Not recorded") { return value === "" || value == null ? fallback : escapeHtml(value); }
function splitClaims(value) { return String(value || "").split(";").map((part) => part.trim()).filter(Boolean); }
function claimMatches(value, selected) { return selected === "all" || splitClaims(value).includes(selected); }

function countryMatches(author, selected) {
  if (selected === "all") return true;
  if (selected === "__unmapped__") return !author.citizenship_modern;
  return splitClaims(author.citizenship_modern).includes(selected);
}

function countryHtml(author) {
  const modern = author.citizenship_modern;
  const raw = author.country_of_citizenship;
  const primary = modern || "Unmapped / unknown";
  const marker = author.country_review ? '<sup class="mapping-mark" title="Interpretive successor-state mapping">*</sup>' : "";
  const rawLine = raw && raw !== modern ? `<span class="raw-claim">Wikidata: ${escapeHtml(raw)}</span>` : "";
  return `<span class="country-modern">${escapeHtml(primary)}${marker}</span>${rawLine}`;
}

function life(author) {
  const birth = author.wd_birth || author.birth;
  const death = author.wd_death || author.death;
  return birth || death ? `${birth || "?"}–${death || "?"}` : "Not recorded";
}

function authorAge(author, year) {
  const birth = author.wd_birth || author.birth;
  return birth && year ? year - birth : null;
}

function publicationHtml(author, publication) {
  const age = authorAge(author, publication.year);
  const ageText = age == null ? "age unknown" : `age ${age}`;
  const pgUrl = `https://www.gutenberg.org/ebooks/${encodeURIComponent(publication.pg_id)}`;
  const hathiUrl = `https://babel.hathitrust.org/cgi/pt?id=${encodeURIComponent(publication.htid)}`;
  const flags = publication.date_flag ? publication.date_flag.replaceAll(";", " ·") : "date unflagged";
  return `
    <li class="publication">
      <div class="publication-age">${escapeHtml(ageText)}</div>
      <div class="publication-year">${shown(publication.year)}</div>
      <div class="publication-work">
        <a class="publication-title" href="${pgUrl}" target="_blank" rel="noopener">${shown(publication.title)}</a>
        <span class="publication-meta">PG ${shown(publication.pg_id)} · <a href="${hathiUrl}" target="_blank" rel="noopener">HathiTrust</a> · tier ${shown(publication.tier)} · ${shown(publication.n_matches)} candidate${publication.n_matches === 1 ? "" : "s"}</span>
      </div>
      <div class="publication-flags ${publication.date_flag ? "flag" : "clear"}">${escapeHtml(flags)}</div>
    </li>`;
}

function authorHtml(author) {
  const wikidata = author.qid
    ? `<a class="qid" href="https://www.wikidata.org/wiki/${encodeURIComponent(author.qid)}" target="_blank" rel="noopener">${escapeHtml(author.qid)}</a>`
    : '<span class="missing">No QID</span>';
  const publications = [...author.publications].sort((a, b) => {
    const ageA = authorAge(author, a.year);
    const ageB = authorAge(author, b.year);
    if (ageA == null && ageB != null) return 1;
    if (ageA != null && ageB == null) return -1;
    return (ageA ?? 0) - (ageB ?? 0) || a.year - b.year || a.title.localeCompare(b.title);
  });
  const ages = publications.map((item) => authorAge(author, item.year)).filter((value) => value != null);
  const ageSpan = ages.length ? `ages ${Math.min(...ages)}–${Math.max(...ages)}` : "age unavailable";
  return `
    <details class="author">
      <summary class="author-row">
        <div class="author-name-cell"><span class="author-name">${shown(author.name)}</span>${wikidata}</div>
        <div class="author-field"><span class="mobile-label">Life</span>${life(author)}${author.lifespan_conflict ? '<span class="inline-flag">conflict</span>' : ""}</div>
        <div class="author-field"><span class="mobile-label">Gender</span>${shown(author.gender)}</div>
        <div class="author-field country-field"><span class="mobile-label">Modern country</span>${countryHtml(author)}</div>
        <div class="author-field"><span class="mobile-label">Languages</span>${shown(author.wd_languages)}</div>
        <div class="author-pubs"><strong>${author.publications.length}</strong><span>${author.year_min}–${author.year_max}</span></div>
      </summary>
      <div class="publication-panel">
        <div class="publication-heading">
          <span><strong>${author.publications.length} publication${author.publications.length === 1 ? "" : "s"}</strong> · ordered by author age · ${ageSpan}</span>
          <span>Year estimates and flags from Gutenberg Atlas</span>
        </div>
        <ol class="publication-list">${publications.map((publication) => publicationHtml(author, publication)).join("")}</ol>
      </div>
    </details>`;
}

function fillSelect(id, values) {
  const select = el(id);
  const options = [...values].filter(Boolean).sort((a, b) => a.localeCompare(b));
  select.insertAdjacentHTML("beforeend", options.map((value) => `<option value="${escapeHtml(value)}">${escapeHtml(value)}</option>`).join(""));
}

function updateSummary(meta) {
  el("corpus-count").textContent = `${meta.people_count.toLocaleString()} authors · v${meta.version}`;
  el("stat-people").textContent = meta.people_count.toLocaleString();
  el("stat-books").textContent = meta.record_count.toLocaleString();
  el("stat-years").textContent = `${meta.year_min}–${meta.year_max}`;
  el("stat-countries").textContent = meta.citizenship_count.toLocaleString();
}

function applyFilters(resetPage = true) {
  if (resetPage) page = 1;
  const query = normal(el("query").value.trim());
  const gender = el("gender").value;
  const citizenship = el("citizenship").value;
  const language = el("language").value;
  const birthMin = Number(el("birth-min").value) || -Infinity;
  const birthMax = Number(el("birth-max").value) || Infinity;
  const minimum = Math.max(1, Number(el("min-pubs").value) || 1);
  filtered = authors.filter((author) => {
    const birth = author.wd_birth || author.birth;
    if (query && ![author.name, author.pg_name, author.qid].some((value) => normal(value).includes(query))) return false;
    if (gender !== "all" && author.gender !== gender) return false;
    if (!countryMatches(author, citizenship)) return false;
    if (!claimMatches(author.wd_languages, language)) return false;
    if ((birth && birth < birthMin) || (birth && birth > birthMax)) return false;
    if (!birth && (birthMin !== -Infinity || birthMax !== Infinity)) return false;
    return author.publications.length >= minimum;
  });
  const sort = el("sort").value;
  filtered.sort((a, b) => {
    const birthA = a.wd_birth || a.birth || Infinity;
    const birthB = b.wd_birth || b.birth || Infinity;
    if (sort === "pubs-desc") return b.publications.length - a.publications.length || a.name.localeCompare(b.name);
    if (sort === "birth-asc") return birthA - birthB || a.name.localeCompare(b.name);
    if (sort === "birth-desc") return (birthB === Infinity ? -Infinity : birthB) - (birthA === Infinity ? -Infinity : birthA) || a.name.localeCompare(b.name);
    return a.name.localeCompare(b.name);
  });
  render();
}

function render() {
  const totalPages = Math.max(1, Math.ceil(filtered.length / PAGE_SIZE));
  page = Math.min(page, totalPages);
  const visible = filtered.slice((page - 1) * PAGE_SIZE, page * PAGE_SIZE);
  el("result-count").textContent = `${filtered.length.toLocaleString()} author${filtered.length === 1 ? "" : "s"}`;
  el("authors").innerHTML = visible.length ? visible.map(authorHtml).join("") : '<div class="empty">No authors match these filters.</div>';
  el("pager").hidden = filtered.length <= PAGE_SIZE;
  el("previous").disabled = page === 1;
  el("next").disabled = page === totalPages;
  el("page-status").textContent = `page ${page} of ${totalPages}`;
}

function resetFilters() {
  form.reset();
  el("birth-min").value = "";
  el("birth-max").value = "";
  el("min-pubs").value = 1;
  applyFilters();
}

async function init() {
  try {
    const response = await fetch("data/atlas.json");
    if (!response.ok) throw new Error(`HTTP ${response.status}`);
    const payload = await response.json();
    authors = payload.authors;
    updateSummary(payload.meta);
    fillSelect("gender", new Set(authors.map((author) => author.gender)));
    fillSelect("citizenship", new Set(authors.flatMap((author) => splitClaims(author.citizenship_modern))));
    fillSelect("language", new Set(authors.flatMap((author) => splitClaims(author.wd_languages))));
    applyFilters();
    form.addEventListener("submit", (event) => event.preventDefault());
    form.addEventListener("input", () => applyFilters());
    form.addEventListener("change", () => applyFilters());
    ["birth-min", "birth-max", "min-pubs"].forEach((id) => {
      el(id).addEventListener("input", () => applyFilters());
      el(id).addEventListener("change", () => applyFilters());
    });
    el("reset").addEventListener("click", resetFilters);
    el("previous").addEventListener("click", () => { page -= 1; render(); window.scrollTo({ top: el("records-title").offsetTop, behavior: "smooth" }); });
    el("next").addEventListener("click", () => { page += 1; render(); window.scrollTo({ top: el("records-title").offsetTop, behavior: "smooth" }); });
  } catch (error) {
    el("corpus-count").textContent = "Atlas unavailable";
    el("result-count").textContent = "Could not load authors";
    el("authors").innerHTML = `<div class="empty">The Atlas data could not be loaded (${escapeHtml(error.message)}).</div>`;
  }
}

init();
