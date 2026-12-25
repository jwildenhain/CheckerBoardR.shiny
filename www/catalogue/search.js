const fields = ["search", "study", "paper", "bliss"].map(id => document.getElementById(id));
const table = document.querySelector(".results");
const body = table.tBodies[0];
const buttons = [...table.querySelectorAll("thead button[data-sort]")];
const normalize = value => value.toLowerCase().normalize("NFKD").replace(/[^a-z0-9]+/g, "");
const entries = [...body.rows].map((row, index) => ({
  row, index, text: normalize(row.textContent),
  values: [...row.cells].map(cell => cell.dataset.value ?? cell.textContent.trim()),
}));
// Keep arbitrary searches local to this history entry. Only exact names from
// the public registry belong in shareable links. Read legacy ?search= links too.
const params = new URLSearchParams(location.search);
const publicNames = new Set(["chemgrid", ...entries.flatMap(({row}) => [
  row.dataset.studyId, ...row.cells[0].textContent.trim().toLowerCase().split(" × ")
])]);
const replaceCatalogueState = history.replaceState.bind(history);
const initialText = params.get("search") ?? params.get("term") ?? history.state?.catalogueText ?? "";
const collator = new Intl.Collator("en", { numeric: true, sensitivity: "base" });
let active;
let direction;

function saveState() {
  const query = new URLSearchParams();
  const text = fields[0].value;
  if (publicNames.has(text.toLowerCase())) query.set("term", text.toLowerCase());
  for (const control of fields.slice(1)) if (control.value) query.set(control.id, control.value);
  if (active) {
    query.set("sort", active.dataset.sort);
    query.set("dir", direction);
  }
  replaceCatalogueState({catalogueText: text}, "", location.pathname + (query.size ? "?" + query : "") + location.hash);
}

function filter() {
  const [query, study, paper, bliss] = fields.map(field => field.value);
  const terms = query.trim().split(/\s+/).map(normalize);
  let count = 0;
  for (const {row, text} of entries) {
    row.hidden = !terms.every(term => text.includes(term)) ||
      (study && row.dataset.study !== study) || (paper && row.dataset.paper !== paper) ||
      (bliss && row.dataset.bliss !== bliss);
    if (!row.hidden) count++;
  }
  table.parentElement.scrollTop = 0;
  document.getElementById("count").textContent = count ? count + (count === 1 ? " matrix" : " matrices") : "No matching matrices. Try another drug or clear a filter.";
}

function sortBy(button, dir) {
  active = button;
  direction = dir;
  const column = button.closest("th").cellIndex;
  const numeric = button.dataset.type === "number";
  const sign = dir === "asc" ? 1 : -1;
  entries.sort((a, b) => {
    const x = a.values[column], y = b.values[column];
    // Missing published calls stay last in both directions.
    if (!x || !y) return Number(!x) - Number(!y) || a.index - b.index;
    const comparison = numeric ? Number(x) - Number(y) : collator.compare(x, y);
    return sign * comparison || a.index - b.index;
  });
  body.replaceChildren(...entries.map(entry => entry.row));
  table.parentElement.scrollTop = 0;
  for (const item of buttons) {
    const header = item.closest("th");
    if (item === button) header.setAttribute("aria-sort", dir === "asc" ? "ascending" : "descending");
    else header.removeAttribute("aria-sort");
  }
}

for (const field of fields) {
  field.value = field.id === "search" ? initialText : params.get(field.id) || "";
  field.addEventListener("input", () => {
    filter();
    saveState();
  });
}
for (const button of buttons) {
  button.addEventListener("click", () => {
    const first = button.dataset.type === "number" ? "desc" : "asc";
    sortBy(button, active === button ? (direction === "asc" ? "desc" : "asc") : first);
    saveState();
  });
}
const initial = buttons.find(button => button.dataset.sort === params.get("sort"));
if (buttons.length) {
  const button = initial || buttons[0];
  const dir = params.get("dir");
  sortBy(button, initial && ["asc", "desc"].includes(dir) ? dir : button.dataset.type === "number" ? "desc" : "asc");
}
filter();

if (location.search) saveState();
