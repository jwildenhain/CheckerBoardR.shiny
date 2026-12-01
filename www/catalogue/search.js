const fields = ["search", "study", "paper", "bliss"].map(id => document.getElementById(id));
const rows = [...document.querySelectorAll(".results tbody tr")];
const normalize = value => value.toLowerCase().normalize("NFKD").replace(/[^a-z0-9]+/g, "");
const entries = rows.map(row => [row, normalize(row.textContent)]);
const params = new URLSearchParams(location.search);
function filter() {
  const [query, study, paper, bliss] = fields.map(field => field.value);
  const terms = query.trim().split(/\s+/).map(normalize);
  let count = 0;
  for (const [row, text] of entries) {
    row.hidden = !terms.every(term => text.includes(term)) ||
      (study && row.dataset.study !== study) || (paper && row.dataset.paper !== paper) ||
      (bliss && row.dataset.bliss !== bliss);
    if (!row.hidden) count++;
  }
  document.getElementById("count").textContent = count ? count + (count === 1 ? " matrix" : " matrices") : "No matching matrices. Try another drug or clear a filter.";
}
for (const field of fields) {
  field.value = params.get(field.id) || "";
  field.addEventListener("input", () => {
    const query = new URLSearchParams();
    for (const control of fields) if (control.value) query.set(control.id, control.value);
    history.replaceState(null, "", location.pathname + (query.size ? "?" + query : ""));
    filter();
  });
}
filter();
