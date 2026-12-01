document.addEventListener("click", event => {
  if (event.target.id !== "apply-published") return;
  const cells = [...document.querySelectorAll("#published-editor tbody input")];
  for (const cell of cells) {
    if (!cell.reportValidity()) return;
  }
  Shiny.setInputValue("publishedValues", cells.map(cell => cell.valueAsNumber), {priority: "event"});
});
$(document).on("shiny:connected", () => {
  Shiny.addCustomMessageHandler("published-reset", message => {
    for (const cell of document.querySelectorAll("#published-editor tbody input")) {
      cell.value = cell.defaultValue;
    }
  });
});
