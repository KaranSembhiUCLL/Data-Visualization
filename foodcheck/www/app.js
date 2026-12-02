// ---------------------------------------------------------------------------
// app.js - clicks on the dashboard
//   .fc-row         : a food in the list   -> input$pick
//   [data-input]    : any button with data-input / data-value -> input$<name>
// The selected row is highlighted here, so the list keeps its scroll position.
// ---------------------------------------------------------------------------
(function () {
  window.fcSel = null;

  function mark() {
    document.querySelectorAll(".fc-row").forEach(r => r.classList.toggle("on", r.dataset.id === window.fcSel));
  }
  function scrollToSel() {
    const box = document.getElementById("food_box");
    const row = box && box.querySelector(".fc-row.on");
    if (!row) return;
    const rb = row.getBoundingClientRect(), bb = box.getBoundingClientRect();
    if (rb.top < bb.top) box.scrollTop += rb.top - bb.top - 8;
    else if (rb.bottom > bb.bottom) box.scrollTop += rb.bottom - bb.bottom + 8;
  }
  const send = (name, value) => window.Shiny && Shiny.setInputValue(name, value, { priority: "event" });

  $(document).on("click", ".fc-row", function () {
    window.fcSel = this.dataset.id; mark(); send("pick", this.dataset.id);
  });
  $(document).on("keydown", ".fc-row", function (e) {
    if (e.key === "Enter" || e.key === " ") { e.preventDefault(); $(this).trigger("click"); }
  });
  // tapping a shelf: jump up to the list so you see what changed
  $(document).on("click", ".shelf, .noshelf a", function () {
    if (this.classList.contains("on")) return;
    const list = document.querySelector(".list-panel");
    if (list) list.scrollIntoView({ behavior: "smooth", block: "start" });
  });
  $(document).on("click", "[data-input]", function (e) {
    e.preventDefault();
    if (this.disabled) return;
    send(this.dataset.input, this.dataset.value);
  });

  $(function () {
    Shiny.addCustomMessageHandler("fc-select", id => { window.fcSel = id; mark(); scrollToSel(); });
  });
  $(document).on("shiny:value", e => {
    if (e.name === "food_list") setTimeout(() => { mark(); scrollToSel(); }, 0);
    if (e.name === "detail") setTimeout(() => { const p = document.querySelector(".detail-panel"); if (p) p.scrollTop = 0; }, 0);
  });
})();
