// ---------------------------------------------------------------------------
// charts.js - two D3 charts registered as Shiny output bindings
//   .d3-hist : Q6 histogram of best-match scores, threshold drag and bin drill-down
//   .d3-bar  : Q4 backlog per category, click a bar to filter Q1
// ---------------------------------------------------------------------------
(function () {
  const arr = x => Array.isArray(x) ? x : (x == null ? [] : [x]);

  // one shared tooltip
  let tip = null;
  function tooltip() {
    if (!tip) tip = d3.select("body").append("div").attr("class", "viz-tip").style("display", "none");
    return tip;
  }
  function showTip(event, text) {
    tooltip().text(text).style("display", "block")
      .style("left", Math.min(event.pageX + 12, window.scrollX + window.innerWidth - 250) + "px")
      .style("top", (event.pageY + 10) + "px");
  }
  function hideTip() { if (tip) tip.style("display", "none"); }
  window.addEventListener("resize", hideTip);

  // ------------------------------------------------------------------ Q6
  function drawHist(el, data) {
    const focusedBin = el.contains(document.activeElement) ? document.activeElement.dataset.scoreBin : null;
    el.innerHTML = "";
    if (!data) return;
    const scores = arr(data.scores), known = arr(data.known);
    const W = el.clientWidth || 600, H = el.clientHeight || 320;
    const m = { t: 42, r: 18, b: known.length ? 74 : 42, l: 42 };
    const breaks = arr(data.breaks);
    const lo = data.minimum ?? breaks[0];
    const x = d3.scaleLinear().domain([lo, 1]).range([m.l, W - m.r]);
    const bins = d3.bin().domain([lo, 1]).thresholds(breaks.filter(value => value > lo && value < 1))(scores);
    bins.forEach(bin => { bin.index = breaks.indexOf(bin.x0) + 1; });
    const y = d3.scaleLinear().domain([0, d3.max(bins, b => b.length) || 1]).nice().range([H - m.b, m.t]);
    let thr = +data.threshold;

    const svg = d3.select(el).append("svg").attr("width", W).attr("height", H)
      .attr("role", "group").attr("aria-label", "Best-match similarity scores. Select a bar to inspect its submissions.");
    const patternId = el.id + "-flagged";
    const pattern = svg.append("defs").append("pattern").attr("id", patternId)
      .attr("patternUnits", "userSpaceOnUse").attr("width", 6).attr("height", 6)
      .attr("patternTransform", "rotate(45)");
    pattern.append("rect").attr("class", "flagged-fill").attr("width", 6).attr("height", 6);
    pattern.append("path").attr("class", "flagged-stripe").attr("d", "M0 0 V6");

    svg.append("g").attr("class", "grid").attr("transform", `translate(${m.l},0)`)
      .call(d3.axisLeft(y).ticks(4).tickSize(-(W - m.l - m.r)).tickFormat(d3.format("d")))
      .call(g => g.select(".domain").remove());
    const scoreAxis = d3.axisBottom(x).ticks(Math.min(8, Math.floor(W / 60)))
      .tickFormat(d3.format(lo > 0 ? ".2f" : ".1f"));
    if (lo > 0) scoreAxis.tickValues(breaks.filter(value => value >= lo));
    svg.append("g").attr("class", "axis").attr("transform", `translate(0,${H - m.b})`).call(scoreAxis);
    svg.append("text").attr("class", "axis-title").attr("x", m.l).attr("y", 13)
      .text("Pending products per score bin");
    svg.append("text").attr("class", "axis-title").attr("text-anchor", "end")
      .attr("x", W - m.r).attr("y", H - m.b + 32).text("Best-match similarity");

    const groups = svg.append("g").selectAll("g").data(bins).join("g")
      .attr("class", "hist-bin")
      .attr("transform", b => `translate(${x(b.x0) + 1},0)`);
    const barWidth = b => Math.max(0, x(b.x1) - x(b.x0) - 2);
    groups.append("rect")
      .attr("class", "unflagged").attr("width", barWidth)
      .attr("y", b => y(b.length)).attr("height", b => y(0) - y(b.length))
      .attr("rx", 2);
    const flagged = groups.append("rect")
      .attr("class", "flagged").attr("fill", `url(#${patternId})`).attr("width", barWidth).attr("y", b => y(b.length));
    const flaggedCount = bin => bin.filter(score => score >= thr).length;
    const rangeLabel = b => `${b.x0.toFixed(2)} to ${b.x1 === 1 ? "" : "<"}${b.x1.toFixed(2)}`;
    const activate = b => {
      hideTip();
      Shiny.setInputValue(el.id + "_bin", {bin: b.index, dataset: data.dataset, learned: data.learned}, {priority: "event"});
    };
    const selectable = groups.filter(b => b.length > 0)
      .attr("role", "button").attr("tabindex", 0).attr("data-score-bin", b => b.index)
      .attr("aria-controls", "queue")
      .attr("aria-pressed", b => b.index === data.selected)
      .attr("aria-label", b => `Scores ${rangeLabel(b)}, ${b.length} pending ${b.length === 1 ? "submission" : "submissions"}`)
      .on("click", (e, b) => activate(b))
      .on("keydown", (e, b) => {
        if (e.key !== "Enter" && e.key !== " ") return;
        e.preventDefault();
        activate(b);
      })
      .on("mousemove", (e, b) => showTip(e,
        `${rangeLabel(b)}\n${b.length} pending · ${flaggedCount(b)} meet the threshold`))
      .on("mouseleave", hideTip);
    selectable.append("rect").attr("class", "hist-bin-outline").attr("width", barWidth)
      .attr("y", b => y(b.length)).attr("height", b => y(0) - y(b.length)).attr("rx", 2);
    const paint = () => flagged.attr("height", b => y(b.length - flaggedCount(b)) - y(b.length));
    paint();

    // known duplicates (same barcode among active products) as a rug
    if (known.length) {
      const ry = H - m.b + 42;
      svg.append("g").selectAll("line").data(known).join("line").attr("class", "rug")
        .attr("x1", d => x(Math.max(lo, d))).attr("x2", d => x(Math.max(lo, d)))
        .attr("y1", ry - 7).attr("y2", ry + 7);
      svg.append("text").attr("class", "axis-title").attr("x", m.l).attr("y", ry + 24)
        .text(`Ticks · ${known.length} known barcode pairs`);
    }

    // The preview marker does not change the live threshold.
    if (Number.isFinite(data.preview) && data.preview !== thr) {
      svg.append("line").attr("class", "preview-marker")
        .attr("x1", x(data.preview)).attr("x2", x(data.preview))
        .attr("y1", m.t).attr("y2", H - m.b)
        .append("title").text(`Preview threshold ${data.preview.toFixed(2)}`);
    }

    // draggable threshold line
    const g = svg.append("g").attr("class", "thr").style("cursor", "ew-resize");
    const line = g.append("line").attr("y1", m.t - 6).attr("y2", H - m.b);
    const hit = g.append("rect").attr("y", m.t - 30).attr("height", 28).attr("width", 116).attr("fill", "transparent");
    const lab = g.append("text").attr("y", m.t - 12);
    const place = () => {
      const px = x(thr);
      const rightEdge = px > W - 150;
      line.attr("x1", px).attr("x2", px);
      hit.attr("x", rightEdge ? px - 108 : px - 8);
      lab.attr("x", px).attr("text-anchor", rightEdge ? "end" : "start").attr("dx", rightEdge ? -6 : 6)
        .text(`Threshold ${thr.toFixed(2)}`);
    };
    place();
    g.call(d3.drag().subject(() => ({x: x(thr), y: m.t}))
      .on("drag", e => { thr = Math.round(Math.min(1, Math.max(lo, x.invert(e.x))) * 100) / 100; place(); paint(); })
      .on("end", () => { if (window.Shiny) Shiny.setInputValue(el.id + "_threshold", thr, { priority: "event" }); }));
    if (focusedBin) selectable.filter(b => b.index === Number(focusedBin)).node()?.focus({preventScroll: true});
  }

  // ------------------------------------------------------------------ Q4
  function drawBar(el, data) {
    el.innerHTML = "";
    if (!data) return;
    const cats = arr(data.cat), pend = arr(data.pending), act = arr(data.active), prop = arr(data.prop);
    const missing = arr(data.missing);
    const rows = cats.map((c, i) => ({ cat: c, pending: +pend[i], active: +act[i], prop: +prop[i], missing: missing[i] }));
    if (!rows.length) {
      el.style.height = "auto";
      d3.select(el).append("p").attr("class", "hint").text("No named category has pending products.");
      return;
    }
    const W = el.clientWidth || 400;
    const rowH = missing.length ? 52 : 38;
    const share = data.sort_by === "proportion";
    const value = d => share ? d.prop : d.pending;
    const axisHeight = 30;
    const H = rows.length * rowH + axisHeight + 4;
    el.style.height = H + "px";
    const barX = Math.floor(W * .52);
    const x = d3.scaleLinear().domain([0, d3.max(rows, value)]).nice(3).range([0, Math.max(40, W - barX - 56)]);
    const percent = d3.format(".2%");
    const fmt = share ? percent : d3.format("d");
    const sel = data.selected || null;

    const svg = d3.select(el).append("svg").attr("width", W).attr("height", H)
      .attr("role", "group").attr("aria-label", "Pending and active shares by category. Select a row to filter the review queue.");
    const activate = d => {
      hideTip();
      Shiny.setInputValue(el.id + "_click", d.cat, { priority: "event" });
    };
    const missingLabel = d => `${d.missing} pending with missing required nutrients`;
    const row = svg.selectAll("g.catrow").data(rows).join("g")
      .attr("class", d => "catrow" + (sel && d.cat !== sel ? " faded" : "") + (d.cat === sel ? " on" : ""))
      .attr("transform", (d, i) => `translate(7,${i * rowH})`)
      .attr("role", "button").attr("tabindex", 0).attr("aria-pressed", d => d.cat === sel)
      .attr("aria-label", d => `${d.cat}, ${d.pending} pending, ${d.active} active${missing.length ? ", " + missingLabel(d) : ""}`)
      .style("cursor", "pointer")
      .on("click", (e, d) => activate(d))
      .on("keydown", (e, d) => {
        if (e.key !== "Enter" && e.key !== " ") return;
        e.preventDefault();
        activate(d);
      })
      .on("mousemove", (e, d) => showTip(e,
        `${d.cat}\n${d.pending} pending · ${d.active} active\n${percent(d.prop)} pending`))
      .on("mouseleave", hideTip);
    row.append("rect").attr("class", "hitrow").attr("x", -6).attr("width", W - 2).attr("height", rowH);
    row.append("text").attr("class", "cat-label").attr("y", 13).text(d => {
      const max = Math.max(12, Math.floor((barX - 10) / 6.7));
      return d.cat.length > max ? d.cat.slice(0, max - 1) + "…" : d.cat;
    });
    row.append("rect").attr("class", "pending").attr("x", barX).attr("y", 5).attr("height", 8).attr("rx", 2).attr("width", d => x(value(d)));
    row.append("text").attr("class", "val-label").attr("x", d => barX + x(value(d)) + 5).attr("y", 13)
      .text(d => fmt(value(d)));
    row.append("text").attr("class", "val-label").attr("y", 30)
      .text(d => `${d.pending} pending · ${d.active} active · ${percent(d.prop)} pending`);
    if (missing.length) row.append("text").attr("class", "val-label").attr("y", 44).text(missingLabel);
    const axis = d3.axisBottom(x).tickFormat(share ? d3.format(".1%") : fmt);
    axis.tickValues(share ? x.ticks(3) : x.ticks(3).filter(Number.isInteger));
    svg.append("g").attr("class", "axis").attr("transform", `translate(${barX + 7},${rows.length * rowH + 1})`).call(axis);
    svg.append("text").attr("class", "axis-title").attr("x", 7).attr("y", H - 3)
      .text(share ? "Share of category that is pending" : "Number of pending products");
  }

  // ------------------------------------------------- Shiny output bindings
  function makeBinding(cls, draw) {
    const b = new Shiny.OutputBinding();
    b.find = scope => $(scope).find("." + cls);
    b.renderValue = (el, data) => { el._data = data; draw(el, data); };
    b.resize = el => { if (el._data) draw(el, el._data); };
    Shiny.outputBindings.register(b, "foodcheck." + cls);
  }
  makeBinding("d3-hist", drawHist);
  makeBinding("d3-bar", drawBar);
})();
