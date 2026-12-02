// ---------------------------------------------------------------------------
// charts.js - "How sure is the app?" histogram (D3), a Shiny output binding
//   bars  : foods to check, by how alike they are to their best match
//   colour: orange = could be a copy (right of the line), green = looks new
//   lines : known copies (approved foods sharing a barcode), text file only
//   click : a bar -> input$score_hist_click (shows only those foods in the list)
// ---------------------------------------------------------------------------
(function () {
  const arr = x => Array.isArray(x) ? x : (x == null ? [] : [x]);

  let tip = null;
  function showTip(event, html) {
    if (!tip) tip = d3.select("body").append("div").attr("class", "viz-tip");
    tip.html(html).style("opacity", 1)
      .style("left", (event.pageX + 14) + "px").style("top", (event.pageY - 12) + "px");
  }
  function hideTip() { if (tip) tip.style("opacity", 0); }

  function drawHist(el, data) {
    el.innerHTML = "";
    if (!data) return;
    const lo = data.min_x != null ? +data.min_x : 0;
    const scores = arr(data.scores).map(s => Math.max(lo, +s));
    const known = arr(data.known).map(s => Math.max(lo, +s));
    const thr = +data.threshold;
    const W = el.clientWidth || 600, H = el.clientHeight || 250;
    const m = { t: 24, r: 14, b: known.length ? 66 : 40, l: 34 };
    const x = d3.scaleLinear().domain([lo, 1]).range([m.l, W - m.r]);
    const step = (1 - lo) / 20;
    const bins = d3.bin().domain([lo, 1 + 1e-9]).thresholds(d3.range(lo, 1, step))(scores);
    const y = d3.scaleLinear().domain([0, d3.max(bins, b => b.length) || 1]).nice().range([H - m.b, m.t]);

    const svg = d3.select(el).append("svg").attr("width", W).attr("height", H)
      .attr("role", "img").attr("aria-label", "How many foods are how alike their best match");

    svg.append("g").attr("class", "grid").attr("transform", `translate(${m.l},0)`)
      .call(d3.axisLeft(y).ticks(4).tickSize(-(W - m.l - m.r)).tickFormat(d3.format("d")))
      .call(g => g.select(".domain").remove());
    svg.append("g").attr("class", "axis").attr("transform", `translate(0,${H - m.b})`)
      .call(d3.axisBottom(x).ticks(Math.min(5, Math.floor(W / 90))).tickFormat(d3.format(".0%")));
    svg.append("text").attr("class", "axis-title").attr("x", m.l).attr("y", 12).text("Number of foods");
    svg.append("text").attr("class", "axis-title").attr("text-anchor", "end")
      .attr("x", W - m.r).attr("y", H - m.b + 30).text(data.xlab || "");

    const band = data.band != null ? +data.band : null;
    const isSel = b => band != null && Math.abs(b.x0 - band) < 1e-9;
    svg.append("g").selectAll("rect").data(bins).join("rect")
      .attr("class", b => (b.x0 >= thr - 1e-9 ? "bar copy" : "bar new") + (isSel(b) ? " sel" : band != null ? " dim" : ""))
      .attr("x", b => x(b.x0) + 1).attr("width", b => Math.max(0, x(b.x1) - x(b.x0) - 2))
      .attr("y", b => y(b.length)).attr("height", b => y(0) - y(b.length)).attr("rx", 3)
      .on("mousemove", (e, b) => showTip(e,
        `<b>${b.length} food${b.length === 1 ? "" : "s"}</b><br>${Math.round(100 * b.x0)}–${Math.round(100 * b.x1)}%<br>` +
        `<span class="muted">${b.x0 >= thr - 1e-9 ? "could be a copy" : "looks new"}</span><br>` +
        `<span class="muted">${isSel(b) ? "click to see all foods again" : "click to see these foods"}</span>`))
      .on("mouseleave", hideTip)
      // the chart is also an input: input$score_hist_click filters the list
      .on("click", (e, b) => {
        if (!b.length && !isSel(b)) return;
        const i = bins.indexOf(b);
        hideTip();
        Shiny.setInputValue(el.id + "_click", { x0: b.x0, x1: b.x1, first: i === 0, last: i === bins.length - 1, n: Date.now() }, { priority: "event" });
        const list = document.querySelector(".list-panel");
        if (list && !isSel(b)) list.scrollIntoView({ behavior: "smooth", block: "start" });
      });

    if (known.length) {
      const ry = H - m.b + 44;
      svg.append("g").selectAll("line").data(known).join("line").attr("class", "rug")
        .attr("x1", d => x(d)).attr("x2", d => x(d)).attr("y1", ry - 6).attr("y2", ry + 6);
      svg.append("text").attr("class", "axis-title").attr("x", m.l).attr("y", ry + 20)
        .text(`Little lines: ${known.length} foods we know are copies`);
    }

    const px = x(thr), right = px > W - 140;
    svg.append("line").attr("class", "thr").attr("x1", px).attr("x2", px).attr("y1", m.t - 4).attr("y2", H - m.b);
    svg.append("text").attr("class", "thr-lab").attr("x", px).attr("y", m.t - 8)
      .attr("text-anchor", right ? "end" : "start").attr("dx", right ? -4 : 4)
      .text(`copy from ${Math.round(100 * thr)}%`);
  }

  const b = new Shiny.OutputBinding();
  b.find = scope => $(scope).find(".d3-hist");
  b.renderValue = (el, data) => { el._data = data; drawHist(el, data); };
  b.resize = el => { if (el._data) drawHist(el, el._data); };
  Shiny.outputBindings.register(b, "foodcheck.hist");
  window.addEventListener("resize", () => document.querySelectorAll(".d3-hist").forEach(el => el._data && drawHist(el, el._data)));
})();
