// Profile map: respondents on the first two principal components, coloured by k-means profile, ringed if unusual.
// A box brush selects people and is shared through brushLink with the other charts.
var pmCur = null;   // the latest chart, so one link listener serves every redraw
window.profmap = function (m) {
  var u = function (v) { return Array.isArray(v) ? v[0] : v; };   // Shiny sends length-1 vectors as arrays
  var svg = d3.select("#profmap"); if (svg.empty()) return; svg.selectAll("*").remove();
  var lg = document.getElementById("profmap-leg"); if (lg) lg.innerHTML = m && u(m.legend) || "";
  if (!m || !m.pts || !m.pts.length) return;
  var W = 900, H = 420, mg = { l: 54, r: 14, t: 12, b: 44 }; svg.attr("viewBox", "0 0 " + W + " " + H);
  var P = m.pts.map(function (p) { return { id: u(p.id), x: u(p.x), y: u(p.y), cl: u(p.cl), odd: u(p.odd), tip: u(p.tip) }; }), x = d3.scaleLinear().domain(d3.extent(P, function (p) { return p.x; })).nice().range([mg.l, W - mg.r]),
      y = d3.scaleLinear().domain(d3.extent(P, function (p) { return p.y; })).nice().range([H - mg.b, mg.t]);
  svg.append("g").attr("transform", "translate(0," + (H - mg.b) + ")").call(d3.axisBottom(x).ticks(6));
  svg.append("g").attr("transform", "translate(" + mg.l + ",0)").call(d3.axisLeft(y).ticks(6));
  svg.append("text").attr("x", (mg.l + W - mg.r) / 2).attr("y", H - 8).attr("text-anchor", "middle").attr("font-size", 12).text("Main pattern 1 (" + u(m.xv).toFixed(0) + "% of the differences between people)");
  svg.append("text").attr("transform", "rotate(-90)").attr("x", -(mg.t + H - mg.b) / 2).attr("y", 14).attr("text-anchor", "middle").attr("font-size", 12).text("Main pattern 2 (" + u(m.yv).toFixed(0) + "%)");
  var tip = d3.select("body").selectAll(".profmap-tip").data([0]).join("div").attr("class", "profmap-tip")
    .style("position", "fixed").style("pointer-events", "none").style("display", "none").style("background", "#fff").style("border", "1px solid #ccc").style("padding", "4px 8px").style("font-size", "12px").style("z-index", 9);
  var dots = svg.append("g").selectAll("circle").data(P).join("circle").attr("cx", function (p) { return x(p.x); }).attr("cy", function (p) { return y(p.y); })
    .attr("r", function (p) { return p.odd ? 6 : 4.5; }).attr("fill", function (p) { return m.cols[p.cl]; }).attr("fill-opacity", .85)
    .attr("stroke", function (p) { return p.odd ? "#111" : "#fff"; }).attr("stroke-width", function (p) { return p.odd ? 2 : .8; })
    .on("mousemove", function (e, p) { tip.style("display", "block").html(p.tip).style("left", e.clientX + 12 + "px").style("top", e.clientY + 12 + "px"); })
    .on("mouseout", function () { tip.style("display", "none"); });
  function paint(ids) { dots.attr("opacity", function (p) { return !ids || ids.has(p.id) ? 1 : .12; }); }
  var busy = false, br = d3.brush().extent([[mg.l, mg.t], [W - mg.r, H - mg.b]]).on("brush end", function (e) {
    if (busy) return; var s = e.selection;
    var ids = s ? new Set(P.filter(function (p) { var px = x(p.x), py = y(p.y); return px >= s[0][0] && px <= s[1][0] && py >= s[0][1] && py <= s[1][1]; }).map(function (p) { return p.id; })) : null;
    paint(ids); window.brushLink.set(ids, "profmap");
  });
  var g = svg.append("g").call(br);
  pmCur = { paint: paint, clear: function () { busy = true; g.call(br.move, null); busy = false; } };
  if (window.brushLink.ids) paint(window.brushLink.ids);
};
window.brushLink.on(function (ids, from) { if (from === "profmap" || !pmCur) return; pmCur.clear(); pmCur.paint(ids); });
if (window.$ && window.Shiny) $(document).on("shiny:connected", function () { Shiny.addCustomMessageHandler("profmap", window.profmap); });
