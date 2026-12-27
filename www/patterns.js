// d3 pattern charts. R sends the respondents (position, segment, flag, hover text) and the chord counts with
// Shiny.sendCustomMessage("patterns", ...); each chart below uses one d3 module to expose a different structure in the same data.
// Drag a box on any chart except the chord (d3-brush): every chart then highlights the same respondents.
(function () {
  var W = 560, H = 400, M = { l: 48, r: 16, t: 14, b: 40 }, tip, P, m, qtAll, sim = null, vtimer = null, qtimer = null, noClear = false, ctimer = null, htimer = null, ctimer2 = null, SC = null;
  var sel = null, restyle = [], brushes = [], busy = false;

  function card(id) {
    var s = d3.select("#" + id); s.selectAll("*").remove();
    return s.attr("viewBox", "0 0 " + W + " " + H);
  }
  function showTip(ev, html) {
    var host = document.getElementById("patterns"), r = host.getBoundingClientRect();
    tip.html(html).style("display", "block").style("left", Math.min(ev.clientX - r.left + 12, r.width - 200) + "px").style("top", (ev.clientY - r.top + 12) + "px");
  }
  function hideTip() { tip.style("display", "none"); }
  function hoverable(sel_) {
    return sel_.on("mousemove", function (ev, d) { showTip(ev, d.tip); }).on("mouseleave", hideTip);
  }
  function on(p) { return !sel || sel.has(p.i); }

  // Shared scales: sleep hours across, symptom index up (positions lightly jittered by R so equal answers separate).
  function scales(svg) {
    var sx = d3.scaleLinear([0, 11], [M.l, W - M.r]), sy = d3.scaleLinear([.7, 5.3], [H - M.b, M.t]);
    var grid = function (g) { g.selectAll("line").attr("stroke", "#ececec"); g.select(".domain").remove(); g.selectAll("text").attr("font-size", 12); };
    svg.append("g").attr("transform", "translate(0," + (H - M.b) + ")").call(d3.axisBottom(sx).ticks(11).tickSize(-(H - M.t - M.b)).tickFormat(d3.format("d"))).call(grid);
    svg.append("g").attr("transform", "translate(" + M.l + ",0)").call(d3.axisLeft(sy).ticks(5).tickSize(-(W - M.l - M.r))).call(grid);
    svg.append("text").attr("x", (W + M.l) / 2).attr("y", H - 6).attr("text-anchor", "middle").attr("class", "ax").text("Sleep hours");
    svg.append("text").attr("transform", "rotate(-90)").attr("x", -H / 2).attr("y", 13).attr("text-anchor", "middle").attr("class", "ax").text("Symptom index (1-5)");
    P.forEach(function (p) { p.px = sx(p.x); p.py = sy(p.y); });
    SC = { sx: sx, sy: sy };
  }
  function dots(svg, r) {
    var d = svg.append("g").selectAll("circle").data(P).join("circle").attr("cx", function (p) { return p.px; }).attr("cy", function (p) { return p.py; })
      .attr("r", r).attr("fill", function (p) { return m.segCols[p.seg]; }).attr("stroke", "#fff").attr("pointer-events", "none");
    var style = function () { d.attr("fill-opacity", function (p) { return on(p) ? .9 : .1; }).attr("stroke-width", function (p) { return sel && on(p) ? 1.4 : .6; })
      .attr("stroke", function (p) { return sel && on(p) ? "#12302b" : "#fff"; }); };
    restyle.push(style); style();
    return d;
  }
  function note(svg, text) { svg.append("text").attr("x", W - M.r - 4).attr("y", M.t + 12).attr("text-anchor", "end").attr("class", "readout").text(text); }

  // d3-brush on top of a chart: drag a box to select; click empty space to clear. Hover tips come from the global quadtree.
  function brush(svg, id, pick, extent, tipFromQuadtree, extra) {
    var br = d3.brush().extent(extent).on("brush end", function (ev) {
      if (busy) return;
      if (noClear) { if (ev.type === "end") noClear = false; return; }   // a shift-click pins a circle; it must not touch the selection
      if (!ev.selection) { if (ev.type === "end") setSel(null, id); return; }
      var s = ev.selection; setSel(new Set(pick(s[0][0], s[0][1], s[1][0], s[1][1])), id);
    });
    var g = svg.append("g").call(br);
    g.select(".selection").attr("fill", "#e38b00").attr("fill-opacity", .12).attr("stroke", "#e38b00").attr("stroke-width", 1.5);
    if (tipFromQuadtree) g.select(".overlay").on("mousemove.tip", function (ev) {
      var q = d3.pointer(ev), p = qtAll.find(q[0], q[1], 12);
      if (p) showTip(ev, p.tip); else hideTip();
      if (extra) extra(q);
    }).on("mouseleave.tip", function () { hideTip(); if (extra) extra(null); });
    brushes.push({ id: id, br: br, g: g });
    return g;
  }
  var pickXY = function (x0, y0, x1, y1) { return P.filter(function (p) { return p.px >= x0 && p.px <= x1 && p.py >= y0 && p.py <= y1; }).map(function (p) { return p.i; }); };
  var xyExtent = function () { return [[M.l, M.t], [W - M.r, H - M.b]]; };

  function setSel(set, from) {
    sel = set;
    busy = true; brushes.forEach(function (b) { if (b.id !== from) b.g.call(b.br.move, null); }); busy = false;
    restyle.forEach(function (f) { f(); });
    summary();
    brushLink.set(sel ? new Set(P.filter(on).map(function (q) { return q.id; })) : null, "patterns");
  }
  function fromLink(ids, from) {   // a selection made on the 3D tab
    if (from === "patterns" || !P) return;
    var s = ids ? new Set(P.filter(function (q) { return ids.has(q.id); }).map(function (q) { return q.i; })) : null;
    sel = s && s.size ? s : null;
    busy = true; brushes.forEach(function (b) { b.g.call(b.br.move, null); }); busy = false;
    restyle.forEach(function (f) { f(); });
    summary();
  }
  function summary() {
    var el = document.getElementById("pat-sum"); if (!el) return;
    if (!sel) { el.innerHTML = "<b>Brush to explore.</b> Drag a box on any chart except the chord; every chart highlights the same respondents. Click empty space to clear."; return; }
    var s = P.filter(on), n = s.length;
    if (!n) { el.innerHTML = "Nothing inside that box."; return; }
    var seg = m.segLv.map(function (name, k) { var c = s.filter(function (p) { return p.seg === k; }).length; return c ? c + " " + name.toLowerCase() : null; }).filter(Boolean).join(", ");
    el.innerHTML = "<b>" + n + " of " + P.length + " selected</b> (" + Math.round(100 * n / P.length) + "%): " + Math.round(100 * s.filter(function (p) { return p.sleep < 7; }).length / n) +
      "% sleep under 7 h, mean sleep " + d3.mean(s, function (p) { return p.sleep; }).toFixed(1) + " h, mean symptom index " + d3.mean(s, function (p) { return p.symptom; }).toFixed(1) + ". By segment: " + seg + ".";
  }

  function ctl(svg, y, fn) {   // clickable control, right-aligned, with a white halo so it reads over the chart
    return svg.append("text").attr("x", W - M.r - 4).attr("y", y).attr("text-anchor", "end").attr("class", "ax").attr("stroke", "#fff").attr("stroke-width", 3)
      .attr("paint-order", "stroke").style("cursor", "pointer").on("click", fn);
  }

  // helpers for contour polygons (GeoJSON in pixel space): inside the outer ring and outside every hole
  function inContour(c, pt) {
    return c.coordinates.some(function (rings) {
      return d3.polygonContains(rings[0], pt) && !rings.slice(1).some(function (h) { return d3.polygonContains(h, pt); });
    });
  }

  // 1. d3-contour: where respondents concentrate. The density sharpens live; the wheel changes the smoothing and the peaks are re-found.
  // "show" restricts the density to short or rested sleepers, "rings" changes the number of levels. Hover a ring to see how many
  // respondents it holds; double-click it to select them everywhere.
  function contour() {
    var svg = card("pat-contour"); scales(svg);
    var bw = 18, nr = 7, mode = "all", done = false, cont = [], col, stroke = "#2b6cb0", geo = d3.geoPath();
    var modes = { all: { w: function () { return 1; }, ramp: d3.interpolateBlues, stroke: "#2b6cb0", label: "all respondents" },
                  short: { w: function (q) { return q.sleep < 7 ? 1 : 0; }, ramp: d3.interpolateRgb("#fdebd0", "#b35900"), stroke: "#b35900", label: "under 7 h" },
                  rested: { w: function (q) { return q.sleep >= 7 ? 1 : 0; }, ramp: d3.interpolateRgb("#dff0ec", "#006650"), stroke: "#006650", label: "7 h or more" } };
    var gC = svg.append("g").attr("pointer-events", "none"), gPk = svg.append("g").attr("pointer-events", "none");
    dots(svg, 3);
    var gH = svg.append("g").attr("pointer-events", "none");
    var out = svg.append("text").attr("x", M.l + 8).attr("y", M.t + 12).attr("class", "readout");
    svg.append("text").attr("x", M.l + 8).attr("y", H - M.b - 6).attr("class", "ax").text("wheel: smoothing \u00b7 double-click a ring: select its respondents");
    svg.append("text").attr("x", W - M.r - 4).attr("y", H - M.b - 6).attr("text-anchor", "end").attr("class", "ax").style("cursor", "pointer").text("\u21bb replay").on("click", form);
    var bMode = ctl(svg, M.t + 12, function () { mode = mode === "all" ? "short" : mode === "short" ? "rested" : "all"; refresh(); });
    var bRings = ctl(svg, M.t + 28, function () { nr = nr >= 12 ? 4 : nr + 1; refresh(); });
    function labels() { bMode.text("density of: " + modes[mode].label + " \u25b8"); bRings.text("rings: " + nr + " \u25b8"); }
    function compute(b) {
      cont = d3.contourDensity().x(function (q) { return q.px; }).y(function (q) { return q.py; }).weight(modes[mode].w).size([W, H]).bandwidth(b).cellSize(5).thresholds(nr)(P);
      col = d3.scaleSequential(modes[mode].ramp).domain([0, (d3.max(cont, function (c) { return c.value; }) || 1) * 1.1]); stroke = modes[mode].stroke;
    }
    function render() {
      gC.selectAll("path").data(cont).join("path").attr("d", geo).attr("fill", function (c) { return col(c.value); }).attr("fill-opacity", .5).attr("stroke", stroke).attr("stroke-opacity", .55);
      gPk.selectAll("*").remove();
      var top = cont[cont.length - 1];   // every separate blob in the highest ring is a peak (a typical profile)
      if (top) top.coordinates.forEach(function (poly) {
        var c = geo.centroid({ type: "Polygon", coordinates: poly });
        gPk.append("path").attr("d", d3.symbol(d3.symbolStar, 150)()).attr("transform", "translate(" + c + ")").attr("fill", "#c0560a").attr("stroke", "#fff").attr("stroke-width", 1);
        gPk.append("text").attr("x", c[0] + 10).attr("y", c[1] - 8).attr("class", "ax").attr("fill", "#c0560a").attr("font-weight", 700).attr("stroke", "#fff").attr("stroke-width", 3).attr("paint-order", "stroke")
          .text("peak " + SC.sx.invert(c[0]).toFixed(1) + " h, " + SC.sy.invert(c[1]).toFixed(1));
      });
    }
    function refresh() { gH.selectAll("*").remove(); compute(bw); render(); labels(); out.text("showing the density of respondents sleeping " + modes[mode].label + ", " + nr + " rings"); }
    function ringAt(q) { for (var i = cont.length - 1; i >= 0; i--) if (inContour(cont[i], q)) return { c: cont[i], k: i + 1 }; return null; }
    function form() {   // live formation: start blurred and sharpen into the final density
      if (ctimer) ctimer.stop(); done = false; bw = 18; labels(); out.text("sharpening...");
      if (window.patInstant) { compute(bw); render(); done = true; out.text("hover a ring"); return; }   // test hook: skip the animation
      ctimer = d3.timer(function (el) {
        var u = Math.min(1, el / 1800); compute(60 - 42 * d3.easeCubicOut(u)); render();
        if (u >= 1) { ctimer.stop(); compute(bw); render(); done = true; out.text("hover a ring"); }
      });
    }
    function hover(q) {
      gH.selectAll("*").remove();
      if (!q || !done) { if (done) out.text("hover a ring"); return; }
      gH.append("line").attr("x1", q[0]).attr("x2", q[0]).attr("y1", M.t).attr("y2", H - M.b).attr("stroke", "#12302b").attr("stroke-opacity", .35).attr("stroke-dasharray", "3 3");
      gH.append("line").attr("y1", q[1]).attr("y2", q[1]).attr("x1", M.l).attr("x2", W - M.r).attr("stroke", "#12302b").attr("stroke-opacity", .35).attr("stroke-dasharray", "3 3");
      gH.append("text").attr("x", q[0] + 6).attr("y", q[1] - 6).attr("class", "ax").attr("stroke", "#fff").attr("stroke-width", 3).attr("paint-order", "stroke")
        .text(SC.sx.invert(q[0]).toFixed(1) + " h, " + SC.sy.invert(q[1]).toFixed(1));
      var r = ringAt(q);
      if (!r) { out.text("outside every ring: unusual respondents live here"); return; }
      var inside = P.filter(function (p) { return inContour(r.c, [p.px, p.py]); }), low = inside.filter(function (p) { return p.sleep < 7; }).length;
      gH.append("path").attr("d", geo(r.c)).attr("fill", "#e38b00").attr("fill-opacity", .18).attr("stroke", "#12302b").attr("stroke-width", 2.2);
      out.text("ring " + r.k + " of " + cont.length + ": " + inside.length + " respondents (" + Math.round(100 * inside.length / P.length) + "%), " + Math.round(100 * low / Math.max(inside.length, 1)) + "% sleep under 7 h");
    }
    brush(svg, "contour", pickXY, xyExtent(), true, hover);
    svg.select(".overlay").on("wheel.bw", function (ev) {
      ev.preventDefault(); if (!done) return;
      bw = Math.max(6, Math.min(70, bw * (ev.deltaY < 0 ? .9 : 1.1))); compute(bw); render(); out.text("smoothing " + Math.round(bw) + " px"); gH.selectAll("*").remove();
    }).on("dblclick.ring", function (ev) {
      var r = done && ringAt(d3.pointer(ev)); if (!r) return;
      setSel(new Set(P.filter(function (p) { return inContour(r.c, [p.px, p.py]); }).map(function (p) { return p.i; })), "contour");
    });
    form();
  }

  // 2. d3-delaunay: the triangulation (dark edges) and its dual, the Voronoi cells, formed live one respondent at a time. Afterwards:
  // the cursor is a new respondent (its cell and neighbours light up) or, in triangle mode, the triangle under it with its empty circumcircle;
  // double-click adds your own site, drag moves it, double-click it to remove; "colour" switches segment / sleep / cell area (crowding).
  function voronoi() {
    var svg = card("pat-voronoi"); scales(svg);
    var box = [M.l, M.t, W - M.r, H - M.b], px = function (p) { return p.px; }, py = function (p) { return p.py; }, xy = function (p) { return [p.px, p.py]; };
    var gC = svg.append("g").attr("pointer-events", "none");
    var gE = svg.append("path").attr("fill", "none").attr("stroke", "#12302b").attr("stroke-opacity", .45).attr("stroke-width", .9).attr("pointer-events", "none");
    var gP = svg.append("g").attr("pointer-events", "none"), gCur = svg.append("g").attr("pointer-events", "none");
    var out = svg.append("text").attr("x", M.l + 8).attr("y", H - M.b - 6).attr("class", "readout");
    svg.append("text").attr("x", M.l + 8).attr("y", H - M.b - 22).attr("class", "ax").attr("stroke", "#fff").attr("stroke-width", 3).attr("paint-order", "stroke").text("double-click: add a site \u00b7 drag it \u00b7 double-click it: remove");
    var full = d3.Delaunay.from(P, px, py);   // isolation = distance to the nearest Delaunay neighbour in the finished triangulation
    P.forEach(function (p, i) { p.nn = d3.min(Array.from(full.neighbors(i)), function (j) { return Math.hypot(P[j].px - p.px, P[j].py - p.py); }); });
    var isTop = new Set(P.slice().sort(function (a, b) { return b.nn - a.nn; }).slice(0, 5));
    var order = d3.shuffle(P.slice()), extras = [], nextU = 0, done = false, cellS, ptS, shown = 0, curDel = null, curPts = [], areaScale = null, cmode = "segment", hmode = "site", gU = null;
    var colourOf = function (p) { return p.user ? "#6a51a3" : cmode === "segment" ? m.segCols[p.seg] : cmode === "sleep" ? (p.sleep < 7 ? "#e38b00" : "#007a63") : areaScale(Math.log(p.area + 1)); };
    var dotColour = function (p) { return cmode === "sleep" ? (p.sleep < 7 ? "#e38b00" : "#007a63") : m.segCols[p.seg]; };   // a dot keeps its segment colour (or sleep class), whatever colours the cells
    var bColour = ctl(svg, M.t + 28, function () { cmode = cmode === "segment" ? "sleep" : cmode === "sleep" ? "area" : "segment"; labels(); style(); });
    var bMode = ctl(svg, M.t + 44, function () { hmode = hmode === "site" ? "triangle" : "site"; labels(); gCur.selectAll("*").remove(); });
    function labels() { bColour.text("colour: " + (cmode === "area" ? "cell area (crowding)" : cmode === "sleep" ? "sleep class" : "segment") + " \u25b8"); bMode.text("hover: " + (hmode === "site" ? "new respondent" : "triangle + circle") + " \u25b8"); }
    function style() {
      if (!cellS) return;
      cellS.attr("fill", colourOf).attr("fill-opacity", function (p) { return p.user ? .35 : !on(p) ? .06 : done && isTop.has(p) ? .55 : sel ? .5 : .3; })
        .attr("stroke", function (p) { return done && isTop.has(p) ? "#12302b" : "#fff"; }).attr("stroke-width", function (p) { return done && isTop.has(p) ? 1.8 : .6; });
      ptS.attr("opacity", function (p) { return on(p) ? 1 : .25; }).attr("r", function (p) { return done && isTop.has(p) ? 5.5 : 3.2; })
        .attr("fill", function (p) { return done && isTop.has(p) ? "#fff" : dotColour(p); }).attr("stroke", "#12302b").attr("stroke-width", function (p) { return done && isTop.has(p) ? 2.2 : .8; });
    }
    function drawUser() {
      if (!gU) return;
      gU.selectAll("circle").data(extras, function (p) { return p.i; }).join("circle").attr("cx", px).attr("cy", py).attr("r", 7).attr("fill", "#6a51a3").attr("stroke", "#fff").attr("stroke-width", 2).style("cursor", "grab")
        .on("dblclick.rm", function (ev, p) { ev.stopPropagation(); extras.splice(extras.indexOf(p), 1); draw(shown || P.length); })
        .call(d3.drag().on("drag", function (ev, p) { p.px = ev.x; p.py = ev.y; draw(shown || P.length); }));
    }
    function draw(n) {
      curPts = order.slice(0, n).concat(extras);
      var del = d3.Delaunay.from(curPts, px, py), vor = del.voronoi(box), path = d3.path(); curDel = del;
      del.render(path); gE.attr("d", path.toString());
      curPts.forEach(function (p, k) { p.poly = vor.cellPolygon(k); p.area = p.poly ? Math.abs(d3.polygonArea(p.poly)) : 0; });
      var ar = curPts.map(function (p) { return Math.log(p.area + 1); }); areaScale = d3.scaleSequential(d3.interpolateYlOrRd).domain([d3.min(ar), d3.max(ar)]);
      cellS = gC.selectAll("path").data(curPts, function (p) { return p.i; }).join("path").attr("d", function (p) { return p.poly ? "M" + p.poly.join("L") + "Z" : null; });
      ptS = gP.selectAll("circle").data(curPts.filter(function (p) { return !p.user; }), function (p) { return p.i; }).join("circle").attr("cx", px).attr("cy", py);
      style(); drawUser();
    }
    function form() {   // live formation: respondents arrive one by one and the mesh re-triangulates
      if (vtimer) vtimer.stop(); done = false; shown = 0; gCur.selectAll("*").remove(); out.text("forming..."); labels();
      var finish = function () { shown = P.length; draw(P.length); done = true; style(); out.text("move the mouse over the mesh"); };
      if (window.patInstant) { finish(); return; }   // test hook: skip the animation
      vtimer = d3.timer(function (el) {
        var n = Math.min(P.length, Math.max(1, Math.ceil(el / 2800 * P.length)));
        if (n !== shown) { shown = n; draw(n); }
        if (n >= P.length) { vtimer.stop(); finish(); }
      });
    }
    function circum(a, b, c) {
      var d = 2 * (a.px * (b.py - c.py) + b.px * (c.py - a.py) + c.px * (a.py - b.py)), a2 = a.px * a.px + a.py * a.py, b2 = b.px * b.px + b.py * b.py, c2 = c.px * c.px + c.py * c.py;
      var ux = (a2 * (b.py - c.py) + b2 * (c.py - a.py) + c2 * (a.py - b.py)) / d, uy = (a2 * (c.px - b.px) + b2 * (a.px - c.px) + c2 * (b.px - a.px)) / d;
      return [ux, uy, Math.hypot(a.px - ux, a.py - uy)];
    }
    restyle.push(style);
    note(svg, "ringed = 5 most isolated");
    svg.append("text").attr("x", W - M.r - 4).attr("y", H - M.b - 6).attr("text-anchor", "end").attr("class", "ax").style("cursor", "pointer").text("\u21bb replay").on("click", form);
    brush(svg, "voronoi", pickXY, xyExtent(), true, function (q) {
      gCur.selectAll("*").remove();
      if (!q || !done) return;
      if (hmode === "triangle") {
        var T = curDel.triangles, hit = -1;
        for (var t = 0; t < T.length; t += 3) if (d3.polygonContains([xy(curPts[T[t]]), xy(curPts[T[t + 1]]), xy(curPts[T[t + 2]])], q)) { hit = t; break; }
        if (hit < 0) { out.text("outside the triangulation"); return; }
        var tri = [curPts[T[hit]], curPts[T[hit + 1]], curPts[T[hit + 2]]], cc = circum(tri[0], tri[1], tri[2]);
        var inside = curPts.filter(function (p) { return tri.indexOf(p) < 0 && Math.hypot(p.px - cc[0], p.py - cc[1]) < cc[2] - 1e-6; }).length;
        gCur.append("circle").attr("cx", cc[0]).attr("cy", cc[1]).attr("r", cc[2]).attr("fill", "#e38b00").attr("fill-opacity", .06).attr("stroke", "#e38b00").attr("stroke-width", 1.6).attr("stroke-dasharray", "5 3");
        gCur.append("path").attr("d", "M" + tri.map(xy).join("L") + "Z").attr("fill", "#e38b00").attr("fill-opacity", .3).attr("stroke", "#e38b00").attr("stroke-width", 2);
        tri.forEach(function (p) { gCur.append("circle").attr("cx", p.px).attr("cy", p.py).attr("r", 5).attr("fill", "#fff").attr("stroke", "#e38b00").attr("stroke-width", 2); });
        var lows = tri.filter(function (p) { return p.sleep < 7; }).length;
        out.text("triangle: 3 respondents (" + lows + " under 7 h), " + inside + " others inside its circle");
        return;
      }
      var del2 = d3.Delaunay.from(curPts.map(xy).concat([q])), poly = del2.voronoi(box).cellPolygon(curPts.length);
      if (!poly) return;
      var nb = Array.from(del2.neighbors(curPts.length)).filter(function (j) { return j < curPts.length; });
      gCur.append("path").attr("d", "M" + poly.join("L") + "Z").attr("fill", "#e38b00").attr("fill-opacity", .2).attr("stroke", "#e38b00").attr("stroke-width", 2);
      nb.forEach(function (j) { gCur.append("line").attr("x1", q[0]).attr("y1", q[1]).attr("x2", curPts[j].px).attr("y2", curPts[j].py).attr("stroke", "#e38b00").attr("stroke-width", 1.8); });
      gCur.append("circle").attr("cx", q[0]).attr("cy", q[1]).attr("r", 5).attr("fill", "#e38b00").attr("stroke", "#fff").attr("stroke-width", 1.5);
      var real = nb.filter(function (j) { return !curPts[j].user; }), low = real.filter(function (j) { return curPts[j].sleep < 7; }).length;
      out.text(nb.length + " neighbours here, " + Math.round(100 * low / Math.max(real.length, 1)) + "% sleep under 7 h, cell area " + Math.round(Math.abs(d3.polygonArea(poly))) + " px\u00b2");
    });
    svg.select(".overlay").on("dblclick.add", function (ev) {
      if (!done) return; var q = d3.pointer(ev);
      extras.push({ px: q[0], py: q[1], user: true, i: "u" + (nextU++), seg: -1, sleep: NaN, symptom: NaN, tip: "Added site" }); draw(P.length);
    });
    gU = svg.append("g");   // added sites sit above the brush layer so they can be dragged
    form();
  }

  // 3. d3-quadtree: the tree is built live (cells split as respondents are inserted). Hover runs a radius search: orange cells were
  // visited, the rest were skipped without looking at a single respondent. Wheel changes the radius; shift-click pins a circle to compare.
  function quad() {
    var svg = card("pat-quad"); scales(svg);
    var R = 38, pinned = null, last = null, done = false, tree = null, total = 0;
    var gT = svg.append("g").attr("pointer-events", "none"), gV = svg.append("g").attr("pointer-events", "none");
    var d = dots(svg, 3.4), gH = svg.append("g").attr("pointer-events", "none");
    var o1 = svg.append("text").attr("x", M.l + 8).attr("y", M.t + 12).attr("class", "readout");
    var o2 = svg.append("text").attr("x", M.l + 8).attr("y", M.t + 28).attr("class", "readout").attr("fill", "#2b6cb0");
    svg.append("text").attr("x", W - M.r - 4).attr("y", H - M.b - 6).attr("text-anchor", "end").attr("class", "ax").style("cursor", "pointer").text("\u21bb replay").on("click", form);
    svg.append("text").attr("x", M.l + 8).attr("y", H - M.b - 6).attr("class", "ax").text("wheel: radius \u00b7 shift-click: pin a circle");
    var revealed = new Set();
    function dotVis() { d.attr("opacity", function (p) { return revealed.has(p) ? 1 : 0; }); }
    function cellsOf(t) { var out = []; t.visit(function (n, x0, y0, x1, y1) { out.push([x0, y0, x1, y1]); }); return out; }
    function drawTree(t) {
      var cs = cellsOf(t); total = cs.length;
      gT.selectAll("rect").data(cs).join("rect").attr("x", function (c) { return c[0]; }).attr("y", function (c) { return c[1]; })
        .attr("width", function (c) { return c[2] - c[0]; }).attr("height", function (c) { return c[3] - c[1]; })
        .attr("fill", "none").attr("stroke", "#9aa8a4").attr("stroke-opacity", .55).attr("stroke-width", .7);
    }
    function search(q, r) {
      var hit = [], seen = [];
      tree.visit(function (node, x0, y0, x1, y1) {
        var skip = x0 > q[0] + r || x1 < q[0] - r || y0 > q[1] + r || y1 < q[1] - r;
        if (!skip) seen.push([x0, y0, x1, y1]);
        if (!skip && !node.length) do { var p = node.data; if (Math.hypot(p.px - q[0], p.py - q[1]) <= r) hit.push(p); } while ((node = node.next));
        return skip;
      });
      return { hit: hit, seen: seen };
    }
    function describe(s) {
      var low = s.hit.filter(function (p) { return p.sleep < 7; }).length;
      return s.hit.length ? s.hit.length + " nearby, " + Math.round(100 * low / s.hit.length) + "% sleep under 7 h, mean symptom " + d3.mean(s.hit, function (p) { return p.symptom; }).toFixed(1) : "nobody nearby";
    }
    function hover(q) {
      gH.selectAll(".h").remove(); gV.selectAll("*").remove(); last = q;
      if (!done) return;
      if (pinned) {   // the pinned circle and its neighbours stay on screen for comparison
        var sp = search(pinned.q, pinned.r);
        gH.append("circle").attr("class", "h").attr("cx", pinned.q[0]).attr("cy", pinned.q[1]).attr("r", pinned.r).attr("fill", "#2b6cb0").attr("fill-opacity", .1).attr("stroke", "#2b6cb0").attr("stroke-width", 1.8).attr("stroke-dasharray", "5 3");
        sp.hit.forEach(function (p) { gH.append("circle").attr("class", "h").attr("cx", p.px).attr("cy", p.py).attr("r", 6).attr("fill", "none").attr("stroke", "#2b6cb0").attr("stroke-width", 1.6); });
        o2.text("pinned: " + describe(sp));
      } else o2.text("");
      if (!q) { o1.text("hover: who is nearby?"); return; }
      var s = search(q, R);
      gV.selectAll("rect").data(s.seen).join("rect").attr("x", function (c) { return c[0]; }).attr("y", function (c) { return c[1]; })
        .attr("width", function (c) { return c[2] - c[0]; }).attr("height", function (c) { return c[3] - c[1]; }).attr("fill", "none").attr("stroke", "#e38b00").attr("stroke-opacity", .7).attr("stroke-width", 1);
      gH.append("circle").attr("class", "h").attr("cx", q[0]).attr("cy", q[1]).attr("r", R).attr("fill", "#e38b00").attr("fill-opacity", .12).attr("stroke", "#e38b00").attr("stroke-width", 1.8);
      s.hit.forEach(function (p) {
        gH.append("line").attr("class", "h").attr("x1", q[0]).attr("y1", q[1]).attr("x2", p.px).attr("y2", p.py).attr("stroke", "#e38b00").attr("stroke-opacity", .55);
        gH.append("circle").attr("class", "h").attr("cx", p.px).attr("cy", p.py).attr("r", 6).attr("fill", "none").attr("stroke", "#12302b").attr("stroke-width", 1.6);
      });
      var nn = tree.find(q[0], q[1]);
      if (nn) gH.append("circle").attr("class", "h").attr("cx", nn.px).attr("cy", nn.py).attr("r", 9).attr("fill", "none").attr("stroke", "#c0560a").attr("stroke-width", 2.2);
      o1.text(describe(s) + " \u00b7 checked " + s.seen.length + " of " + total + " cells");
    }
    function form() {   // live formation: respondents are inserted one by one and the cells split
      if (qtimer) qtimer.stop(); if (ctimer) ctimer.stop(); if (htimer) htimer.stop(); if (ctimer2) ctimer2.stop(); done = false; revealed = new Set(); pinned = null; gH.selectAll("*").remove(); gV.selectAll("*").remove(); o2.text(""); o1.text("building the tree...");
      var order = d3.shuffle(P.slice()), shown = 0;
      var finish = function () { tree = qtAll; revealed = new Set(P); dotVis(); drawTree(tree); done = true; o1.text("hover: who is nearby?"); };
      if (window.patInstant) { finish(); return; }   // test hook: skip the animation
      dotVis();
      qtimer = d3.timer(function (el) {
        var n = Math.min(P.length, Math.max(1, Math.ceil(el / 2600 * P.length)));
        if (n !== shown) { shown = n; var t = d3.quadtree().x(function (p) { return p.px; }).y(function (p) { return p.py; }).addAll(order.slice(0, n)); revealed = new Set(order.slice(0, n)); dotVis(); drawTree(t); }
        if (n >= P.length) { qtimer.stop(); finish(); }
      });
    }
    brush(svg, "quad", pickXY, xyExtent(), true, hover);
    svg.select(".overlay").on("mousedown.pin", function (ev) { if (ev.shiftKey) noClear = true; }, true)
      .on("click.pin", function (ev) { if (ev.shiftKey && done) { var q = d3.pointer(ev); pinned = pinned ? null : { q: q, r: R }; hover(q); } })
      .on("wheel.r", function (ev) { ev.preventDefault(); R = Math.max(12, Math.min(130, R * (ev.deltaY < 0 ? 1.1 : .9))); if (last) hover(last); });
    form();
  }

  // 4. d3-polygon: each segment's convex hull grows live as its respondents are added. Hover a hull for its centroid, area and how much it
  // overlaps the others; dashed inner outlines are the nested hull layers (peeling the hull away). Double-click selects everyone inside.
  function hulls() {
    var svg = card("pat-hull"); scales(svg);
    var gHl = svg.append("g").attr("pointer-events", "none"), gLay = svg.append("g").attr("pointer-events", "none");
    var segs = m.segLv.map(function (name, s) {
      var col = m.segCols[s];
      return { s: s, name: name, pts: d3.shuffle(P.filter(function (p) { return p.seg === s; })), hull: null, col: col,
               path: gHl.append("path").attr("fill", col).attr("fill-opacity", .16).attr("stroke", col).attr("stroke-width", 2),
               ring: gHl.append("circle").attr("r", 7).attr("fill", "#fff").attr("stroke", col).attr("stroke-width", 3).style("display", "none") };
    });
    var sh = svg.append("path").attr("fill", "none").attr("stroke", "#12302b").attr("stroke-width", 2).attr("stroke-dasharray", "6 4").attr("pointer-events", "none");
    restyle.push(function () {
      var h = sel && sel.size >= 3 ? d3.polygonHull(P.filter(on).map(function (p) { return [p.px, p.py]; })) : null;
      sh.attr("d", h ? "M" + h.join("L") + "Z" : null);
    });
    dots(svg, 3);
    var gHi = svg.append("g").attr("pointer-events", "none"), done = false;
    var o1 = svg.append("text").attr("x", M.l + 8).attr("y", H - M.b - 22).attr("class", "readout"), o2 = svg.append("text").attr("x", M.l + 8).attr("y", H - M.b - 6).attr("class", "readout");
    note(svg, "rings = segment centres, dashed = brushed");
    svg.append("text").attr("x", W - M.r - 4).attr("y", H - M.b - 6).attr("text-anchor", "end").attr("class", "ax").style("cursor", "pointer").text("\u21bb replay").on("click", form);
    var hullOf = function (pts) { return pts.length >= 3 ? d3.polygonHull(pts.map(function (p) { return [p.px, p.py]; })) : null; };
    var dataArea = function (h) { return Math.abs(d3.polygonArea(h.map(function (v) { return [SC.sx.invert(v[0]), SC.sy.invert(v[1])]; }))); };   // hours x index points
    function drawAll(frac) {
      segs.forEach(function (g) { g.hull = hullOf(g.pts.slice(0, Math.max(3, Math.ceil(frac * g.pts.length)))); g.path.attr("d", g.hull ? "M" + g.hull.join("L") + "Z" : null); });
    }
    function finish() {
      done = true; drawAll(1);
      segs.forEach(function (g) { if (!g.hull) return; g.best = null; g.cen = d3.polygonCentroid(g.hull); g.area = dataArea(g.hull); g.ring.attr("cx", g.cen[0]).attr("cy", g.cen[1]).style("display", null); });
      o1.text("hover a hull");
    }
    function form() {   // live formation: members are added to each hull one at a time
      if (htimer) htimer.stop(); done = false; gHi.selectAll("*").remove(); gLay.selectAll("*").remove(); segs.forEach(function (g) { g.ring.style("display", "none"); }); o1.text("growing hulls..."); o2.text("");
      if (window.patInstant) { finish(); return; }   // test hook: skip the animation
      htimer = d3.timer(function (el) { var u = Math.min(1, el / 2400); drawAll(u); if (u >= 1) { htimer.stop(); finish(); } });
    }
    function overlap(a, b) {   // share of hull a's area that also lies inside hull b, by sampling a grid over a's bounding box
      var xs = a.map(function (v) { return v[0]; }), ys = a.map(function (v) { return v[1]; }), n = 0, k = 0;
      for (var x = d3.min(xs); x <= d3.max(xs); x += 4) for (var y = d3.min(ys); y <= d3.max(ys); y += 4) if (d3.polygonContains(a, [x, y])) { n++; if (d3.polygonContains(b, [x, y])) k++; }
      return n ? k / n : 0;
    }
    function layers(g) {   // peel the hull: remove its vertices, hull what is left, repeat
      var rem = g.pts.slice(), out = [];
      while (rem.length >= 3) { var h = hullOf(rem); if (!h) break; out.push(h); rem = rem.filter(function (p) { return !h.some(function (v) { return v[0] === p.px && v[1] === p.py; }); }); }
      return out;
    }
    function hullAt(q) {
      var c = segs.filter(function (g) { return g.hull && d3.polygonContains(g.hull, q); });
      return c.sort(function (a, b) { return Math.abs(d3.polygonArea(a.hull)) - Math.abs(d3.polygonArea(b.hull)); })[0];
    }
    function hover(q) {
      gHi.selectAll("*").remove(); gLay.selectAll("*").remove();
      segs.forEach(function (g) { g.path.attr("stroke-width", 2).attr("fill-opacity", done ? .16 : g.path.attr("fill-opacity")); });
      if (!done) return;
      var g = q && hullAt(q);
      if (!g) { o1.text("hover a hull"); o2.text(""); return; }
      g.path.attr("stroke-width", 4).attr("fill-opacity", .3);
      var ls = layers(g);
      ls.slice(1).forEach(function (h, k) { gLay.append("path").attr("d", "M" + h.join("L") + "Z").attr("fill", "none").attr("stroke", g.col).attr("stroke-width", 1.3).attr("stroke-dasharray", "4 3").attr("stroke-opacity", Math.max(.25, .9 - k * .2)); });
      var best = g.best || (g.best = segs.filter(function (o) { return o !== g && o.hull; }).map(function (o) { return { o: o, f: overlap(g.hull, o.hull) }; }).sort(function (u, v) { return v.f - u.f; })[0]);   // computed once per hull
      o1.text(g.name + ": " + g.pts.length + " respondents, centre " + SC.sx.invert(g.cen[0]).toFixed(1) + " h / " + SC.sy.invert(g.cen[1]).toFixed(1));
      o2.text("area " + g.area.toFixed(1) + ", " + ls.length + " nested layers" + (best ? ", overlaps " + Math.round(100 * best.f) + "% with " + best.o.name : ""));
    }
    brush(svg, "hull", pickXY, xyExtent(), true, hover);
    svg.select(".overlay").on("dblclick.hull", function (ev) {
      var g = done && hullAt(d3.pointer(ev)); if (!g) return;
      setSel(new Set(P.filter(function (p) { return d3.polygonContains(g.hull, [p.px, p.py]); }).map(function (p) { return p.i; })), "hull");
    });
    form();
  }

  // 5. d3-force: respondents burst out of the centre. Each is linked to its k most similar respondents (nearest in sleep and symptoms);
  // dashed links cross segments. Hover a node to light up its neighbours, click to pin it, drag to pull (it stays where you drop it,
  // double-click releases). The controls in the middle change k and switch between a segment layout and a pure similarity layout.
  function force() {
    var svg = card("pat-force"), C = [[W * .27, H * .3], [W * .73, H * .3], [W * .27, H * .72], [W * .73, H * .72]];
    if (sim) sim.stop();
    var k = 3, mode = "segments", pin = null, hov = null, links = [], L, adj = [];
    var nodes = P.map(function (p) { return { i: p.i, tip: p.tip, seg: p.seg, flag: p.flag, r: 3.5 + 1.9 * p.symptom, p: p, x: W / 2, y: H / 2 }; });
    var titles = m.segLv.map(function (name, s) {
      return svg.append("text").attr("x", C[s][0]).attr("y", s < 2 ? 18 : H - 10).attr("text-anchor", "middle").attr("class", "ax").attr("fill", m.segCols[s]).attr("font-weight", 700)
        .text(name + " (" + P.filter(function (p) { return p.seg === s; }).length + ")");
    });
    var out = svg.append("text").attr("x", W / 2).attr("y", H / 2 + 4).attr("text-anchor", "middle").attr("class", "readout").attr("stroke", "#fff").attr("stroke-width", 4).attr("paint-order", "stroke");
    var ctl = function (y, txt, fn) { return svg.append("text").attr("x", W / 2).attr("y", y).attr("text-anchor", "middle").attr("class", "ax").style("cursor", "pointer").text(txt).on("click", fn); };
    var bReplay = ctl(18, "\u21bb replay", function () { nodes.forEach(function (n) { n.x = W / 2 + Math.random(); n.y = H / 2 + Math.random(); n.fx = n.fy = null; n.pinned = false; }); pin = null; sim.alpha(1).restart(); style(); });
    var bK = ctl(34, "", function () { k = k % 6 + 1; bindLinks(); sim.alpha(.7).restart(); });
    var bMode = ctl(50, "", function () { mode = mode === "segments" ? "similarity" : "segments"; setMode(); sim.alpha(.9).restart(); });
    var cmodes = ["segment", "sleep class", "symptoms", "screen time"], cmode = 0, gLeg = svg.append("g").attr("pointer-events", "none");
    var scrCols = m.chord.cols.slice(0, 4), scrNames = m.chord.names.slice(0, 4), symRamp = d3.scaleSequential(d3.interpolateYlOrRd).domain([1, 5.5]);
    var bCol = ctl(66, "", function () { cmode = (cmode + 1) % cmodes.length; legend(); style(); });
    function fillOf(n) { var p = n.p; return cmode === 0 ? m.segCols[n.seg] : cmode === 1 ? (p.sleep < 7 ? "#e38b00" : "#007a63") : cmode === 2 ? symRamp(p.symptom) : scrCols[p.scr]; }
    function legend() {   // colour key for whatever the dots currently show
      bCol.text("colour: " + cmodes[cmode] + " \u25b8");
      var rows = cmode === 0 ? m.segLv.map(function (nm, s) { return [m.segCols[s], nm.replace(" use,", ",")]; })
        : cmode === 1 ? [["#e38b00", "sleeps under 7 h"], ["#007a63", "sleeps 7 h or more"]]
        : cmode === 2 ? [[symRamp(1), "symptoms low (1)"], [symRamp(3), "medium (3)"], [symRamp(5), "high (5)"]]
        : scrCols.map(function (c, i) { return [c, "screen " + scrNames[i]]; });
      rows.push(["#fff", "size = symptoms", "#12302b"]); rows.push(["#fff", "dark ring = anomaly", "#12302b", 2.5]);
      gLeg.selectAll("*").remove();
      rows.forEach(function (r, i) {
        gLeg.append("circle").attr("cx", W / 2 - 52).attr("cy", H - 108 + i * 15).attr("r", i >= rows.length - 2 ? 3.5 + (i === rows.length - 2 ? 0 : 0) : 5).attr("fill", r[0]).attr("stroke", r[2] || "#12302b").attr("stroke-width", r[3] || (r[2] ? 1 : .6));
        gLeg.append("text").attr("x", W / 2 - 42).attr("y", H - 104 + i * 15).attr("class", "ax").attr("font-size", 11).text(r[1]);
      });
    }
    brush(svg, "force", function (x0, y0, x1, y1) { return nodes.filter(function (n) { return n.x >= x0 && n.x <= x1 && n.y >= y0 && n.y <= y1; }).map(function (n) { return n.i; }); }, [[0, 0], [W, H]], false);
    var gL = svg.append("g").attr("pointer-events", "none");
    var idx = function (e) { return typeof e === "object" ? e.index : e; };
    function makeLinks() {   // k nearest neighbours in the sleep x symptom plane, each pair once
      var out = [], seen = new Set();
      P.forEach(function (a, ia) {
        P.map(function (b, ib) { return { ib: ib, d: ib === ia ? Infinity : Math.hypot(a.px - b.px, a.py - b.py) }; }).sort(function (u, v) { return u.d - v.d; }).slice(0, k).forEach(function (c) {
          var key = Math.min(ia, c.ib) + "-" + Math.max(ia, c.ib);
          if (!seen.has(key)) { seen.add(key); out.push({ source: ia, target: c.ib, cross: a.seg !== P[c.ib].seg }); }
        });
      });
      return out;
    }
    function bindLinks() {
      links = makeLinks();
      adj = nodes.map(function () { return []; });
      links.forEach(function (l) { adj[idx(l.source)].push(idx(l.target)); adj[idx(l.target)].push(idx(l.source)); });
      L = gL.selectAll("line").data(links).join("line").attr("stroke", function (l) { return l.cross ? "#12302b" : "#8aa39d"; })
        .attr("stroke-dasharray", function (l) { return l.cross ? "4 3" : null; }).attr("stroke-width", function (l) { return l.cross ? 1.2 : .8; });
      if (sim) sim.force("link", d3.forceLink(links).distance(mode === "segments" ? 30 : 24).strength(mode === "segments" ? .05 : .35));
      bK.text("links: " + k + " nearest \u25b8"); style();
    }
    function setMode() {
      var seg = mode === "segments";
      sim.force("x", d3.forceX(function (n) { return seg ? C[n.seg][0] : W / 2; }).strength(seg ? .07 : .03))
        .force("y", d3.forceY(function (n) { return seg ? C[n.seg][1] : H / 2; }).strength(seg ? .07 : .03))
        .force("charge", seg ? null : d3.forceManyBody().strength(-14))
        .force("link", d3.forceLink(links).distance(seg ? 30 : 24).strength(seg ? .05 : .35));
      titles.forEach(function (t) { t.style("display", seg ? null : "none"); });
      bMode.text("layout: " + mode + " \u25b8");
    }
    var c = hoverable(svg.append("g").selectAll("circle").data(nodes).join("circle").attr("r", function (n) { return n.r; }))
      .on("mouseenter.f", function (ev, n) { hov = n.i; style(); }).on("mouseleave.f", function () { hov = null; style(); })
      .on("click.f", function (ev, n) { pin = pin === n.i ? null : n.i; style(); })
      .on("dblclick.f", function (ev, n) { ev.stopPropagation(); n.fx = n.fy = null; n.pinned = false; sim.alphaTarget(0).alpha(.4).restart(); style(); })
      .call(d3.drag().on("start", function (ev, n) { if (!ev.active) sim.alphaTarget(.3).restart(); n.moved = false; })
        .on("drag", function (ev, n) { n.moved = true; n.fx = ev.x; n.fy = ev.y; })
        .on("end", function (ev, n) { if (!ev.active) sim.alphaTarget(0); if (n.moved) n.pinned = true; style(); }));   // a dropped node stays put until double-clicked
    function style() {
      var f = hov !== null ? hov : pin, near = f === null ? null : new Set(adj[f].concat([f]));
      c.attr("fill", fillOf).attr("fill-opacity", function (n) { return near ? (near.has(n.i) ? .95 : .1) : (!sel || sel.has(n.i) ? .85 : .12); })
        .attr("stroke", function (n) { return n.i === f ? "#e38b00" : n.flag < 3 ? "#12302b" : sel && sel.has(n.i) ? "#e38b00" : "#fff"; })
        .attr("stroke-width", function (n) { return n.i === f ? 3 : n.flag < 3 ? 2.6 : sel && sel.has(n.i) ? 2 : 1; })
        .attr("stroke-dasharray", function (n) { return n.pinned ? "3 2" : null; });
      if (L) L.attr("stroke-opacity", function (l) {
        var a = idx(l.source), b = idx(l.target);
        return f !== null ? (a === f || b === f ? 1 : .04) : (!sel || (sel.has(a) && sel.has(b)) ? .6 : .05); })
        .attr("stroke-width", function (l) { var a = idx(l.source), b = idx(l.target); return f !== null && (a === f || b === f) ? 2.2 : l.cross ? 1.2 : .8; });
      if (f !== null) {
        var n = nodes[f], nb = adj[f], other = nb.filter(function (j) { return nodes[j].seg !== n.seg; }).length;
        out.text("#" + (f + 1) + ": " + n.p.sleep + " h, symptoms " + n.p.symptom.toFixed(1) + " \u00b7 " + other + " of " + nb.length + " neighbours in other segments" + (other * 2 >= nb.length ? " (borderline)" : ""));
      } else out.text(Math.round(100 * links.filter(function (l) { return l.cross; }).length / Math.max(links.length, 1)) + "% of links cross segments");
    }
    restyle.push(style);
    var paint = function () {
      L.attr("x1", function (l) { return l.source.x; }).attr("y1", function (l) { return l.source.y; }).attr("x2", function (l) { return l.target.x; }).attr("y2", function (l) { return l.target.y; });
      c.attr("cx", function (n) { return n.x; }).attr("cy", function (n) { return n.y; });
    };
    sim = d3.forceSimulation(nodes).force("c", d3.forceCollide(function (n) { return n.r + 1; })).alphaDecay(.012).on("tick", paint);
    bindLinks(); setMode(); legend();
    if (window.patInstant) { sim.stop(); for (var t = 0; t < 400; t++) sim.tick(); paint(); }   // test hook: skip the animation
  }

  // 6. d3-chord: how screen-time classes connect to sleep bands. The ribbons grow in live. Hover a band or ribbon to isolate it, click to pin
  // that focus, double-click to select those respondents everywhere. The chord recounts for whatever is selected.
  function chord() {
    var svg = card("pat-chord"), cx = W / 2, cy = H / 2 + 6, ro = H * .3, ri = ro - 12, names = m.chord.names, cols = m.chord.cols;
    var frac = 1, pinned = null, hov = null, cur = null;
    var g = svg.append("g").attr("transform", "translate(" + cx + "," + cy + ")");
    var out = svg.append("text").attr("x", M.l).attr("y", M.t + 12).attr("class", "readout").text("hover a band or ribbon");
    svg.append("text").attr("x", M.l).attr("y", M.t + 28).attr("class", "ax").text("click: pin \u00b7 double-click: select those respondents");
    svg.append("text").attr("x", W - M.r - 4).attr("y", H - 8).attr("text-anchor", "end").attr("class", "ax").style("cursor", "pointer").text("\u21bb replay").on("click", form);
    var rib, arcs, ch;
    var isScr = function (i) { return i < 4; };
    function counts() { var mm = names.map(function () { return names.map(function () { return 0; }); }); P.filter(on).forEach(function (p) { mm[p.scr][4 + p.band]++; mm[4 + p.band][p.scr]++; }); return mm; }
    function describe(f) {
      if (!cur) return "";
      if (f.type === "group") {
        var row = cur[f.i], tot = d3.sum(row), parts = row.map(function (v, j) { return v ? Math.round(100 * v / tot) + "% " + names[j] : null; }).filter(Boolean).join(", ");
        return names[f.i] + ": " + tot + " respondents (" + parts + ")";
      }
      var v = cur[f.a][f.b], ta = d3.sum(cur[f.a]), tb = d3.sum(cur[f.b]);
      return names[f.a] + " and " + names[f.b] + ": " + v + " respondents (" + Math.round(100 * v / Math.max(ta, 1)) + "% of " + names[f.a] + ", " + Math.round(100 * v / Math.max(tb, 1)) + "% of " + names[f.b] + ")";
    }
    var focusOfRibbon = function (d) { return { type: "ribbon", a: Math.min(d.source.index, d.target.index), b: Math.max(d.source.index, d.target.index) }; };
    var involves = function (f, a, b) { return f.type === "group" ? a === f.i || b === f.i : (a === f.a && b === f.b) || (a === f.b && b === f.a); };
    function style() {
      var f = hov || pinned;
      rib.attr("fill-opacity", function (d) { return !f ? .65 : involves(f, d.source.index, d.target.index) ? .9 : .07; });
      arcs.attr("opacity", function (d) { return !f ? 1 : f.type === "group" ? (d.index === f.i ? 1 : .3) : (d.index === f.a || d.index === f.b ? 1 : .3); });
      out.text(f ? describe(f) : "hover a band or ribbon");
    }
    function select(f) {
      var keep = f.type === "group" ? function (p) { return isScr(f.i) ? p.scr === f.i : p.band === f.i - 4; } : function (p) { return p.scr === f.a && p.band === f.b - 4; };
      setSel(new Set(P.filter(keep).map(function (p) { return p.i; })), "chord");
    }
    function draw() {
      cur = counts();
      ch = d3.chord().padAngle(.06).sortSubgroups(d3.descending)(cur.map(function (r) { return r.map(function (v) { return v * frac; }); }));
      g.selectAll("*").remove();
      rib = g.append("g").selectAll("path").data(ch).join("path").attr("d", d3.ribbon().radius(ri)).attr("fill", function (d) { return cols[Math.max(d.source.index, d.target.index)]; }).attr("stroke", "#fff")
        .style("cursor", "pointer")
        .on("mouseenter", function (ev, d) { hov = focusOfRibbon(d); style(); }).on("mouseleave", function () { hov = null; style(); })
        .on("click", function (ev, d) { var f = focusOfRibbon(d); pinned = pinned && pinned.type === "ribbon" && pinned.a === f.a && pinned.b === f.b ? null : f; style(); })
        .on("dblclick", function (ev, d) { select(focusOfRibbon(d)); });
      var grp = g.append("g").selectAll("g").data(ch.groups).join("g");
      arcs = grp.append("path").attr("d", d3.arc().innerRadius(ri).outerRadius(ro)).attr("fill", function (d) { return cols[d.index]; }).attr("stroke", "#fff").style("cursor", "pointer")
        .on("mouseenter", function (ev, d) { hov = { type: "group", i: d.index }; style(); }).on("mouseleave", function () { hov = null; style(); })
        .on("click", function (ev, d) { pinned = pinned && pinned.type === "group" && pinned.i === d.index ? null : { type: "group", i: d.index }; style(); })
        .on("dblclick", function (ev, d) { select({ type: "group", i: d.index }); });
      grp.append("text").each(function (d) { d.a = (d.startAngle + d.endAngle) / 2; }).attr("dy", ".35em").attr("pointer-events", "none")
        .attr("transform", function (d) { return "rotate(" + (d.a * 180 / Math.PI - 90) + ") translate(" + (ro + 8) + ") " + (d.a > Math.PI ? "rotate(180)" : ""); })
        .attr("text-anchor", function (d) { return d.a > Math.PI ? "end" : null; }).attr("class", "ax").text(function (d) { return names[d.index]; });
      style();
    }
    function form() {   // live formation: every ribbon grows from nothing to its count
      if (ctimer2) ctimer2.stop(); pinned = null; hov = null;
      if (window.patInstant) { frac = 1; draw(); return; }   // test hook: skip the animation
      frac = 0.001; ctimer2 = d3.timer(function (el) { var u = Math.min(1, el / 1600); frac = Math.max(.001, d3.easeCubicOut(u)); draw(); if (u >= 1) ctimer2.stop(); });
    }
    restyle.push(function () { frac = 1; draw(); });
    form();
  }

  window.patterns = function (msg) {
    m = msg;
    if (!document.getElementById("patterns")) return;
    tip = d3.select("#pat-tip");
    P = m.pts.map(function (p, i) { return Object.assign({ i: i }, p); });
    if (sim) sim.stop(); if (vtimer) vtimer.stop(); if (qtimer) qtimer.stop();
    sel = null; restyle = []; brushes = [];
    if (!P.length) return;
    P.forEach(function (p) { p.px = 0; p.py = 0; });
    contour();   // draws the shared scales first, which sets every p.px / p.py
    qtAll = d3.quadtree().x(function (p) { return p.px; }).y(function (p) { return p.py; }).addAll(P);
    voronoi(); quad(); hulls(); force(); chord(); summary();
    if (brushLink.ids) fromLink(brushLink.ids, "");   // carry a selection across filter changes
  };
  brushLink.on(fromLink);
  if (window.$ && window.Shiny) $(document).on("shiny:connected", function () { Shiny.addCustomMessageHandler("patterns", window.patterns); });
})();
