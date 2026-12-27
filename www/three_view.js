// three.js charts. R decides what every dot, bar, box, line and label is (position, colour, text, hover text) and sends it
// with Shiny.sendCustomMessage("chart3", {id, payload}); this file only draws it: drag to orbit, scroll to zoom, hover for details.
// Scene3(hostId) is one chart. A chart only holds a WebGL context while it is visible, so hidden tabs cost nothing.
(function () {
  function label(text, size, color) {   // "\n" starts a new line, so long category names can be wrapped
    var lines = String(text).split("\n"), c = document.createElement("canvas"), g = c.getContext("2d"), px = 56, lh = px + 16, f = "600 " + px + "px system-ui, sans-serif";
    g.font = f; c.width = Math.ceil(Math.max.apply(null, lines.map(function (l) { return g.measureText(l).width; }))) + 8; c.height = lh * lines.length;
    g.font = f; g.fillStyle = color || "#12302b"; g.textBaseline = "middle"; g.textAlign = "center";
    lines.forEach(function (l, i) { g.fillText(l, c.width / 2, lh * (i + .5)); });
    var s = new THREE.Sprite(new THREE.SpriteMaterial({ map: new THREE.CanvasTexture(c), depthTest: false }));
    s.scale.set(size * c.width / lh, size * lines.length, 1);
    return s;
  }
  var live = 0;
  var fmt = function (v) { return String(Math.round(v * 100) / 100); };

  window.Scene3 = function (hostId, opts) {
    opts = opts || {};
    var host = document.getElementById(hostId); if (!host) return null;
    var renderer = null, controls = null, scene = null, camera = new THREE.PerspectiveCamera(40, 1, 0.1, 200), tgt = new THREE.Vector3();
    var data = null, hits = [], all = [], hovered = null, SY = 1, onScreen = !window.IntersectionObserver;   // wait for the first visibility report so a long page does not open every context at once
    var sel = null, brushOn = false, quiet = false, svgO, brushG, brushB, btn, sum = opts.sumId ? document.getElementById(opts.sumId) : null;
    var ray = new THREE.Raycaster(), mouse = new THREE.Vector2();
    var tip = document.createElement("div"); tip.className = "tip3d"; tip.style.display = "none"; host.appendChild(tip);

    if (opts.linked) {   // d3 brush layer + button, shared selection with the Patterns tab
      svgO = d3.select(host).append("svg").style("position", "absolute").style("inset", 0).style("width", "100%").style("height", "100%").style("pointer-events", "none");
      brushB = d3.brush().on("brush end", onBrush);
      brushG = svgO.append("g").call(brushB);
      brushG.select(".selection").attr("fill", "#e38b00").attr("fill-opacity", .12).attr("stroke", "#e38b00").attr("stroke-width", 1.5);
      btn = document.createElement("button"); btn.className = "brush3d"; btn.textContent = "Brush: off"; btn.onclick = function () { setBrush(!brushOn); }; host.appendChild(btn);
    }

    function ensure() {   // create the WebGL context when the chart is visible
      if (renderer || !host.clientWidth || live >= 12) return;   // browsers cap WebGL contexts at about 16
      live++;
      renderer = new THREE.WebGLRenderer({ antialias: true, alpha: true });
      renderer.setPixelRatio(window.devicePixelRatio);
      host.insertBefore(renderer.domElement, host.firstChild);
      controls = new THREE.OrbitControls(camera, renderer.domElement);
      controls.enableDamping = true; controls.target.copy(tgt); controls.enabled = !brushOn;
      renderer.domElement.addEventListener("mousemove", onMove);
      renderer.domElement.addEventListener("mouseleave", function () { setHover(null); });
      var down = null;   // a click (not a drag) on a shape that carries a "pick" value reports it to Shiny, e.g. to set a dial
      renderer.domElement.addEventListener("mousedown", function (e) { down = [e.clientX, e.clientY]; });
      renderer.domElement.addEventListener("click", function (e) {
        if (!down || Math.hypot(e.clientX - down[0], e.clientY - down[1]) > 4 || !window.Shiny) return;
        var r = renderer.domElement.getBoundingClientRect(); mouse.set(((e.clientX - r.left) / r.width) * 2 - 1, -((e.clientY - r.top) / r.height) * 2 + 1);
        ray.setFromCamera(mouse, camera); var h = ray.intersectObjects(hits)[0];
        if (h && h.object.userData.item.pick !== undefined) Shiny.setInputValue(hostId + "_pick", h.object.userData.item.pick, { priority: "event" });
      });
    }
    function dispose() {
      if (!renderer) return;
      live--; controls.dispose(); renderer.dispose(); renderer.forceContextLoss();
      if (renderer.domElement.parentNode) renderer.domElement.parentNode.removeChild(renderer.domElement);
      renderer = controls = null;
    }
    function resize() {
      var w = host.clientWidth, h = host.clientHeight;
      if (!w || !h || !onScreen) { dispose(); return; }
      ensure();
      renderer.setSize(w, h); camera.aspect = w / h; camera.updateProjectionMatrix();
      if (brushB) { brushB.extent([[0, 0], [w, h]]); brushG.call(brushB); }
    }
    new ResizeObserver(resize).observe(host);
    if (window.IntersectionObserver) new IntersectionObserver(function (es) { onScreen = es[es.length - 1].isIntersecting; resize(); }).observe(host);   // long pages: draw only what is in view
    (function loop() { requestAnimationFrame(loop); if (renderer && scene) { controls.update(); renderer.render(scene, camera); } })();

    function put(obj, x, y, z) { obj.position.set(x, y, z); scene.add(obj); return obj; }
    function bar(x, y, z, w, h, d, col, opacity) {
      return put(new THREE.Mesh(new THREE.BoxGeometry(w, h, d), new THREE.MeshStandardMaterial({ color: col, roughness: .45, metalness: .05, transparent: opacity < 1, opacity: opacity })), x, y, z);
    }
    function whisker(x, y0, y1, z, col) {   // thin vertical rod with end caps
      var len = Math.max(y1 - y0, .001);
      put(new THREE.Mesh(new THREE.CylinderGeometry(.028, .028, len, 8), new THREE.MeshStandardMaterial({ color: col || 0x12302b })), x, (y0 + y1) / 2, z);
      [y0, y1].forEach(function (y) { put(new THREE.Mesh(new THREE.BoxGeometry(.22, .03, .03), new THREE.MeshStandardMaterial({ color: col || 0x12302b })), x, y, z); });
    }

    function build() {
      scene = new THREE.Scene();
      scene.add(new THREE.AmbientLight(0xffffff, .8));
      var sun = new THREE.DirectionalLight(0xffffff, .6); sun.position.set(5, 10, 6); scene.add(sun);
      hits = []; all = []; hovered = null; tip.style.display = "none"; sel = null;
      if (btn) { setBrush(false); summary(); }
      host.dataset.msg = (!data || data.mode === "none") ? (data ? data.msg : "") : "";
      if (!data || data.mode === "none") { scene = null; return; }
      if (data.mode === "donut") { buildDonut(); return; }

      var nx = data.xlab.length, nz = data.zlab.length, side = Math.max(nx, nz) + 1;
      var zs = data.zs || 1, D = (nz + 1) * zs;   // zs spreads the rows apart so neighbouring rows do not collide
      var ymin = data.neg ? -data.ymax : 0;
      SY = 5 / data.ymax;
      var floor = new THREE.Mesh(new THREE.PlaneGeometry(nx + 1, D), new THREE.MeshBasicMaterial({ color: 0xe8f3f0, side: THREE.DoubleSide, transparent: !!data.neg, opacity: data.neg ? .5 : 1, depthWrite: !data.neg }));
      floor.rotation.x = -Math.PI / 2; put(floor, (nx + 1) / 2, 0, D / 2);
      put(new THREE.GridHelper(side, side, 0xb8cfc9, 0xd9e6e2), side / 2, 0.002, side / 2);
      var multi = data.xlab.some(function (t) { return String(t).indexOf("\n") >= 0; }), lsx = multi ? .2 : nx > 6 ? .26 : .32, lsz = nz > 6 ? .22 : .3;   // smaller labels when many categories share an axis
      data.xlab.forEach(function (t, i) { if (t !== "") put(label(t, lsx), i + 1, 0.05, D); });
      var zw = 0;   // z labels grow leftwards from the floor edge; the axis title goes beyond the widest one
      data.zlab.forEach(function (t, i) { if (t === "") return; var s = label(t, lsz); s.center.set(1, .5); put(s, -0.3, 0.05, (i + 1) * zs); zw = Math.max(zw, s.scale.x); });
      for (var v = ymin; v <= data.ymax + 1e-9; v += data.ystep) {
        if (v !== 0 && (data.cells || []).some(function (c) { return Math.abs(c.h - v) * SY < .45; })) continue;   // a bar count sits here; skip the tick instead of printing over it
        var yt = label(fmt(v), .3, "#4d6560"); yt.center.set(1, .5); put(yt, -0.7, v * SY, 0.2); }   // right-aligned, left of the first column
      if (data.xtitle) put(label(data.xtitle, .4, "#007a63"), (nx + 1) / 2, 0.05, D + (multi ? 2.4 : 1.5));
      if (data.ztitle) { var zt = label(data.ztitle, .36, "#007a63"); zt.center.set(1, .5); put(zt, -0.3 - zw - .3, 0.05, D / 2); }
      var yl = label(data.ytitle, .38, "#007a63"); yl.center.set(1, .5); put(yl, -0.7, data.ymax * SY + .5, 0.2);

      (data.planes || []).forEach(function (p) {   // horizontal reference plane, e.g. the 7 h line
        var pl = new THREE.Mesh(new THREE.PlaneGeometry(nx + 1, D), new THREE.MeshBasicMaterial({ color: p.col, transparent: true, opacity: .16, side: THREE.DoubleSide, depthWrite: false }));
        pl.rotation.x = -Math.PI / 2; put(pl, (nx + 1) / 2, p.y * SY, D / 2);
        put(new THREE.LineSegments(new THREE.EdgesGeometry(new THREE.PlaneGeometry(nx + 1, D)), new THREE.LineBasicMaterial({ color: p.col })), (nx + 1) / 2, p.y * SY, D / 2).rotation.x = -Math.PI / 2;
        var t = label(p.lab, .3, p.col); t.center.set(0, .5); put(t, nx + 1.1, p.y * SY, D * .5);
      });
      (data.markers || []).forEach(function (mk) {   // vertical reference plane, e.g. mean and median
        var zc = mk.row ? mk.row * zs : D / 2, zw = mk.row ? zs * 1.2 : D;   // a marker can be limited to one row of the chart
        var pl = new THREE.Mesh(new THREE.PlaneGeometry(zw, data.ymax * SY), new THREE.MeshBasicMaterial({ color: mk.col, transparent: true, opacity: .2, side: THREE.DoubleSide, depthWrite: false }));
        pl.rotation.y = Math.PI / 2; put(pl, mk.x, data.ymax * SY / 2, zc);
        var ln = put(new THREE.LineSegments(new THREE.EdgesGeometry(new THREE.PlaneGeometry(zw, data.ymax * SY)), new THREE.LineBasicMaterial({ color: mk.col })), mk.x, data.ymax * SY / 2, zc);
        ln.rotation.y = Math.PI / 2;
        put(label(mk.lab, .32, mk.col), mk.x, data.ymax * SY + .35 + (mk.dy || 0), zc);
      });

      if (data.grid) buildTerrain(data.grid);
      if (data.ribbons) buildRibbons(data.ribbons, zs);
      if (data.stack) buildStack(data.stack, zs);
      (data.pts || []).forEach(function (p) {
        var geo = p.sh === "octa" ? new THREE.OctahedronGeometry(p.s * 1.5) : new THREE.SphereGeometry(p.s, 14, 10);
        var m = new THREE.Mesh(geo, new THREE.MeshStandardMaterial({ color: p.col, roughness: .4, transparent: p.a < 1, opacity: p.a }));
        put(m, p.x, p.y * SY, p.z * (p.zraw ? 1 : zs)); m.userData = { tip: p.tip, item: p, a: p.a }; all.push(m);
        if (p.a >= .3) hits.push(m);
      });
      (data.cells || []).forEach(function (c) {
        var h = Math.max(Math.abs(c.h) * SY, .02), sg = c.h < 0 ? -1 : 1, w = c.w || .7;   // negative values hang below the floor
        var m = bar(c.x, sg * h / 2, c.z * zs, w, h, c.d || .7, c.col, 1);
        m.userData = { tip: c.tip, item: c, a: 1 }; hits.push(m); all.push(m);
        if (c.err) whisker(c.x, c.err[0] * SY, c.err[1] * SY, c.z * zs + (c.d || .7) / 2 + .02);
        if (c.lab) put(label(c.lab, .28), c.x, sg * (Math.max(h, c.err ? c.err[1] * SY : 0) + .4), c.z * zs);
      });
      (data.boxes || []).forEach(function (b) {   // box = middle 50%, white slab = median, rods = whiskers, white diamond = mean
        var w = b.w || .6, y1 = b.q[1] * SY, y3 = b.q[3] * SY, h = Math.max(y3 - y1, .04), z = b.z * zs;
        var m = bar(b.x, (y1 + y3) / 2, z, w, h, w, b.col, .88);
        m.userData = { tip: b.tip, item: b, a: .88 }; hits.push(m); all.push(m);
        put(new THREE.Mesh(new THREE.BoxGeometry(w + .05, .06, w + .05), new THREE.MeshBasicMaterial({ color: 0xffffff })), b.x, b.q[2] * SY, z);
        whisker(b.x, b.q[0] * SY, y1, z); whisker(b.x, y3, b.q[4] * SY, z);
        put(new THREE.Mesh(new THREE.OctahedronGeometry(.11), new THREE.MeshStandardMaterial({ color: 0xffffff, emissive: 0x555555 })), b.x, b.mean * SY, z + w / 2 + .06);
      });
      (data.bands || []).forEach(function (b) {   // translucent band along x, e.g. a confidence band
        var sh = new THREE.Shape(), n = b.x.length, i;
        sh.moveTo(b.x[0], b.lo[0] * SY); for (i = 0; i < n; i++) sh.lineTo(b.x[i], b.hi[i] * SY); for (i = n - 1; i >= 0; i--) sh.lineTo(b.x[i], b.lo[i] * SY); sh.closePath();
        var m = new THREE.Mesh(new THREE.ExtrudeGeometry(sh, { depth: .25, bevelEnabled: false }), new THREE.MeshStandardMaterial({ color: b.col, transparent: true, opacity: .28, roughness: .6 }));
        put(m, 0, 0, b.z * zs - .12);
      });
      (data.lines || []).forEach(function (l) {
        var pts = l.pts.map(function (p) { return new THREE.Vector3(p[0], p[1] * SY, p[2] * zs); });
        put(new THREE.Mesh(new THREE.TubeGeometry(new THREE.CatmullRomCurve3(pts), 48, l.w || .05, 8, false), new THREE.MeshStandardMaterial({ color: l.col, roughness: .3, metalness: .1 })), 0, 0, 0);
      });

      var cx = (nx + 1) / 2, cz = D / 2, dist = (Math.max(nx, nz) * 1.2 + 5) * (data.zoom || 1);   // front-right, looking down a little
      if (data.link && window.brushLink && brushLink.ids) fromLink(brushLink.ids, "");   // keep a selection made elsewhere (or in the previous view)
      camera.position.set(cx + dist * (data.camx || .45), dist * (data.camy || .5), cz + dist * .95);
      tgt.set(cx, data.ty === undefined ? 2.3 : data.ty, cz); if (controls) { controls.target.copy(tgt); controls.update(); }
      resize();
    }

    function buildTerrain(G) {   // shaded density surface; R sends vertex positions and colours
      var pos = [], col = [], idx = [], i, k, c = new THREE.Color();
      for (i = 0; i < G.nx; i++) for (var jj = 0; jj < G.nz; jj++) { k = i * G.nz + jj; pos.push(G.x[i], G.y[k] * SY, G.z[jj]); c.set(G.col[k]); col.push(c.r, c.g, c.b); }
      for (i = 0; i < G.nx - 1; i++) for (jj = 0; jj < G.nz - 1; jj++) { var a = i * G.nz + jj, b = a + G.nz; idx.push(a, a + 1, b, b, a + 1, b + 1); }
      var geo = new THREE.BufferGeometry();
      geo.setAttribute("position", new THREE.Float32BufferAttribute(pos, 3)); geo.setAttribute("color", new THREE.Float32BufferAttribute(col, 3));
      geo.setIndex(idx); geo.computeVertexNormals();
      scene.add(new THREE.Mesh(geo, new THREE.MeshStandardMaterial({ vertexColors: true, side: THREE.DoubleSide, roughness: .5, metalness: .05 })));
      scene.add(new THREE.LineSegments(new THREE.WireframeGeometry(geo), new THREE.LineBasicMaterial({ color: 0xffffff, transparent: true, opacity: .12 })));
    }

    function buildRibbons(R, zs) {   // one extruded area ribbon per group
      R.forEach(function (r, k) {
        if (!r.n || r.y.every(function (v) { return v === 0; })) return;
        if (r.style === "line") {   // a thin tube instead of a filled ribbon, for reference shapes that should not crowd the rest
          var lp = r.x.map(function (x, i) { return new THREE.Vector3(x, r.y[i] * SY, (k + 1) * zs); });
          var tm = put(new THREE.Mesh(new THREE.TubeGeometry(new THREE.CatmullRomCurve3(lp), 80, .07, 8, false), new THREE.MeshStandardMaterial({ color: r.col, roughness: .35 })), 0, 0, 0);
          tm.userData = { tip: r.tip, item: r, a: 1 }; hits.push(tm); all.push(tm); return;
        }
        var sh = new THREE.Shape(); sh.moveTo(r.x[0], 0);
        r.x.forEach(function (x, i) { sh.lineTo(x, r.y[i] * SY); }); sh.lineTo(r.x[r.x.length - 1], 0); sh.closePath();
        var m = new THREE.Mesh(new THREE.ExtrudeGeometry(sh, { depth: .8, bevelEnabled: true, bevelSize: .03, bevelThickness: .04, bevelSegments: 2 }),
                               new THREE.MeshStandardMaterial({ color: r.col, roughness: .4, metalness: .05, transparent: true, opacity: .92 }));
        put(m, 0, 0, (k + 1) * zs - .4); m.userData = { tip: r.tip, item: r, a: .92 }; hits.push(m); all.push(m);
      });
    }

    function buildStack(S, zs) {   // layers between a lower and an upper curve, so the layers add up to the whole
      S.layers.forEach(function (L) {
        var sh = new THREE.Shape(), n = S.x.length, i;
        sh.moveTo(S.x[0], L.lo[0] * SY);
        for (i = 0; i < n; i++) sh.lineTo(S.x[i], L.hi[i] * SY);
        for (i = n - 1; i >= 0; i--) sh.lineTo(S.x[i], L.lo[i] * SY);
        sh.closePath();
        var m = new THREE.Mesh(new THREE.ExtrudeGeometry(sh, { depth: 1.3, bevelEnabled: true, bevelSize: .02, bevelThickness: .04, bevelSegments: 2 }),
                               new THREE.MeshStandardMaterial({ color: L.col, roughness: .4, metalness: .05, transparent: true, opacity: .94 }));
        put(m, 0, 0, zs - .65); m.userData = { tip: L.tip, item: L, a: .94 }; hits.push(m); all.push(m);
      });
    }

    function buildDonut() {   // extruded ring sectors: angle = share, height = value
      var Ro = 3, Ri = data.inner === undefined ? 1.5 : data.inner, a0 = Math.PI / 2, tot = 0;
      var disc = new THREE.Mesh(new THREE.CircleGeometry(4.6, 64), new THREE.MeshBasicMaterial({ color: 0xe8f3f0 }));
      disc.rotation.x = -Math.PI / 2; put(disc, 0, -0.01, 0);
      data.slices.forEach(function (s) {
        var a1 = a0 + Math.max(s.share, 0.0001) * Math.PI * 2, h = Math.max(s.h * (data.hscale || .8), .05);
        var sh = new THREE.Shape();
        if (Ri > 0) { sh.absarc(0, 0, Ro, a0, a1, false); sh.absarc(0, 0, Ri, a1, a0, true); } else { sh.moveTo(0, 0); sh.absarc(0, 0, Ro, a0, a1, false); sh.lineTo(0, 0); }
        sh.closePath();
        var m = new THREE.Mesh(new THREE.ExtrudeGeometry(sh, { depth: h, bevelEnabled: true, bevelSize: .05, bevelThickness: .05, bevelSegments: 2, curveSegments: 40 }),
                               new THREE.MeshStandardMaterial({ color: s.col, roughness: .45, metalness: .05 }));
        m.rotation.x = -Math.PI / 2; m.userData = { tip: s.tip, item: s, a: 1 }; scene.add(m); hits.push(m); all.push(m);
        var am = (a0 + a1) / 2; put(label(Math.round(s.share * 100) + "%", .45, "#12302b"), Math.cos(am) * (Ro + .9), h + .3, -Math.sin(am) * (Ro + .9));
        a0 = a1; tot += s.n;
      });
      if (Ri > 0) put(label(tot + " respondents", .4, "#007a63"), 0, .5, 0);
      camera.position.set(0, 9.5, 12.5); tgt.set(0, 0.6, 0); if (controls) { controls.target.copy(tgt); controls.update(); } resize();
    }

    // d3-brush over the canvas: switch Brush on, drag a box; every dot or bar whose projected position is inside is selected.
    function setBrush(on) {
      brushOn = on; if (controls) controls.enabled = !on;
      svgO.style("pointer-events", on ? "all" : "none"); btn.textContent = on ? "Brush: on (click to turn off)" : "Brush: off";
      if (!on) { quiet = true; brushG.call(brushB.move, null); quiet = false; }
    }
    function onBrush(ev) {
      if (quiet) return;
      if (!ev.selection) { if (ev.type === "end") applySel(null, true); return; }
      var s = ev.selection, w = host.clientWidth, h = host.clientHeight, v = new THREE.Vector3(), set = new Set();
      hits.forEach(function (m) {
        v.copy(m.position).project(camera);
        var x = (v.x + 1) / 2 * w, y = (1 - v.y) / 2 * h;
        if (x >= s[0][0] && x <= s[1][0] && y >= s[0][1] && y <= s[1][1]) set.add(m);
      });
      applySel(set, true);
    }
    var itemIds = function (it) { return it.ids || (it.id !== undefined ? [it.id] : []); };   // a dot is one respondent, a histogram bin holds several
    var selIds = null;
    function applySel(set, publish, ids) {
      var binned = hits.some(function (m) { return m.userData.item.ids; });
      if (set && ids === undefined) { ids = new Set(); set.forEach(function (m) { itemIds(m.userData.item).forEach(function (id) { ids.add(id); }); }); }
      if (set && binned) {   // light up every bin that holds any selected respondent, shaded by how many of its respondents are selected
        set = new Set(hits.filter(function (m) { return itemIds(m.userData.item).some(function (id) { return ids.has(id); }); }));
        hits.forEach(function (m) { var l = itemIds(m.userData.item); m.userData.frac = l.length ? l.filter(function (id) { return ids.has(id); }).length / l.length : 1; });
      } else hits.forEach(function (m) { m.userData.frac = 1; });
      sel = set; selIds = set ? ids : null;
      all.forEach(function (m) {
        var on = !sel || sel.has(m), mat = m.material;
        mat.transparent = true; mat.opacity = on ? (m.userData.a || 1) * (binned && sel ? .3 + .7 * (m.userData.frac === undefined ? 1 : m.userData.frac) : 1) : .08;
        mat.emissive && mat.emissive.set(sel && on ? 0x333333 : 0x000000);
      });
      summary();
      if (publish && data.link) brushLink.set(sel ? ids : null, hostId);
    }
    function fromLink(ids, from) {
      if (!opts.linked || from === hostId || !scene || !data || !data.link) return;
      var set = ids ? new Set(hits.filter(function (m) { return itemIds(m.userData.item).some(function (id) { return ids.has(id); }); })) : null;
      quiet = true; brushG.call(brushB.move, null); quiet = false;
      applySel(set && set.size ? set : null, false, ids);
    }
    function summary() {
      if (!sum) return;
      if (!sel) { sum.innerHTML = "Turn <b>Brush</b> on and drag a box over the scene to select dots or bars."; return; }
      var it = Array.from(sel).map(function (m) { return m.userData.item; });
      if (!it.length) { sum.innerHTML = "Nothing inside that box."; return; }
      if (it[0].ids && data.sleepById) {   // histogram bins: the selected respondents themselves
        var sl = Array.from(selIds).map(function (id) { return data.sleepById[id]; }).filter(function (v) { return v !== undefined; }), n = selIds.size;
        sum.innerHTML = "<b>" + n + (n === 1 ? " respondent" : " respondents") + " selected</b> across " + it.length + (it.length === 1 ? " bin: " : " bins: ") + Math.round(100 * sl.filter(function (v) { return v < 7; }).length / Math.max(sl.length, 1)) + "% sleep under 7 h, mean sleep " + (sl.reduce(function (a, v) { return a + v; }, 0) / Math.max(sl.length, 1)).toFixed(1) + " h. Bars are shaded by how many of their respondents are selected.";
      } else if (it[0].sleep !== undefined) {
        var n2 = it.length, mean = it.reduce(function (a, p) { return a + p.sleep; }, 0) / n2, short = it.filter(function (p) { return p.sleep < 7; }).length;
        var mix = (data.segnames || []).map(function (nm, k) { var c = it.filter(function (p) { return p.seg === k; }).length; return c ? c + " " + nm.toLowerCase() : null; }).filter(Boolean).join(", ");
        sum.innerHTML = "<b>" + n2 + " respondents selected:</b> " + Math.round(100 * short / n2) + "% sleep under 7 h, mean sleep " + mean.toFixed(1) + " h" + (mix ? ". By segment: " + mix + "." : ".");
      } else sum.innerHTML = "<b>" + it.length + " bars selected</b> covering " + it.reduce(function (a, c) { return a + (c.n || 0); }, 0) + " respondents.";
    }

    function setHover(m, ev) {
      if (hovered && hovered !== m) hovered.scale.setScalar(1);
      hovered = m;
      if (!m) { tip.style.display = "none"; return; }
      m.scale.setScalar(m.geometry.type === "SphereGeometry" || m.geometry.type === "OctahedronGeometry" ? 1.5 : 1.04);
      tip.innerHTML = m.userData.tip; tip.style.display = "block";
      var r = host.getBoundingClientRect();
      tip.style.left = Math.min(ev.clientX - r.left + 14, r.width - 200) + "px"; tip.style.top = (ev.clientY - r.top + 14) + "px";
    }
    function onMove(ev) {
      var r = renderer.domElement.getBoundingClientRect();
      mouse.set(((ev.clientX - r.left) / r.width) * 2 - 1, -((ev.clientY - r.top) / r.height) * 2 + 1);
      ray.setFromCamera(mouse, camera);
      var h = ray.intersectObjects(hits)[0];
      setHover(h ? h.object : null, ev);
    }

    if (opts.linked && window.brushLink) brushLink.on(fromLink);
    return { draw: function (m) { data = m; build(); } };
  };

  var charts = {};
  window.chart3 = function (id, payload) {
    var lk = { three3d: "sum3d", "c3-skew": "sum-skew" };   // charts that share the brush selection with the other tabs
    if (!charts[id]) charts[id] = Scene3(id, { linked: id in lk, sumId: lk[id] || null });
    if (charts[id]) charts[id].draw(payload);
  };
  window.scene3 = function (m) { window.chart3("three3d", m); };
  if (window.$ && window.Shiny) $(document).on("shiny:connected", function () {
    Shiny.addCustomMessageHandler("scene3", window.scene3);
    Shiny.addCustomMessageHandler("chart3", function (m) { window.chart3(m.id, m.payload); });
  });
})();
