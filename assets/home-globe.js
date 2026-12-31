/* Homepage globe: shaded-relief Earth (exaggerated raised terrain) with
   decades of warming painted over it: NASA GISTEMP decade-mean surface
   temperature anomalies vs 1951-1980 (assets/gistemp-decades.json), fading
   from the 1950s to the 2020s, then CMIP6 projections to 2080-2099
   (SSP2-4.5, assets/temperature-projection.json), and looping. Visitors can drag the globe.
   Uses globe.gl (MIT) from jsDelivr. If WebGL or the CDN is unavailable,
   the CSS fallback sphere stays visible. */
(function () {
  "use strict";

  var GLOBE_JS = "https://cdn.jsdelivr.net/npm/globe.gl@2.46.2/dist/globe.gl.min.js";
  var TOPOLOGY = "https://cdn.jsdelivr.net/npm/three-globe@2.45.6/example/img/earth-topology.png";

  var RELIEF_EXAGGERATION = 3.2;   /* displacement in globe units (radius = 100) */

  function loadScript(src) {
    return new Promise(function (resolve, reject) {
      var s = document.createElement("script");
      s.src = src; s.async = true;
      s.onload = resolve; s.onerror = reject;
      document.head.appendChild(s);
    });
  }

  function loadImage(src) {
    return new Promise(function (resolve, reject) {
      var img = new Image();
      img.crossOrigin = "anonymous";
      img.onload = function () { resolve(img); };
      img.onerror = reject;
      img.src = src;
    });
  }

  function webglOK() {
    try {
      var c = document.createElement("canvas");
      return !!(window.WebGLRenderingContext && (c.getContext("webgl") || c.getContext("experimental-webgl")));
    } catch (e) { return false; }
  }

  /* visitors whose browser asks for reduced motion get a Play button; remember the choice */
  function played() { try { return localStorage.getItem("hp-globe-play") === "1"; } catch (e) { return false; } }

  function isDark() { return document.body.classList.contains("quarto-dark"); }

  /* Shaded relief from the elevation image (0 = ocean). */
  function reliefTexture(img, dark) {
    var W = 2048, H = 1024;
    var c = document.createElement("canvas");
    c.width = W; c.height = H;
    var ctx = c.getContext("2d");
    ctx.drawImage(img, 0, 0, W, H);
    var src = ctx.getImageData(0, 0, W, H);
    var p = src.data;

    /* elevation 0..1, stretched so lowland relief shows too */
    var z = new Float32Array(W * H);
    for (var i = 0, j = 0; j < z.length; i += 4, j++) z[j] = Math.pow(p[i] / 255, 0.5);

    var out = ctx.createImageData(W, H);
    var o = out.data;
    var az = 315 * Math.PI / 180, alt = 45 * Math.PI / 180;     /* NW light */
    var lx = Math.cos(alt) * Math.sin(az), ly = Math.cos(alt) * Math.cos(az), lz = Math.sin(alt);
    var ZF = 38;                                                 /* vertical factor for shading */
    var sea  = dark ? [30, 36, 44]    : [232, 236, 240];
    var low  = dark ? [150, 140, 124] : [222, 212, 194];         /* lowland tone */
    var high = dark ? [210, 202, 188] : [178, 160, 136];         /* highland tone */

    for (var y = 0; y < H; y++) {
      for (var x = 0; x < W; x++) {
        var k = y * W + x, q = k * 4;
        if (p[q] === 0) { o[q] = sea[0]; o[q + 1] = sea[1]; o[q + 2] = sea[2]; o[q + 3] = 255; continue; }
        var xl = z[y * W + ((x - 1 + W) % W)], xr = z[y * W + ((x + 1) % W)];
        var yu = z[Math.max(0, y - 1) * W + x], yd = z[Math.min(H - 1, y + 1) * W + x];
        var dx = (xr - xl) * ZF, dy = (yd - yu) * ZF;
        var n = Math.sqrt(dx * dx + dy * dy + 1);
        var shade = (-dx * lx + dy * ly + lz) / n;                /* -1..1 */
        shade = Math.max(0, Math.min(1, 0.35 + 0.75 * shade));
        var e = z[k];
        for (var ch = 0; ch < 3; ch++) {
          var base = low[ch] + (high[ch] - low[ch]) * e;
          o[q + ch] = Math.max(0, Math.min(255, base * (0.55 + 0.6 * shade)));
        }
        o[q + 3] = 255;
      }
    }
    ctx.putImageData(out, 0, 0);
    return c;
  }

  function build(el, topoImg) {
    var dark = isDark();
    var reliefCanvas = reliefTexture(topoImg, dark);
    var reduce = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches && !played();

    var globe = Globe({ animateIn: !reduce })(el)
      .backgroundColor("rgba(0,0,0,0)")
      .globeCurvatureResolution(0.6)            /* fine mesh so the raised terrain is smooth */
      .globeImageUrl(reliefCanvas.toDataURL("image/jpeg", 0.92))
      .showAtmosphere(true)
      .atmosphereColor(dark ? "#3a4a5c" : "#c9d6e3")
      .atmosphereAltitude(0.12);

    var mat = globe.globeMaterial();
    mat.shininess = 2;

    /* raise the land: reuse the texture class three.js used for the globe map */
    var tries = 0;
    var wait = setInterval(function () {
      tries++;
      if (mat.map && mat.map.constructor) {
        clearInterval(wait);
        var disp = new mat.map.constructor(topoImg);
        disp.needsUpdate = true;
        mat.displacementMap = disp;
        mat.displacementScale = RELIEF_EXAGGERATION;
        mat.needsUpdate = true;
        var fb = el.parentNode.querySelector(".hp-globe-fallback");
        if (fb) fb.style.display = "none";
        temperature(el, mat, reliefCanvas, reduce, function () { reduce = false; controls.autoRotate = true; });
      } else if (tries > 100) {
        clearInterval(wait);
      }
    }, 100);

    var controls = globe.controls();
    controls.autoRotate = !reduce;
    controls.autoRotateSpeed = 4.2;
    controls.enableZoom = false;

    globe.pointOfView({ lat: 28, lng: 85, altitude: 1.6 }, 0);   /* start over the Himalaya */

    function fit() { globe.width(el.clientWidth).height(el.clientHeight); }
    fit();
    window.addEventListener("resize", fit);

    /* pause rotation while the visitor holds or drags the globe; resume 2.5 s after release */
    var resumeTimer = null;
    el.addEventListener("pointerdown", function () {
      controls.autoRotate = false;
      clearTimeout(resumeTimer);
    });
    ["pointerup", "pointercancel", "pointerleave"].forEach(function (ev) {
      el.addEventListener(ev, function () {
        clearTimeout(resumeTimer);
        if (!reduce) resumeTimer = setTimeout(function () { controls.autoRotate = true; }, 2500);
      });
    });
    el.__globe = globe;   /* handle for debugging in the browser console */
  }

  /* ── Decades of warming: NASA GISTEMP decade-mean anomalies (vs 1951–1980)
     painted over the relief, fading from one decade to the next. ───────── */
  var TEMP_JSON = "assets/gistemp-decades.json";
  var PROJ_JSON = "assets/temperature-projection.json";   /* built by data/cmip6_projection_globe.R */

  /* Crameri "vik" (21 steps), white at 0 °C. The steps are closer together near
     zero so the small changes of the early decades still show; the bar in the
     legend is drawn from the same table, linear in °C. */
  var VIK = [[0,18,96],[2,38,109],[1,57,122],[3,77,135],[17,100,150],[47,124,165],[85,150,183],
    [125,176,201],[166,201,217],[206,223,231],[235,229,224],[235,208,194],[224,184,159],[214,159,126],
    [204,135,95],[194,113,66],[183,89,38],[161,60,11],[134,34,6],[110,16,6],[89,0,7]];
  var VMAX = 8, BAR_MIN = -2, BAR_MAX = 8;
  var STOPS = VIK.map(function (c, i) {      /* anomaly (°C) → colour */
    var t = i / 10 - 1;
    return [(t < 0 ? -1 : 1) * VMAX * Math.pow(Math.abs(t), 1 / 0.6), c];
  });

  function tempColour(v) {
    if (v <= STOPS[0][0]) return STOPS[0][1];
    for (var i = 1; i < STOPS.length; i++) {
      if (v <= STOPS[i][0]) {
        var a = STOPS[i - 1], b = STOPS[i], t = (v - a[0]) / (b[0] - a[0]);
        return [a[1][0] + (b[1][0] - a[1][0]) * t, a[1][1] + (b[1][1] - a[1][1]) * t, a[1][2] + (b[1][2] - a[1][2]) * t];
      }
    }
    return STOPS[STOPS.length - 1][1];
  }

  function tempOverlay(box) {
    var d = document.createElement("div");
    d.className = "hp-temp";
    var grad = [];
    for (var v = BAR_MIN; v <= BAR_MAX; v += 0.25) {
      grad.push("rgb(" + tempColour(v).map(Math.round).join(",") + ") " + ((v - BAR_MIN) / (BAR_MAX - BAR_MIN) * 100) + "%");
    }
    var ticks = [[-2, "−2"], [0, "0"], [2, "+2"], [4, "+4"], [8, "+8 °C"]].map(function (t) {
      return '<span style="left:' + ((t[0] - BAR_MIN) / (BAR_MAX - BAR_MIN) * 100) + '%">' + t[1] + "</span>";
    }).join("");
    d.innerHTML =
      '<div class="hp-temp-kind"></div>' +
      '<div class="hp-temp-dec"></div>' +
      '<div class="hp-temp-bar" style="background:linear-gradient(90deg,' + grad.join(",") + ')"></div>' +
      '<div class="hp-temp-ticks">' + ticks + '</div>' +
      '<div class="hp-temp-src"></div>';
    box.appendChild(d);
    var q = function (c) { return d.querySelector(c); };
    return function (step) {
      if (d.__step === step) return;
      d.__step = step;
      q(".hp-temp-kind").textContent = step.projected ? "Projected" : "Observed";
      q(".hp-temp-dec").textContent = step.label;
      q(".hp-temp-src").textContent = "Surface temperature vs 1951–1980 · " +
        (step.projected ? "CMIP6 model median, moderate emissions (SSP2‑4.5)" : "NASA GISTEMP");
      d.classList.toggle("is-projected", step.projected);
    };
  }

  function temperature(el, mat, reliefCanvas, reduce, spin) {
    var json = function (r) { if (!r.ok) throw new Error(r.status); return r.json(); };
    Promise.all([
      fetch(TEMP_JSON).then(json),
      fetch(PROJ_JSON).then(json).catch(function () { return null; })   /* without it: observations only */
    ]).then(function (R) {
      var T = R[0], P = R[1];
      var nx = T.nx, ny = T.ny, N = nx * ny;
      var W = reliefCanvas.width, H = reliefCanvas.height;

      var frame = document.createElement("canvas");
      frame.width = W; frame.height = H;
      var fctx = frame.getContext("2d");
      var cell = document.createElement("canvas");
      cell.width = nx; cell.height = ny;
      var cctx = cell.getContext("2d");
      var img = cctx.createImageData(nx, ny);

      var setLabel = tempOverlay(el.parentNode);
      var steps = T.decades.map(function (n, i) {
        return { label: n === "2020s" && T.last_year ? "2020s (to " + T.last_year + ")" : n, data: T.data[i], projected: false };
      });
      var lastObserved = steps.length - 1;
      if (P && P.nx === nx && P.ny === ny) P.periods.forEach(function (n, i) {
        steps.push({ label: n.replace("-", "–"), data: P.data[i], projected: true });
      });
      var last = steps.length - 1;

      function paint(k, f) {                 /* decade k blended toward k+1 by f */
        var A = steps[k].data, B = steps[Math.min(k + 1, last)].data;
        for (var i = 0; i < N; i++) {
          var a = A[i], b = B[i], v;
          if (a === -9999 && b === -9999) { img.data[i * 4 + 3] = 0; continue; }
          if (a === -9999) v = b / 10; else if (b === -9999) v = a / 10;
          else v = (a + (b - a) * f) / 10;
          var c = tempColour(v);
          img.data[i * 4] = c[0]; img.data[i * 4 + 1] = c[1]; img.data[i * 4 + 2] = c[2];
          img.data[i * 4 + 3] = Math.round(255 * (0.3 + 0.5 * Math.min(1, Math.abs(v) / 2)));
        }
        cctx.putImageData(img, 0, 0);
        fctx.globalAlpha = 1;
        fctx.drawImage(reliefCanvas, 0, 0);
        fctx.imageSmoothingEnabled = true;
        fctx.globalAlpha = 0.8;
        fctx.drawImage(cell, 0, 0, W, H);
        mat.map.image = frame;
        mat.map.needsUpdate = true;
        setLabel(steps[f < 0.5 ? k : Math.min(k + 1, last)]);
      }

      if (reduce) {                          /* reduced motion: no spin, no fade, one calm step every 2.2 s */
        var r = lastObserved;
        paint(r, 0);
        var calm = setInterval(function () { if (!document.hidden) { r = r === last ? 0 : r + 1; paint(r, 0); } }, 2200);
        var play = document.createElement("button");
        play.type = "button";
        play.className = "hp-globe-play";
        play.textContent = "▶ Play";
        play.setAttribute("aria-label", "Play the globe animation");
        play.addEventListener("click", function () {
          try { localStorage.setItem("hp-globe-play", "1"); } catch (e) { /* plays for this visit only */ }
          clearInterval(calm);
          play.remove();
          spin();
          loop();
        });
        el.parentNode.appendChild(play);
        return;
      }
      loop();

      function loop() {

      var HOLD = 420, FADE = 340, HOLD_PROJECTED = 850, END_HOLD = 1400;
      var k = 0, phase = "hold", t0 = performance.now(), lastPaint = 0;
      paint(0, 0);
      function tick(now) {
        if (!document.hidden) {
          var dt = now - t0;
          if (phase === "hold" && dt > (k === last ? END_HOLD : steps[k].projected ? HOLD_PROJECTED : HOLD)) {
            phase = "fade"; t0 = now; dt = 0;
          }
          if (phase === "fade") {
            var f = Math.min(1, dt / FADE);
            if (now - lastPaint > 60 || f === 1) {
              lastPaint = now;
              if (k === last) paint(0, 0);   /* loop back to the 1950s */
              else paint(k, f);
            }
            if (f === 1 || k === last) {
              k = (k === last) ? 0 : k + 1;
              phase = "hold"; t0 = now;
              paint(k, 0);
            }
          }
        }
        requestAnimationFrame(tick);
      }
      requestAnimationFrame(tick);
      }
    }).catch(function () { /* keep the plain relief globe */ });
  }

  function start() {
    var el = document.getElementById("hp-globe");
    if (!el || !webglOK()) return;
    Promise.all([loadScript(GLOBE_JS), loadImage(TOPOLOGY)])
      .then(function (r) { build(el, r[1]); })
      .catch(function () { /* fallback sphere stays */ });
  }

  if (document.readyState === "complete") start();
  else window.addEventListener("load", start);
})();
