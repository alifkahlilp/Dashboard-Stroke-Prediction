/* =============================================================================
   Analisis Risiko Stroke — interaksi
   Navigasi halaman, filter, kontrol kustom, bidang titik pasien (canvas),
   angka menghitung naik, penggaris risiko, dan laci Tanya AI.
   GSAP dipakai bila tersedia; semua animasi mati bila pengguna memilih reduce motion.
   ============================================================================= */
(function () {
  "use strict";
  const RM = window.matchMedia("(prefers-reduced-motion: reduce)").matches;
  const $ = (s, r = document) => r.querySelector(s);
  const $$ = (s, r = document) => Array.from(r.querySelectorAll(s));
  const G = () => (!RM && window.gsap) ? window.gsap : null;
  const cssv = (n) => getComputedStyle(document.documentElement).getPropertyValue(n).trim();
  const fmtN = (v, d = 0) => Number(v).toLocaleString("id-ID", { minimumFractionDigits: d, maximumFractionDigits: d });
  const clamp = (v, a, b) => Math.max(a, Math.min(b, v));
  const decOf = (step) => { const s = String(step); return s.includes(".") ? s.split(".")[1].length : 0; };

  // ---------- jembatan ke Shiny ----------
  let connected = false; const queue = [];
  function send(id, value, event) {
    if (connected && window.Shiny && Shiny.setInputValue) Shiny.setInputValue(id, value, event ? { priority: "event" } : undefined);
    else queue.push([id, value, event]);
  }
  function onMsg(name, fn) {
    const reg = () => Shiny.addCustomMessageHandler(name, fn);
    if (window.Shiny && Shiny.addCustomMessageHandler) reg(); else document.addEventListener("DOMContentLoaded", reg);
  }

  // ---------- tema ----------
  const root = document.documentElement;
  if (!root.dataset.theme) root.dataset.theme = window.matchMedia("(prefers-color-scheme: dark)").matches ? "dark" : "light";
  function setTheme(t) {
    root.dataset.theme = t;
    try { localStorage.setItem("theme", t); } catch (e) { /* abaikan */ }
    send("theme", t); dots.recolor(); risk.redraw();
  }

  // ---------- kontrol segmen ----------
  function segSet(el, v, notify = true) {
    el.dataset.value = v;
    $$(".seg-b", el).forEach((b) => { const on = b.dataset.v === v; b.classList.toggle("on", on); b.setAttribute("aria-checked", on); });
    if (el.id === "dot_sort") dots.sort(v);
    if (notify) send(el.id, v);
  }

  // ---------- slider tunggal ----------
  function rangeFill(inp) { inp.style.setProperty("--p", ((inp.value - inp.min) / (inp.max - inp.min)) * 100 + "%"); }
  function rangeLabel(inp) {
    const lab = document.querySelector('.rv[data-for="' + inp.id + '"]');
    if (lab) lab.textContent = fmtN(inp.value, decOf(inp.step));
    rangeFill(inp);
  }
  const rafSend = {};
  function rangeSend(inp) {
    if (rafSend[inp.id]) return;
    rafSend[inp.id] = requestAnimationFrame(() => { rafSend[inp.id] = 0; send(inp.id, Number(inp.value)); });
  }

  // ---------- slider rentang (usia) ----------
  const dualTimers = {};
  function dualSet(w, a, b, notify = true) {
    const lo = $(".lo", w), hi = $(".hi", w), mn = +w.dataset.min, mx = +w.dataset.max;
    a = clamp(+a, mn, mx); b = clamp(+b, mn, mx); if (a > b) [a, b] = [b, a];
    lo.value = a; hi.value = b;
    $(".dual", w).style.setProperty("--a", ((a - mn) / (mx - mn)) * 100 + "%");
    $(".dual", w).style.setProperty("--b", ((b - mn) / (mx - mn)) * 100 + "%");
    $(".rv2", w).textContent = a + "–" + b;
    if (notify) { clearTimeout(dualTimers[w.id]); dualTimers[w.id] = setTimeout(() => send(w.id, [a, b]), 180); }
  }

  // ---------- scroll halus (Lenis) ----------
  // Lenis menghaluskan scroll halaman; panel yang punya scroll sendiri (laci AI, rail, tabel) dikecualikan.
  let lenis = null;
  function initLenis() {
    const g = G();
    if (!g || !window.Lenis) return;
    $$(".drawer, .rail, .dr-log").forEach((e) => e.setAttribute("data-lenis-prevent", ""));
    lenis = new Lenis({ lerp: 0.1, wheelMultiplier: 1, smoothWheel: true,
      prevent: (n) => !!(n && n.closest && n.closest("[data-lenis-prevent], .scroll")) });
    if (window.ScrollTrigger) { g.registerPlugin(ScrollTrigger); lenis.on("scroll", ScrollTrigger.update); }
    g.ticker.add((t) => lenis.raf(t * 1000)); g.ticker.lagSmoothing(0);
  }
  function lockScroll(on) { if (lenis) on ? lenis.stop() : lenis.start(); }
  function toTop() { if (lenis) lenis.scrollTo(0, { immediate: true, force: true }); else window.scrollTo(0, 0); }

  // ---------- indikator yang bergeser (rail & tab sub menu) ----------
  function slideInd(ind, target, instant) {
    if (!ind || !target) return;
    const box = { x: target.offsetLeft, y: target.offsetTop, width: target.offsetWidth, height: target.offsetHeight };
    const g = G(), first = !ind.dataset.set; ind.dataset.set = "1";
    ind.parentElement.classList.add("has-ind");
    if (!g || instant || first) { (g || { set: (e, v) => { e.style.transform = "translate(" + v.x + "px," + v.y + "px)"; e.style.width = v.width + "px"; e.style.height = v.height + "px"; } }).set(ind, box); return; }
    g.to(ind, Object.assign({ duration: 0.55, ease: "expo.out", overwrite: true }, box));
  }

  // ---------- judul halaman muncul per kata ----------
  function splitWords(h) {
    if (!h || h.dataset.split) return;
    const txt = h.textContent.trim(); h.dataset.split = "1"; h.setAttribute("aria-label", txt);
    h.innerHTML = txt.split(/\s+/).map((w) => '<span class="w" aria-hidden="true"><span class="wi">' + w.replace(/[<>&]/g, "") + "</span></span>").join(" ");
  }

  // ---------- kartu muncul saat masuk layar ----------
  const REVEAL = ".card, .kpi, .find, .ctlbar, .member, .sim > *";
  const io = ("IntersectionObserver" in window) ? new IntersectionObserver((ents) => {
    const g = G(); const vis = ents.filter((e) => e.isIntersecting).map((e) => e.target);
    vis.forEach((el) => io.unobserve(el)); if (!vis.length) return;
    if (!g) { vis.forEach((el) => { el.style.opacity = ""; el.style.transform = ""; }); return; }
    g.to(vis, { opacity: 1, y: 0, scale: 1, duration: 0.8, ease: "expo.out", stagger: 0.07, clearProps: "opacity,transform" });
  }, { rootMargin: "0px 0px -6% 0px", threshold: 0.06 }) : null;
  function arm(pg) {
    const g = G(); if (!g || !io) return;
    const els = $$(REVEAL, pg).filter((el) => !el.parentElement.closest(".kpi, .card"));
    g.set(els, { opacity: 0, y: 28, scale: 0.985 });
    els.forEach((el) => { io.unobserve(el); io.observe(el); });
  }

  // ---------- transisi halaman ----------
  function intro(pg, id) {
    const g = G(); if (!g) return;
    const tl = g.timeline({ defaults: { ease: "expo.out" } });
    if (id === "ringkasan") {
      tl.fromTo([".hero-card", ".ai-card"], { opacity: 0, y: 26, scale: 0.98 }, { opacity: 1, y: 0, scale: 1, duration: 0.9, stagger: 0.1, clearProps: "transform" }, 0)
        .fromTo([".hero .hello", "#h-ringkasan", ".hero-sub"], { opacity: 0, y: 18 }, { opacity: 1, y: 0, duration: 0.8, stagger: 0.07, clearProps: "transform" }, 0.15)
        .fromTo(".hero-art .blk", { opacity: 0, y: 40, rotation: -6 }, { opacity: 1, y: 0, rotation: 0, duration: 1.1, stagger: 0.09, ease: "back.out(1.6)" }, 0.2)
        .fromTo(".hero-art .bars i", { scaleY: 0 }, { scaleY: 1, duration: 0.8, stagger: 0.08, ease: "back.out(2)" }, 0.6)
        .fromTo(".hero-art .pip", { scale: 0 }, { scale: 1, duration: 0.5, stagger: 0.08, ease: "back.out(3)" }, 0.8)
        .fromTo([".ai-q", "#heroAsk"], { opacity: 0, y: 12 }, { opacity: 1, y: 0, duration: 0.7, stagger: 0.07, clearProps: "transform" }, 0.3)
        .fromTo(".hero-sugg .chip", { opacity: 0, y: 10 }, { opacity: 1, y: 0, duration: 0.6, stagger: 0.05, clearProps: "transform" }, 0.45);
      return;
    }
    const h = $(".phead h2", pg); splitWords(h);
    tl.fromTo($$(".wi", h), { yPercent: 110 }, { yPercent: 0, duration: 0.9, stagger: 0.035 }, 0)
      .fromTo($$(".phead > :not(h2)", pg), { opacity: 0, y: 12 }, { opacity: 1, y: 0, duration: 0.7, stagger: 0.06, clearProps: "transform" }, 0.18);
  }

  // ---------- rail (menu di layar sempit) ----------
  function rail(on) {
    document.body.classList.toggle("rail-open", on);
    const b = $("#menuBtn"); if (b) b.setAttribute("aria-expanded", on);
    if (window.innerWidth <= 1060) lockScroll(on);
    if (on) setTimeout(() => { const a = $(".nav-a.on") || $(".nav-a"); if (a) a.focus(); }, 60);
  }

  // ---------- halaman ----------
  let curPage = null;
  function placeInds(instant) {
    slideInd($(".nav-ind"), $(".nav-a.on"), instant);
    const sn = $(".subnav:not([hidden])"); if (sn) slideInd($(".sn-ind", sn), $(".sn-a.on", sn), instant);
  }
  function show(id, focus) {
    if (!document.getElementById("page-" + id)) id = "ringkasan";
    const pg = document.getElementById("page-" + id);
    const same = curPage === id; curPage = id;
    $$(".page").forEach((p) => p.classList.toggle("on", p === pg));
    let grp = null;
    $$(".nav-a").forEach((a) => {
      const on = (a.dataset.pages || "").split(" ").includes(id); a.classList.toggle("on", on);
      if (on) { grp = a; a.setAttribute("aria-current", "page"); } else a.removeAttribute("aria-current");
    });
    const gid = grp ? grp.dataset.g : "";
    $$(".subnav").forEach((s) => { s.hidden = s.dataset.g !== gid; });
    let label = grp ? grp.textContent.trim() : "";
    $$(".sn-a").forEach((a) => {
      const on = a.dataset.page === id; a.classList.toggle("on", on);
      if (on) { a.setAttribute("aria-current", "page"); label = a.textContent.trim(); } else a.removeAttribute("aria-current");
    });
    const cg = $("#crumb .cg"), cp = $("#crumb .cp"), gl = grp ? grp.textContent.trim() : "";
    if (cg && cp) { cg.textContent = gl; cg.classList.toggle("same", gl === label); cp.textContent = label; }
    document.title = label + " · StrokeSight";
    placeInds(false);
    rail(false);
    if (!same) toTop();
    if (window.jQuery) jQuery(pg).trigger("shown");
    window.dispatchEvent(new Event("resize"));
    if (!same) { intro(pg, id); arm(pg); }
    if (window.ScrollTrigger) requestAnimationFrame(() => ScrollTrigger.refresh());
    if (id === "ringkasan") requestAnimationFrame(() => dots.resize());
    if (focus) { const h = $("h1, h2", pg); if (h) { h.setAttribute("tabindex", "-1"); h.focus({ preventScroll: true }); } }
  }

  // ---------- angka menghitung naik ----------
  const prev = new Map();
  function countUp(scope) {
    if (!scope) return;
    $$("[data-count]", scope).forEach((el, i) => {
      const to = parseFloat(el.dataset.count); if (!isFinite(to)) return;
      const d = +el.dataset.dec || 0, suf = el.dataset.suf || "", key = scope.id + ":" + i;
      const from = prev.has(key) ? prev.get(key) : 0; prev.set(key, to);
      const g = G(); if (!g || from === to) { el.textContent = fmtN(to, d) + suf; return; }
      const o = { v: from }; el.textContent = fmtN(from, d) + suf;
      g.to(o, { v: to, duration: 0.9, ease: "power3.out", onUpdate: () => { el.textContent = fmtN(o.v, d) + suf; } });
    });
  }

  // ==================================================================================
  // Bidang titik pasien: setiap titik = satu pasien, biru tua = stroke.
  // ==================================================================================
  const dots = (function () {
    const cv = document.getElementById("dots");
    const stub = { set() {}, mask() {}, sort() {}, resize() {}, recolor() {} };
    if (!cv) return stub;
    const ctx = cv.getContext("2d");
    let P = null, N = 0, M = null, mode = "Usia", rows = 1, cols = 1, cell = 8, W = 0, H = 0;
    let cx, cy, fx, fy, tx, ty, delay, rank, order, prog = 1, intro = 0, hover = -1, C = {}, tween = null, pending = false;

    function recolor() { C = { s: cssv("--stroke"), c: cssv("--clear"), off: cssv("--line2"), ink: cssv("--ink"), surf: cssv("--surface") }; draw(); }
    function key(m) {
      if (m === "Glukosa") return P.glu; if (m === "BMI") return P.bmi;
      if (m === "Acak") { let s = 7; return P.age.map(() => ((s = (s * 16807) % 2147483647) / 2147483647)); }
      return P.age;
    }
    function computeOrder(m) {
      const k = key(m); order = Array.from({ length: N }, (_, i) => i).sort((a, b) => k[a] - k[b] || a - b);
      rank = new Int32Array(N); order.forEach((p, r) => { rank[p] = r; });
    }
    function layout() {
      W = cv.clientWidth || cv.parentElement.clientWidth; if (!W) return false;
      const target = clamp(W * 0.3, 230, 380);
      cell = clamp(Math.sqrt((W * target) / N), 4.4, 11);
      rows = Math.max(1, Math.round(target / cell)); cols = Math.ceil(N / rows);
      cell = Math.min(cell, W / cols); rows = Math.ceil(N / Math.floor(W / cell)); cols = Math.ceil(N / rows);
      H = Math.ceil(rows * cell);
      const dpr = Math.min(window.devicePixelRatio || 1, 2);
      cv.style.height = H + "px"; cv.width = Math.round(W * dpr); cv.height = Math.round(H * dpr);
      ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
      return true;
    }
    function targets() {
      const ox = (W - cols * cell) / 2;
      for (let i = 0; i < N; i++) {
        const r = rank[i], c = Math.floor(r / rows);
        tx[i] = ox + (c + 0.5) * cell; ty[i] = (r % rows + 0.5) * cell; delay[i] = c / cols;
      }
      axis();
    }
    function axis() {
      const ax = document.getElementById("dotAxis"); if (!ax) return;
      if (mode === "Acak") { ax.innerHTML = '<span style="left:0">urutan acak</span>'; return; }
      const k = key(mode), unit = { Usia: " tahun", Glukosa: " mg/dL", BMI: "" }[mode];
      const label = { Usia: "Usia ", Glukosa: "Glukosa ", BMI: "BMI " }[mode];
      const ox = (W - cols * cell) / 2;
      ax.innerHTML = [0, 0.25, 0.5, 0.75, 1].map((f, j) => {
        const c = Math.min(cols - 1, Math.round(f * (cols - 1))), v = k[order[Math.min(N - 1, c * rows)]];
        const left = ((ox + (c + 0.5) * cell) / W) * 100;
        return '<span style="left:' + left.toFixed(2) + '%">' + (j === 0 ? label : "") + fmtN(v, mode === "BMI" ? 1 : 0) + (j === 4 ? unit : "") + "</span>";
      }).join("");
    }
    const ease = (t) => (t < 0.5 ? 4 * t * t * t : 1 - Math.pow(-2 * t + 2, 3) / 2);
    function draw() {
      if (!P || !W) return;
      ctx.clearRect(0, 0, W, H);
      const rad = Math.max(1.4, cell * 0.36);
      for (let i = 0; i < N; i++) {
        const t = prog >= 1 ? 1 : ease(clamp((prog - delay[i] * 0.4) / 0.6, 0, 1));
        cx[i] = fx[i] + (tx[i] - fx[i]) * t; cy[i] = fy[i] + (ty[i] - fy[i]) * t;
      }
      const pass = (want) => {
        for (let i = 0; i < N; i++) {
          const on = !M || M[i] === 1, s = P.s[i] === 1;
          if ((want === 0 && on) || (want === 1 && (!on || s)) || (want === 2 && (!on || !s))) continue;
          const a = intro >= 1 ? 1 : clamp((intro - delay[i] * 0.7) / 0.3, 0, 1); if (a <= 0) continue;
          ctx.globalAlpha = (want === 0 ? 0.28 : want === 1 ? 0.5 : 1) * a;
          ctx.fillStyle = want === 0 ? C.off : want === 1 ? C.c : C.s;
          ctx.beginPath(); ctx.arc(cx[i], cy[i], want === 2 ? rad * 1.12 : rad, 0, 6.2832); ctx.fill();
        }
      };
      pass(0); pass(1); pass(2);
      ctx.globalAlpha = 1;
      if (hover >= 0) { ctx.strokeStyle = C.ink; ctx.lineWidth = 2; ctx.beginPath(); ctx.arc(cx[hover], cy[hover], rad + 3, 0, 6.2832); ctx.stroke(); }
    }
    function animate(dur) {
      if (tween) tween.kill();
      const g = G(); if (!g) { prog = 1; draw(); return; }
      const st = { p: 0 }; prog = 0;
      tween = g.to(st, { p: 1, duration: dur, ease: "none", onUpdate: () => { prog = st.p; draw(); } });
    }
    function set(data) {
      P = data; N = P.age.length; M = null;
      cx = new Float32Array(N); cy = new Float32Array(N); fx = new Float32Array(N); fy = new Float32Array(N);
      tx = new Float32Array(N); ty = new Float32Array(N); delay = new Float32Array(N);
      computeOrder(mode); pending = true; start();
    }
    function start() {
      if (!P || !cv.offsetParent || !layout()) return;
      pending = false; C.s || recolor();
      targets(); fx.set(tx); fy.set(ty); prog = 1;
      const g = G();
      if (!g) { intro = 1; draw(); return; }
      const st = { p: 0 }; intro = 0;
      g.to(st, { p: 1, duration: 1.6, ease: "power1.inOut", delay: 0.15, onUpdate: () => { intro = st.p; draw(); } });
    }
    function sort(m) {
      mode = m; if (!P) return;
      fx.set(cx); fy.set(cy); computeOrder(m); targets(); animate(1.3);
    }
    function resize() { if (pending) return start(); if (!P || !cv.offsetParent) return; if (layout()) { targets(); fx.set(tx); fy.set(ty); prog = 1; draw(); } }
    function mask(m) { M = m; draw(); }

    // tooltip
    const tip = document.getElementById("tip");
    cv.addEventListener("mousemove", (e) => {
      if (!P) return;
      const r = cv.getBoundingClientRect(), x = e.clientX - r.left, y = e.clientY - r.top, ox = (W - cols * cell) / 2;
      const c = Math.floor((x - ox) / cell), rw = Math.floor(y / cell), k = c * rows + rw;
      const i = c >= 0 && rw >= 0 && rw < rows && k < N ? order[k] : -1;
      if (i !== hover) { hover = i; draw(); }
      if (i < 0) { tip.classList.remove("on"); return; }
      const s = P.s[i] === 1, out = M && M[i] !== 1;
      tip.innerHTML = '<b class="' + (s ? "s" : "") + '">' + (s ? "Stroke" : "Tidak stroke") + (out ? " (di luar filter)" : "") + "</b>" +
        (P.g[i] ? "Laki-laki" : "Perempuan") + ", " + fmtN(P.age[i], P.age[i] < 2 ? 2 : 0) + " tahun<br>Glukosa " + fmtN(P.glu[i], 0) + " mg/dL · BMI " + fmtN(P.bmi[i], 1) + (P.miss[i] ? "*" : "") +
        (P.ht[i] || P.hd[i] ? "<br>" + [P.ht[i] ? "hipertensi" : "", P.hd[i] ? "penyakit jantung" : ""].filter(Boolean).join(", ") : "");
      tip.classList.add("on");
      const tw = tip.offsetWidth, th = tip.offsetHeight;
      tip.style.left = clamp(e.clientX + 14, 8, window.innerWidth - tw - 8) + "px";
      tip.style.top = (e.clientY + th + 24 > window.innerHeight ? e.clientY - th - 12 : e.clientY + 16) + "px";
    });
    cv.addEventListener("mouseleave", () => { hover = -1; draw(); tip.classList.remove("on"); });
    let rt; window.addEventListener("resize", () => { clearTimeout(rt); rt = setTimeout(resize, 120); });
    return { set, mask, sort, resize, recolor };
  })();

  // ==================================================================================
  // Penggaris risiko di simulator
  // ==================================================================================
  const risk = (function () {
    let last = null, shown = 0;
    function svg(m, x) {
      const W = 400, sx = (v) => (clamp(v, 0, m.max) / m.max) * W, br = m.br;
      const z = [[0, br, "--good"], [br, 3 * br, "--amber"], [3 * br, m.max, "--crit"]];
      let s = '<svg viewBox="0 0 400 46" preserveAspectRatio="none" role="presentation">';
      z.forEach(([a, b, c]) => {
        if (a >= m.max) return;
        s += '<rect x="' + sx(a) + '" y="14" width="' + Math.max(0, sx(b) - sx(a)) + '" height="14" fill="' + cssv(c) + '" opacity=".22"/>';
        s += '<rect x="' + sx(a) + '" y="26" width="' + Math.max(0, sx(b) - sx(a)) + '" height="2" fill="' + cssv(c) + '"/>';
      });
      s += '<line x1="' + sx(br) + '" x2="' + sx(br) + '" y1="8" y2="34" stroke="' + cssv("--ink") + '" stroke-width="2"/>';
      s += '<g id="rk" transform="translate(' + x + ',0)"><path d="M-7 0h14l-7 10z" fill="' + cssv("--ink") + '"/><line x1="0" x2="0" y1="10" y2="30" stroke="' + cssv("--ink") + '" stroke-width="3"/></g>';
      s += '<text x="0" y="45" font-size="11" fill="' + cssv("--ink2") + '">0%</text><text x="400" y="45" font-size="11" text-anchor="end" fill="' + cssv("--ink2") + '">' + fmtN(m.max * 100, 0) + "%</text></svg>";
      return s;
    }
    function render(m) {
      const el = document.getElementById("ruler"), val = document.getElementById("riskVal"); if (!el || !val) return;
      const x1 = (clamp(m.p, 0, m.max) / m.max) * 400, x0 = last ? (clamp(last.p, 0, m.max) / m.max) * 400 : 0;
      el.innerHTML = svg(m, x0);
      const g = G(), mk = el.querySelector("#rk"), o = { x: x0, v: shown };
      if (!g) { mk.setAttribute("transform", "translate(" + x1 + ",0)"); val.textContent = fmtN(m.p * 100, 1); shown = m.p * 100; }
      else g.to(o, { x: x1, v: m.p * 100, duration: 0.7, ease: "power3.out", onUpdate: () => { mk.setAttribute("transform", "translate(" + o.x + ",0)"); val.textContent = fmtN(o.v, 1); shown = o.v; } });
      last = m;
    }
    return { render, redraw() { if (last) { const m = last; last = null; shown = m.p * 100; render(m); } } };
  })();

  // ==================================================================================
  // Laci Tanya AI
  // ==================================================================================
  const ai = (function () {
    let busy = false, curN = 0, curEl = null, trigger = null, ready = true, pendingQ = null;
    const sendBtn = () => $("#aiForm .send");
    const body = document.body;
    const el = (id) => document.getElementById(id);
    function scrollEnd() { const l = el("aiLog"); l.scrollTop = l.scrollHeight; }
    function empty(title) {
      el("aiLog").innerHTML = '<div class="dr-empty"><p>Tanyakan apa saja tentang <b>' + title + "</b>: arti angkanya, kenapa polanya begitu, atau apa batasannya.</p>" +
        (ready ? "" : '<p class="warn">AI belum aktif. Kamu tetap mendapat penjelasan otomatis dari dashboard.</p>') + "</div>";
    }
    function open(id, btn, q) {
      trigger = btn || null; pendingQ = q || null;
      $$(".card.asking").forEach((c) => c.classList.remove("asking")); $$(".ask.on").forEach((b) => b.classList.remove("on"));
      const card = btn && btn.closest(".card"); if (card) card.classList.add("asking"); if (btn && btn.classList.contains("ask")) btn.classList.add("on");
      el("aiCtx").textContent = "Memuat konteks…"; el("aiSugg").innerHTML = ""; el("aiLog").innerHTML = "";
      body.classList.add("ai-open"); el("drawer").setAttribute("aria-hidden", "false");
      if (window.innerWidth < 1280) lockScroll(true);
      send("ai_open", { id: id, n: Date.now() }, true);
      setTimeout(() => { $(".dr-in").focus(); window.dispatchEvent(new Event("resize")); }, 380);
    }
    function close() {
      body.classList.remove("ai-open"); el("drawer").setAttribute("aria-hidden", "true");
      lockScroll(false);
      $$(".card.asking").forEach((c) => c.classList.remove("asking")); $$(".ask.on").forEach((b) => b.classList.remove("on"));
      setTimeout(() => window.dispatchEvent(new Event("resize")), 380);
      if (trigger && trigger.isConnected) trigger.focus();
    }
    function add(cls, html) {
      const d = document.createElement("div"); d.className = "msg " + cls; d.innerHTML = html; el("aiLog").appendChild(d); scrollEnd();
      const g = G(); if (g) g.from(d, { opacity: 0, y: 12, scale: 0.98, transformOrigin: cls === "user" ? "100% 100%" : "0 0", duration: 0.45, ease: "expo.out", clearProps: "transform" });
      return d;
    }
    function ask(q) {
      q = (q || "").trim(); if (!q || busy) return;
      const e = el("aiLog").querySelector(".dr-empty"); if (e) e.remove();
      const u = add("user", ""); u.textContent = q;
      busy = true; sendBtn().disabled = true; el("aiSugg").hidden = true;
      curN = Date.now(); curEl = add("ai", '<span class="typing" aria-label="AI sedang menulis"><i></i><i></i><i></i></span>');
      send("ai_send", { text: q, n: curN }, true);
    }
    onMsg("ai_ctx", (m) => {
      ready = !!m.ready;
      el("aiCtx").innerHTML = "Konteks: <b></b>"; el("aiCtx").querySelector("b").textContent = m.title;
      empty(m.title.replace(/[<>&]/g, ""));
      const s = el("aiSugg"); s.hidden = false; s.innerHTML = "";
      (m.sugg || []).forEach((t) => { const b = document.createElement("button"); b.type = "button"; b.textContent = t; b.addEventListener("click", () => ask(t)); s.appendChild(b); });
      const g = G(); if (g) g.from(s.children, { opacity: 0, y: 10, duration: 0.5, stagger: 0.05, ease: "expo.out", clearProps: "transform" });
      if (pendingQ) { const q = pendingQ; pendingQ = null; ask(q); }
    });
    onMsg("ai_start", (m) => m);
    onMsg("ai_delta", (m) => {
      if (m.n !== curN || !curEl) return;
      let st = curEl.querySelector(".stream");
      if (!st) { curEl.innerHTML = ""; st = document.createElement("span"); st.className = "stream"; curEl.appendChild(st); }
      st.textContent += m.t; scrollEnd();
    });
    onMsg("ai_done", (m) => {
      if (m.n !== curN || !curEl) return;
      curEl.innerHTML = m.html; if (m.error) curEl.classList.add("err"); if (m.offline) curEl.classList.add("off");
      const g = G(); if (g && !m.offline) g.fromTo(curEl, { opacity: 0.6 }, { opacity: 1, duration: 0.3 });
      busy = false; sendBtn().disabled = false; curEl = null; scrollEnd();
    });
    return { open, close, ask, isOpen: () => body.classList.contains("ai-open") };
  })();

  // ---------- pesan dari server ----------
  onMsg("dots", (m) => dots.set(m));
  onMsg("mask", (m) => dots.mask(m.m));
  onMsg("risk", (m) => risk.render(m));
  onMsg("fcount", (m) => { const b = document.getElementById("fcount"); if (!b) return; b.textContent = m.n; b.hidden = !m.n; });
  onMsg("setctl", (m) => {
    const el = document.getElementById(m.id); if (!el) return;
    if (el.classList.contains("seg")) segSet(el, String(m.value));
    else if (el.classList.contains("rng2")) dualSet(el, m.value[0], m.value[1]);
    else if (el.type === "range") { el.value = m.value; rangeLabel(el); send(el.id, Number(el.value)); }
    else if (el.tagName === "SELECT") { el.value = m.value; if (window.jQuery) jQuery(el).trigger("change"); }
  });

  // ---------- pemasangan ----------
  document.addEventListener("DOMContentLoaded", () => {
    $$(".range[id]").forEach(rangeLabel);
    $$(".rng2").forEach((w) => dualSet(w, w.dataset.min, w.dataset.max, false));

    document.addEventListener("click", (e) => {
      const t = e.target;
      const sb = t.closest(".seg-b"); if (sb) { segSet(sb.closest(".seg"), sb.dataset.v); return; }
      const ab = t.closest("[data-ask]"); if (ab) { ai.open(ab.dataset.ask, ab); return; }
      const hq = t.closest("[data-q]"); if (hq) { ai.open("umum", hq, hq.dataset.q); return; }
      const fc = t.closest(".fchip"); if (fc) { send("clear_f", { id: fc.dataset.clear, n: Date.now() }, true); return; }
      const pr = t.closest("[data-preset]");
      if (pr) { $$("[data-preset]").forEach((b) => b.classList.toggle("on", b === pr)); send("preset", { k: pr.dataset.preset, n: Date.now() }, true); return; }
      if (t.closest("#resetAll")) { send("clear_f", { id: "all", n: Date.now() }, true); return; }
      if (t.closest("#filterBtn")) {
        const top = $("#top"), on = !top.classList.contains("f-open"); top.classList.toggle("f-open", on); $("#filterBtn").setAttribute("aria-expanded", on);
        const g = G(); if (g && on) g.fromTo(".filters-in > *", { opacity: 0, y: -8 }, { opacity: 1, y: 0, duration: 0.5, stagger: 0.04, ease: "expo.out", delay: 0.08, clearProps: "transform" });
        return;
      }
      const nl = t.closest(".nav-a, .sn-a");
      if (nl && nl.getAttribute("href") === (location.hash || "#ringkasan")) { e.preventDefault(); rail(false); return; }
      if (t.closest("#menuBtn")) { rail(!document.body.classList.contains("rail-open")); return; }
      if (t.closest("#railClose") || t.closest("#railScrim")) { rail(false); $("#menuBtn").focus(); return; }
      if (t.closest("#themeBtn")) { setTheme(root.dataset.theme === "dark" ? "light" : "dark"); return; }
      if (t.closest("#aiClose") || t.closest("#scrim")) { ai.close(); return; }
    });
    document.addEventListener("input", (e) => {
      const t = e.target;
      if (t.matches(".range[id]")) { rangeLabel(t); rangeSend(t); $$("[data-preset]").forEach((b) => b.classList.remove("on")); }
      else if (t.matches(".dual .range")) { const w = t.closest(".rng2"); dualSet(w, $(".lo", w).value, $(".hi", w).value); }
      else if (t.matches(".dr-in")) { t.style.height = "auto"; t.style.height = Math.min(140, t.scrollHeight) + "px"; }
    });
    $(".dr-in").addEventListener("keydown", (e) => { if (e.key === "Enter" && !e.shiftKey && !e.isComposing) { e.preventDefault(); $("#aiForm").requestSubmit(); } });
    $("#aiForm").addEventListener("submit", (e) => { e.preventDefault(); const ta = $(".dr-in"); ai.ask(ta.value); ta.value = ""; ta.style.height = "auto"; });
    const ha = $("#heroAsk");
    if (ha) ha.addEventListener("submit", (e) => {
      e.preventDefault(); const inp = $(".prompt-in", ha), q = inp.value.trim();
      if (!q) { inp.focus(); return; }
      ai.open("umum", inp, q); inp.value = "";
    });
    document.addEventListener("keydown", (e) => {
      if (e.key !== "Escape") return;
      if (ai.isOpen()) ai.close();
      else if (document.body.classList.contains("rail-open")) { rail(false); $("#menuBtn").focus(); }
      else if ($("#top").classList.contains("f-open")) { $("#top").classList.remove("f-open"); $("#filterBtn").setAttribute("aria-expanded", "false"); $("#filterBtn").focus(); }
    });

    initLenis();
    // bilah atas mendapat garis gradasi tipis setelah halaman di-scroll
    const top = $("#top"), onScroll = () => top.classList.toggle("scrolled", window.scrollY > 8);
    if (lenis) lenis.on("scroll", onScroll); else window.addEventListener("scroll", onScroll, { passive: true });
    // balok ilustrasi di kartu sapaan melayang pelan, dan bergeser sedikit saat di-scroll
    const g0 = G(), art = $(".hero-art");
    if (g0 && art) {
      $$(".blk, .pip", art).forEach((b, i) => g0.to(b, { y: i % 2 ? 8 : -8, duration: 2.6 + i * 0.35, ease: "sine.inOut", yoyo: true, repeat: -1, delay: 1.4 + i * 0.15 }));
      if (window.ScrollTrigger) g0.to(art, { yPercent: -28, ease: "none", scrollTrigger: { trigger: ".hero", start: "top top", end: "bottom top", scrub: true } });
    }
    let rz; window.addEventListener("resize", () => { clearTimeout(rz); rz = setTimeout(() => {
      placeInds(true);
      if (window.innerWidth > 1060 && document.body.classList.contains("rail-open")) rail(false);
      if (window.innerWidth > 1060) lockScroll(document.body.classList.contains("ai-open") && window.innerWidth < 1280);
    }, 100); });
    if (document.fonts && document.fonts.ready) document.fonts.ready.then(() => placeInds(true));

    window.addEventListener("hashchange", () => show(location.hash.slice(1), true));
    show(location.hash.slice(1) || "ringkasan", false);

    if (window.jQuery) {
      jQuery(document).on("shiny:connected", () => {
        connected = true;
        send("theme", root.dataset.theme);
        $$(".seg").forEach((s) => send(s.id, s.dataset.value));
        $$(".range[id]").forEach((r) => send(r.id, Number(r.value)));
        $$(".rng2").forEach((w) => send(w.id, [+$(".lo", w).value, +$(".hi", w).value]));
        queue.splice(0).forEach(([i, v, ev]) => send(i, v, ev));
      });
      jQuery(document).on("shiny:value", (e) => {
        if (["hero_h", "kpis", "m_kpis", "q_kpis", "s_sim"].includes(e.name)) setTimeout(() => countUp(document.getElementById(e.name)), 0);
        // kartu KPI muncul bertahap saat pertama kali tampil
        const box = document.getElementById(e.name), g = G();
        if (g && box && box.classList.contains("kpis") && !box.dataset.intro) {
          box.dataset.intro = "1";
          setTimeout(() => g.fromTo(box.children, { opacity: 0, y: 24, scale: 0.97 }, { opacity: 1, y: 0, scale: 1, duration: 0.8, stagger: 0.07, ease: "expo.out", clearProps: "opacity,transform" }), 0);
        }
      });
    }
  });
})();
