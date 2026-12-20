// The bar on each page of the skin reference (skin-reference.gen.mjs):
// puts a skin on the page as the client does — its classes on <html>, its
// stylesheets after the page's, its density, its furniture in #device, its
// editor theme's colours, all as recorded from the client — names the part under the pointer, and
// steps between the scenes. It lives in a shadow root, so no skin styles it.
//
// Keys: H hides the bar, R reloads the skin's CSS, [ and ] step through
// the scenes. The address's hash keeps the skin (`#skin=<id>`), and
// `bar=hidden` starts with the bar hidden (the screenshots).
(() => {
  const data = window.SKINREF;
  if (!data) return;
  const html = document.documentElement;
  const KEY = "skinref.skin";
  const hash = new URLSearchParams(location.hash.slice(1));
  const scene = location.pathname.split("/").pop().replace(/\.html$/, "");
  const known = (id) => data.skins.some((s) => s.id === id);
  let stored = null;
  try { stored = localStorage.getItem(KEY); } catch { /* none kept */ }
  let skinId = [hash.get("skin"), stored, "default"].find((id) => id && known(id)) ?? data.skins[0]?.id;

  // The page's scroll offsets, as they were when it was taken.
  const restoreScroll = () => {
    for (const el of document.querySelectorAll("[data-ref-scroll]")) {
      const [x, y] = el.getAttribute("data-ref-scroll").split(",").map(Number);
      el.scrollLeft = x; el.scrollTop = y;
    }
  };

  // The editor theme's colours the page was taken in; each skin (each of
  // its looks: light, dark, or Classic in a config theme) puts its own on,
  // as the client does.
  const LAYOUT = ["--ui-scale", "--lh", "--editor-zoom"];
  const taken = Object.fromEntries([...html.style].filter((k) => k.startsWith("--") && !LAYOUT.includes(k)).map((k) => [k, html.style.getPropertyValue(k)]));

  async function apply(id, fresh = false) {
    const skin = data.skins.find((s) => s.id === id);
    if (!skin) return;
    html.dataset.skinrefReady = "0";
    const colours = skin.themeVars ?? taken;
    for (const k of Object.keys({ ...taken, ...colours })) {
      if (k in colours) html.style.setProperty(k, colours[k]); else html.style.removeProperty(k);
    }
    for (const c of [...html.classList]) if (c.startsWith("skin-") || c.startsWith("frame-") || c.startsWith("ground-")) html.classList.remove(c);
    for (const c of skin.classes) html.classList.add(c);
    if (skin.scale) html.style.setProperty("--ui-scale", skin.scale); else html.style.removeProperty("--ui-scale");
    const old = [...document.querySelectorAll("link[data-skinref]")];
    const stamp = fresh ? `?v=${Date.now()}` : "";
    await Promise.all(skin.stylesheets.map((href) => new Promise((done) => {
      const l = document.createElement("link");
      l.rel = "stylesheet";
      l.href = href + stamp;
      l.dataset.skinref = "";
      l.addEventListener("load", () => done());
      l.addEventListener("error", () => done());
      document.head.appendChild(l);
    })));
    for (const l of old) l.remove();
    const device = document.getElementById("device");
    if (device) device.innerHTML = skin.furniture;
    await document.fonts.ready;
    restoreScroll();
    skinId = id;
    try { localStorage.setItem(KEY, id); } catch { /* not kept */ }
    const h = new URLSearchParams(location.hash.slice(1));
    h.set("skin", id);
    history.replaceState(null, "", `#${h}`);
    if (select) select.value = id;
    html.dataset.skinrefReady = "1";
  }

  // ── The bar ──
  const host = document.createElement("skinref-bar");
  host.setAttribute("style", "all: initial !important; position: fixed !important; z-index: 2147483647 !important; inset: 0 !important; pointer-events: none !important;");
  const root = host.attachShadow({ mode: "open" });
  root.innerHTML = `<style>
    :host { all: initial; }
    .bar { position: fixed; right: 12px; bottom: 12px; display: flex; gap: 6px; align-items: center; max-width: calc(100vw - 24px);
      padding: 6px 8px; border-radius: 8px; background: rgba(20, 20, 24, .92); color: #eee; box-shadow: 0 4px 18px rgba(0,0,0,.35);
      font: 12px/1.3 system-ui, sans-serif; pointer-events: auto; }
    .bar[hidden] { display: none; }
    select, button { font: inherit; color: #eee; background: #2b2b31; border: 1px solid #44444c; border-radius: 5px; padding: 2px 6px; }
    button:hover { background: #3a3a42; }
    a { color: #b5b9ff; text-decoration: none; }
    .part { font: 11.5px ui-monospace, monospace; color: #c9c9d1; max-width: 46vw; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
    .box { position: fixed; border: 1px dashed #ff4fa3; background: rgba(255, 79, 163, .06); pointer-events: none; display: none; }
  </style>
  <div class="box"></div>
  <div class="bar">
    <a href="index.html" title="All scenes">☰</a>
    <button data-step="-1" title="Previous scene ([)">‹</button>
    <select class="scene" title="Scene"></select>
    <button data-step="1" title="Next scene (])">›</button>
    <select class="skin" title="Skin"></select>
    <button class="reload" title="Reload the skin's CSS (R)">Reload CSS</button>
    <span class="part"></span>
    <button class="hide" title="Hide this bar (H)">×</button>
  </div>`;
  const bar = root.querySelector(".bar");
  const box = root.querySelector(".box");
  const part = root.querySelector(".part");
  const select = root.querySelector(".skin");
  const scenes = root.querySelector(".scene");
  for (const s of data.skins) select.add(new Option(s.name, s.id));
  for (const s of data.scenes) scenes.add(new Option(`${s.group}: ${s.title}`, s.id));
  scenes.value = scene;
  const go = (id) => { location.href = `${id}.html#skin=${encodeURIComponent(skinId)}`; };
  const step = (n) => {
    const i = data.scenes.findIndex((s) => s.id === scene);
    const next = data.scenes[(i + n + data.scenes.length) % data.scenes.length];
    if (next) go(next.id);
  };
  select.addEventListener("change", () => { apply(select.value); });
  scenes.addEventListener("change", () => { go(scenes.value); });
  for (const b of root.querySelectorAll("[data-step]")) b.addEventListener("click", () => step(Number(b.dataset.step)));
  root.querySelector(".reload").addEventListener("click", () => { apply(skinId, true); });
  const toggle = () => { bar.hidden = !bar.hidden; box.style.display = "none"; };
  root.querySelector(".hide").addEventListener("click", toggle);
  if (hash.get("bar") === "hidden") bar.hidden = true;

  // The part under the pointer, and the parts it is in.
  const name = (el) => `${el.localName}${el.id ? `#${el.id}` : ""}${[...el.classList].map((c) => `.${c}`).join("")}`;
  document.addEventListener("mousemove", (e) => {
    if (bar.hidden) return;
    const el = document.elementFromPoint(e.clientX, e.clientY);
    if (!el || el === host || el === html || el === document.body) { box.style.display = "none"; part.textContent = ""; return; }
    const chain = [];
    for (let at = el; at && at !== document.body && chain.length < 4; at = at.parentElement) chain.push(name(at));
    part.textContent = chain.join("  ‹  ");
    part.title = chain.join("\n");
    const r = el.getBoundingClientRect();
    Object.assign(box.style, { display: "block", left: `${r.left}px`, top: `${r.top}px`, width: `${r.width}px`, height: `${r.height}px` });
  }, { passive: true });
  document.addEventListener("keydown", (e) => {
    if (e.ctrlKey || e.metaKey || e.altKey) return;
    if (e.key === "h" || e.key === "H") toggle();
    else if (e.key === "r" || e.key === "R") apply(skinId, true);
    else if (e.key === "[") step(-1);
    else if (e.key === "]") step(1);
  });
  // The page is a picture: nothing on it acts.
  document.addEventListener("click", (e) => { if (!e.composedPath().includes(host)) e.preventDefault(); }, true);

  document.body.appendChild(host);
  apply(skinId);
})();
