"use strict";

export const _encodeURIComponent = encodeURIComponent;

// browser history: one entry per view, numbered in its state; popstate tells the app
// which entry the browser moved to (Back or Forward)
export const initHistory = () => {
  history.replaceState({ i: 0 }, "");
  // links that only carry an onClick (href="#", so they look and act like links): the
  // browser must not follow "#" -- that adds a history entry without state, and popstate
  // then reads it as entry 0, the start page. The onClick still runs.
  // the card under a cover in a list opens upwards where there is no room below: the lowest
  // rows, above the window's end or the Now Playing band (LATB 12-26). Where it does not fit
  // above either (a low window) it stays below, moved up as far as it must.
  document.addEventListener("mouseover", (e) => {
    const tile = e.target instanceof Element && e.target.closest(".tile");
    const card = tile && tile.querySelector(".hov-album-info");
    if (!card || card.contains(e.target)) return;
    const t = tile.getBoundingClientRect(), h = card.offsetHeight + 8;
    const band = document.querySelector(".np-bar"), head = document.querySelector(".head");
    const end = (band ? band.getBoundingClientRect().top : window.innerHeight) - 4;
    const over = t.bottom + h - end;
    const up = over > 0 && t.top - h > (head ? head.getBoundingClientRect().bottom : 0);
    card.classList.toggle("hov-up", up);
    card.classList.toggle("hov-moved", over > 0 && !up);
    card.style.marginTop = over > 0 && !up ? `${-over}px` : "";
    // in the last column it must not run off the window's right edge
    const wide = t.left + 14 + card.offsetWidth - (document.documentElement.clientWidth - 6);
    card.style.marginLeft = wide > 0 ? `${-wide}px` : "";
  });
  // the panel under the search box is there while the box has the focus: a press in the panel
  // must not take the focus away before the click arrives
  document.addEventListener("mousedown", (e) => {
    if (e.target instanceof Element && e.target.closest(".found")) e.preventDefault();
  });
  document.addEventListener("click", (e) => {
    const a = e.target && e.target.closest && e.target.closest('a[href="#"]');
    if (a) e.preventDefault();
    // app links (tidal://, music://, sovi:/) go to the app from a hidden iframe, not as a link the
    // page follows: Zen opens a link clicked in a pinned tab in a new tab, and that tab stays
    // empty once the app has the link. The href stays, for hover and "Copy Link".
    const app = !e.defaultPrevented && e.button === 0 && !e.metaKey && !e.ctrlKey && !e.shiftKey && !e.altKey
      && e.target && e.target.closest && e.target.closest('a[href^="tidal:"], a[href^="music:"], a[href^="sovi:"]');
    if (app) {
      e.preventDefault();
      const f = document.createElement("iframe");
      f.style.display = "none";
      f.src = app.getAttribute("href");
      document.body.appendChild(f);
      setTimeout(() => f.remove(), 2000);
    }
  });
};
export const pushHistory = (i) => () => { history.pushState({ i: i }, ""); };

// ?open=<id or stream link> in the page's address (an iOS share-sheet shortcut opens
// …/app?open=https://tidal.com/album/…): its value, once -- the parameter is taken out of the
// address, so a refresh or a bookmark does not open it again. "" if there is none.
export const takeOpenParam = () => {
  try {
    const u = new URL(window.location.href);
    const v = u.searchParams.get("open");
    if (v === null) return "";
    u.searchParams.delete("open");
    history.replaceState(history.state, "", u.pathname + u.search + u.hash);
    return v;
  } catch (e) { return ""; }
};

// the last view shown, kept in this browser (a convenience: a refresh or a restart of clutter
// opens it again); storage may be off or empty (a private window), then the start page
export const saveView = (v) => () => {
  try { localStorage.setItem("clutter.view", v); } catch (e) {}
};
export const loadView = () => {
  try { return localStorage.getItem("clutter.view") || ""; } catch (e) { return ""; }
};
export const historyBack = () => { history.back(); };
export const historyForward = () => { history.forward(); };
export const onPopState = (cb) => () => {
  window.addEventListener("popstate", (e) => cb((e.state && e.state.i) || 0)());
};
// whole minutes since a time in the play log ("2026-12-19T11:19:32-06:00"); -1 if it is none
export const minutesSince = (ts) => () => {
  const m = Math.floor((Date.now() - Date.parse(ts)) / 60000);
  return Number.isFinite(m) ? m : -1;
};
// focus the first element matching the selector, once it is drawn
export const focusSel = (sel) => () => {
  requestAnimationFrame(() => { const e = document.querySelector(sel); if (e) e.focus(); });
};
// within two screens of the page's end: cb, at most once per animation frame
export const onNearBottom = (cb) => () => {
  let queued = false;
  window.addEventListener("scroll", () => {
    if (queued) return;
    queued = true;
    requestAnimationFrame(() => {
      queued = false;
      const doc = document.documentElement;
      if (window.innerHeight + window.scrollY >= doc.scrollHeight - 2 * window.innerHeight) cb();
    });
  }, { passive: true });
};

// is the first element matching the selector taller inside than it shows (line clamp)?
export const isClamped = (sel) => () => {
  const e = document.querySelector(sel);
  return !!e && e.scrollHeight > e.clientHeight + 1;
};

// "are you sure?" in a box of clutter's own: the browser's adds "Don't allow … to prompt you
// again", and once that is ticked every question is answered no without being asked. The
// message's first paragraph is the question, the rest explains. OK has the focus (Return);
// Escape, Cancel or a click beside the box is no.
export const confirmImpl = (msg) => (answer) => () => {
  askBox(msg, () => null, (yes) => answer(yes)());
};

// the name and the group of a place ("New place…", "Rename…"); Cancel: null
export const placeImpl = (nothing) => (just) => (q) => (answer) => () => {
  let name, group;
  askBox(q.title, (box, add) => {
    name = add(box, "input", "", "ask-in");
    name.value = q.name;
    name.placeholder = "Name, such as Box CD7";
    name.maxLength = 60;
    group = add(box, "select", "", "ask-in");
    group.title = "Where it stands in the side bar";
    for (const g of q.groups) add(group, "option", g).selected = g === q.group;
    name.addEventListener("keydown", (e) => { if (e.key === "Enter") { e.preventDefault(); box.querySelector(".ask-ok").click(); } });
    return name;
  }, (yes) => answer(yes && name.value.trim() ? just({ name: name.value.trim(), group: group.value }) : nothing)());
};

// the box: the message, what fill puts in (it returns what gets the focus, else OK), the buttons
const askBox = (msg, fill, answer) => {
  const box = document.createElement("dialog");
  box.className = "ask";
  const [question, ...more] = msg.split("\n\n");
  const add = (parent, tag, text, cls) => {
    const e = document.createElement(tag);
    e.textContent = text;
    if (cls) e.className = cls;
    parent.appendChild(e);
    return e;
  };
  const q = add(box, "p", question, "ask-q");
  q.id = "ask-q";
  box.setAttribute("aria-labelledby", "ask-q");
  for (const m of more) add(box, "p", m);
  const first = fill(box, add);
  const row = add(box, "div", "", "ask-row");
  const no = add(row, "button", "Cancel", "ask-btn");
  const ok = add(row, "button", "OK", "ask-btn ask-ok");
  let done = false;
  const end = (yes) => {
    if (done) return;
    done = true;
    box.close();
    box.remove();
    answer(yes);
  };
  no.addEventListener("click", () => end(false));
  ok.addEventListener("click", () => end(true));
  box.addEventListener("cancel", (e) => { e.preventDefault(); end(false); });
  box.addEventListener("close", () => end(false));
  // the page's own keys (Escape closes Now Playing) are not for the box's
  box.addEventListener("keydown", (e) => e.stopPropagation());
  box.addEventListener("click", (e) => {
    const r = box.getBoundingClientRect();
    if (e.target === box && (e.clientX < r.left || e.clientX > r.right || e.clientY < r.top || e.clientY > r.bottom)) end(false);
  });
  document.body.appendChild(box);
  box.showModal();
  (first || ok).focus();
  if (first) first.select();
};

// a small setting kept in this browser (the cover size); storage may be off, then ""
export const saveSetting = (k) => (v) => () => {
  try { localStorage.setItem(k, v); } catch (e) {}
};
export const loadSetting = (k) => () => {
  try { return localStorage.getItem(k) || ""; } catch (e) { return ""; }
};

// Now Playing's position: moved on here between two answers of the server, without a redraw
// of the page. A slider being dragged is left alone.
const prog = { secs: 0, len: 0, playing: false, at: 0, timer: 0 };
const mmss = (s) => Math.floor(s / 60) + ":" + String(Math.floor(s % 60)).padStart(2, "0");
const paintProgress = () => {
  let p = prog.secs + (prog.playing ? (performance.now() - prog.at) / 1000 : 0);
  if (prog.len > 0) p = Math.min(p, prog.len);
  const part = prog.len > 0 ? (100 * p / prog.len) + "%" : "0%";
  document.querySelectorAll(".np-line").forEach((e) => e.style.setProperty("--np", part));
  document.querySelectorAll(".np-range").forEach((e) => {
    if (e.matches(":active")) { e.style.setProperty("--np", (100 * e.value / (prog.len || 1)) + "%"); return; }
    e.max = prog.len; e.value = p; e.style.setProperty("--np", part);
  });
  document.querySelectorAll(".np-time").forEach((e) => { e.textContent = mmss(p) + (prog.len > 0 ? " / " + mmss(prog.len) : ""); });
};
export const setProgress = (secs) => (len) => (playing) => () => {
  Object.assign(prog, { secs, len, playing, at: performance.now() });
  if (!prog.timer) prog.timer = setInterval(paintProgress, 500);
  requestAnimationFrame(paintProgress);
};
export const isHidden = () => document.hidden;

// the server's word to this page (src/Signal.hs), one request kept open: onShow(album key),
// "Open in clutter" on this machine; onLists(), the lists changed. The page says how long it
// has not been used, since the one used last gets the album. The next request is what tells
// the server that an album arrived, so it goes out before the album is drawn.
export const listenSignal = (api) => (onShow) => (onLists) => () => {
  const page = Math.random().toString(36).slice(2) + Date.now().toString(36);
  const inUse = () => document.visibilityState === "visible" && document.hasFocus();
  let used = Date.now(), had = 0, lists = "", asking = null, poked = false;
  const mark = () => { used = Date.now(); };
  for (const e of ["focus", "blur", "pointerdown", "keydown"]) window.addEventListener(e, mark, true);
  // somebody turns to this page: the server hears it at once, not with the next request
  window.addEventListener("focus", () => { if (asking) { poked = true; asking.abort(); } });
  const wait = (ms) => new Promise((r) => setTimeout(r, ms));
  const loop = async () => {
    for (;;) {
      // a request that a sleeping Mac left hanging is given up after 40 s
      const ac = new AbortController();
      asking = ac;
      const limit = setTimeout(() => ac.abort(), 40000);
      try {
        const idle = inUse() ? 0 : (Date.now() - used) / 1000;
        const r = await fetch(`${api}signal?page=${page}&idle=${idle}&had=${had}&lists=${lists}`, { signal: ac.signal });
        // an older server has no such route
        asking = null;
        if (!r.ok) { await wait(r.status === 404 ? 300000 : 10000); continue; }
        const s = await r.json();
        const changed = lists !== "" && s.sgLists !== lists;
        lists = s.sgLists;
        if (s.sgNum) { had = s.sgNum; setTimeout(() => onShow(s.sgShow)(), 0); }
        if (changed) setTimeout(() => onLists(), 0);
      } catch (e) {
        asking = null;
        if (!poked) await wait(5000);
        poked = false;
      } finally {
        clearTimeout(limit);
      }
    }
  };
  loop();
};
