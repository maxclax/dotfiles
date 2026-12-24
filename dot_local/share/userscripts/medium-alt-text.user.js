// ==UserScript==
// @name         Medium: keep alt text and captions on paste
// @namespace    dotfiles
// @version      1.2.0
// @description  Medium drops image alt text and captions on paste; fill them back in from the clipboard HTML.
// @match        https://medium.com/*
// @match        https://*.medium.com/*
// @grant        none
// @run-at       document-idle
// @noframes
// ==/UserScript==

(() => {
  "use strict";

  const EDITOR = ".postArticle-content";
  const UPLOAD_TIMEOUT = 90000;
  const SETTLE = 2500;

  const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
  const visible = (el) => el.getClientRects().length > 0;
  const clean = (s) => (s || "").replace(/\s+/g, " ").trim();
  const id = (img) => img.getAttribute("data-image-id");
  const images = () => [...document.querySelectorAll(`${EDITOR} figure img`)];

  let busy = false;

  function say(text, done) {
    let box = document.getElementById("alt-text-status");
    if (!box) {
      box = document.createElement("div");
      box.id = "alt-text-status";
      box.style.cssText =
        "position:fixed;left:16px;bottom:16px;z-index:99999;padding:10px 14px;" +
        "border-radius:6px;background:#222;color:#fff;font:14px sans-serif";
      document.body.append(box);
    }
    box.textContent = text;
    clearTimeout(say.timer);
    if (done) say.timer = setTimeout(() => box.remove(), 10000);
  }

  function click(el) {
    const r = el.getBoundingClientRect();
    for (const type of ["mousedown", "mouseup", "click"]) {
      el.dispatchEvent(
        new MouseEvent(type, {
          bubbles: true,
          cancelable: true,
          clientX: r.x + r.width / 2,
          clientY: r.y + r.height / 2,
        }),
      );
    }
  }

  async function until(fn, timeout) {
    const end = Date.now() + timeout;
    while (Date.now() < end) {
      const value = fn();
      if (value) return value;
      await sleep(100);
    }
    return null;
  }

  // Wait until the pasted pictures are uploaded and their ids stop changing.
  async function settled(fresh, count) {
    const end = Date.now() + UPLOAD_TIMEOUT;
    let last = "";
    let since = Date.now();
    while (Date.now() < end) {
      const now = fresh().map(id).join();
      if (now !== last) {
        last = now;
        since = Date.now();
      }
      const ready = fresh().length === count && fresh().every(id);
      if (ready && Date.now() - since > SETTLE) return true;
      await sleep(200);
    }
    return false;
  }

  // Type only when the selection is really inside the box: a selected picture
  // would be replaced by the text.
  function typeInto(box, text) {
    const selection = getSelection();
    if (!box?.isConnected) return false;
    selection.selectAllChildren(box);
    if (!selection.rangeCount || !box.contains(selection.anchorNode)) return false;
    if (!box.contains(selection.focusNode) || box.querySelector("img")) return false;
    return document.execCommand("insertText", false, text);
  }

  async function fill(getImage, alt) {
    const img = getImage();
    img.scrollIntoView({ block: "center" });
    await sleep(400);
    click(img);
    const button = await until(
      () => [...document.querySelectorAll("button[data-action=alt]")].find(visible),
      3000,
    );
    if (!button) return false;
    click(button);
    const field = await until(
      () => [...document.querySelectorAll(".js-textAreaEditor")].find(visible),
      3000,
    );
    if (!field) return false;
    await sleep(300);
    field.focus();
    typeInto(field, alt);
    await sleep(300);
    const press = (action) => {
      const b = [...document.querySelectorAll(`[data-action=${action}]`)].filter(visible).pop();
      if (b) click(b);
    };
    // Never save a field that did not take the text.
    if (clean(field.innerText) !== alt) {
      press("overlay-cancel");
      return false;
    }
    press("overlay-submit");
    const saved = await until(() => clean(getImage()?.getAttribute("alt")) === alt, 5000);
    await sleep(700);
    return Boolean(saved);
  }

  // Caption text, without Medium's "Type caption…" placeholder.
  function captionOf(img) {
    const box = img?.closest("figure")?.querySelector("figcaption");
    if (!box) return "";
    const copy = box.cloneNode(true);
    copy.querySelectorAll(".defaultValue").forEach((el) => el.remove());
    const text = clean(copy.textContent);
    return /^Type caption for image/.test(text) ? "" : text;
  }

  async function fillCaption(getImage, caption) {
    const current = captionOf(getImage());
    if (current) return current === caption;
    click(getImage());
    await sleep(400);
    const find = () => getImage()?.closest("figure")?.querySelector("figcaption");
    if (!find()) return false;
    click(find());
    await sleep(300);
    document.querySelector(EDITOR).focus({ preventScroll: true });
    if (!typeInto(find(), caption)) return false;
    await sleep(1000);
    return captionOf(getImage()) === caption;
  }

  async function run(pics, old) {
    const fresh = () => images().filter((img) => !old.has(id(img)));
    say(`Pictures: waiting for ${pics.length}…`);
    if (!(await settled(fresh, pics.length))) {
      say(`Pictures: expected ${pics.length}, found ${fresh().length}. Nothing filled.`, true);
      return;
    }
    const failed = [];
    const check = (n) => {
      if (fresh().length < pics.length) {
        throw new Error(`picture ${n + 1} disappeared, press Cmd+Z`);
      }
    };
    for (let n = 0; n < pics.length; n++) {
      const { alt, caption } = pics[n];
      const image = () => fresh()[n];
      say(`Pictures: ${n + 1} of ${pics.length}, please don't type…`);
      if (alt && !(await fill(image, alt))) failed.push(`${n + 1} (alt text)`);
      check(n);
      if (caption && !(await fillCaption(image, caption))) failed.push(`${n + 1} (caption)`);
      check(n);
    }
    say(
      failed.length
        ? `Pictures: add by hand for ${failed.join(", ")}.`
        : `Pictures: done, ${pics.length} checked.`,
      true,
    );
  }

  document.addEventListener(
    "paste",
    (event) => {
      const target = event.target.nodeType === 1 ? event.target : event.target.parentElement;
      if (busy || !target?.closest(EDITOR)) return;
      const html = event.clipboardData?.getData("text/html");
      if (!html) return;
      const pics = [...new DOMParser().parseFromString(html, "text/html").images].map((i) => ({
        alt: clean(i.getAttribute("alt")),
        caption: clean(i.closest("figure")?.querySelector("figcaption")?.textContent),
      }));
      if (!pics.some((p) => p.alt || p.caption)) return;
      busy = true;
      run(pics, new Set(images().map(id)))
        .catch((e) => say(`Pictures: stopped (${e.message}).`, true))
        .finally(() => {
          busy = false;
        });
    },
    true,
  );
})();
