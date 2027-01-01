// ==UserScript==
// @name         Medium: paste all topics at once
// @namespace    dotfiles
// @version      1.0.0
// @description  Paste "one, two, three" into Topics and each one is added. Org header lines fill the title and description too.
// @match        https://medium.com/*
// @match        https://*.medium.com/*
// @grant        none
// @run-at       document-idle
// @noframes
// ==/UserScript==

(() => {
  "use strict";

  const MAX_TOPICS = 5;
  const MAX_LENGTH = 25;
  const TITLE = 'textarea[aria-label="Story preview title"]';
  const DESCRIPTION = 'textarea[aria-label="Story preview subtitle"]';

  const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
  const same = (s) => s.normalize("NFKD").toLowerCase().replace(/[^\p{L}\p{N}]/gu, "");
  const onPage = () => /\/submission\/?$/.test(location.pathname);
  const field = () => document.querySelector("input[role=combobox]");
  const options = () => [...document.querySelectorAll("[role=option]")];
  const added = () =>
    [...document.querySelectorAll('button[aria-label^="Remove "]')].map((b) =>
      b.getAttribute("aria-label").slice("Remove ".length),
    );

  let busy = false;

  function say(text, done) {
    let box = document.getElementById("topics-status");
    if (!box) {
      box = document.createElement("div");
      box.id = "topics-status";
      box.style.cssText =
        "position:fixed;left:16px;bottom:16px;z-index:99999;padding:10px 14px;" +
        "border-radius:6px;background:#222;color:#fff;font:14px sans-serif";
      document.body.append(box);
    }
    box.textContent = text;
    clearTimeout(say.timer);
    if (done) say.timer = setTimeout(() => box.remove(), 10000);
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

  // React only notices a value set through the native setter.
  function type(el, text) {
    el.focus();
    const proto = el.tagName === "INPUT" ? HTMLInputElement : HTMLTextAreaElement;
    Object.getOwnPropertyDescriptor(proto.prototype, "value").set.call(el, text);
    el.dispatchEvent(new InputEvent("input", { bubbles: true, data: text, inputType: "insertText" }));
  }

  function click(el) {
    const r = el.getBoundingClientRect();
    const at = { bubbles: true, cancelable: true, clientX: r.x + 9, clientY: r.y + 9 };
    for (const name of ["pointerdown", "mousedown", "pointerup", "mouseup", "click"]) {
      const Kind = name.startsWith("pointer") ? PointerEvent : MouseEvent;
      el.dispatchEvent(new Kind(name, at));
    }
  }

  // "Sci Fi (66)" -> name and story count; "sci-fi (new)" counts as -1.
  function parse(option) {
    const [, name, count] = option.innerText.trim().match(/^(.*?)\s*\(([^()]*)\)$/s) || [];
    if (!name) return { option, name: option.innerText.trim(), count: 0 };
    const unit = { K: 1e3, M: 1e6 }[count.slice(-1).toUpperCase()] || 1;
    return { option, name, count: count === "new" ? -1 : parseFloat(count.replace(/,/g, "")) * unit || 0 };
  }

  // Take the topic people already use ("Sci Fi") before making a new one ("sci-fi").
  async function addTopic(topic) {
    if (!field()) return false;
    type(field(), "");
    await until(() => !options().length, 2000);
    type(field(), topic);
    const find = () =>
      options()
        .map(parse)
        .filter((o) => same(o.name) === same(topic))
        .sort((a, b) => b.count - a.count)[0];
    if (!(await until(find, 5000))) return false;
    await sleep(400);
    const best = find();
    if (!best) return false;
    click(best.option);
    return Boolean(await until(() => added().some((t) => same(t) === same(topic)), 3000));
  }

  async function addTopics(topics) {
    const problems = [];
    for (const topic of topics) {
      if (added().some((t) => same(t) === same(topic))) continue;
      if (added().length >= MAX_TOPICS) {
        problems.push(`${topic} (only ${MAX_TOPICS} allowed)`);
      } else if (topic.length > MAX_LENGTH) {
        problems.push(`${topic} (over ${MAX_LENGTH} characters)`);
      } else {
        say(`Topics: adding ${topic}…`);
        if (!(await addTopic(topic))) problems.push(topic);
      }
    }
    if (field()?.value) type(field(), "");
    return problems;
  }

  // Cut at a word when the text is over Medium's limit.
  function fit(text, max) {
    if (text.length <= max) return text;
    return text.slice(0, max - 1).replace(/\s+\S*$/, "").replace(/[\s,;:.–—-]+$/, "") + "…";
  }

  async function fillText(selector, text, max) {
    const el = document.querySelector(selector);
    if (!el) return false;
    const value = fit(text, max);
    type(el, value);
    await sleep(300);
    el.blur();
    await sleep(700);
    return document.querySelector(selector)?.value === value;
  }

  const header = (text, key) =>
    text.match(new RegExp(`^[ \\t]*#\\+${key}:[ \\t]*(.+)$`, "im"))?.[1].trim() || "";

  async function run(text) {
    const org = /^[ \t]*#\+\w+:/m.test(text);
    const list = org ? header(text, "KEYWORDS") : text;
    const topics = list.split(/[,;\n]/).map((t) => t.trim().replace(/^#/, "")).filter(Boolean);
    const problems = [];
    if (org) {
      const title = header(text, "TITLE");
      const description = header(text, "DESCRIPTION");
      if (title && !(await fillText(TITLE, title, 100))) problems.push("title");
      if (description && !(await fillText(DESCRIPTION, description, 140))) problems.push("description");
    }
    problems.push(...(await addTopics(topics)));
    say(
      problems.length
        ? `Not added: ${problems.join(", ")}.`
        : `Topics: done (${added().join(", ")}).`,
      true,
    );
  }

  document.addEventListener(
    "paste",
    (event) => {
      if (!onPage() || event.target !== field()) return;
      const text = event.clipboardData?.getData("text/plain") || "";
      // A single topic pastes as usual.
      if (!/[,;\n]|#\+\w+:/.test(text.trim())) return;
      event.preventDefault();
      event.stopImmediatePropagation();
      if (busy) return;
      busy = true;
      run(text)
        .catch((e) => say(`Topics: stopped (${e.message}).`, true))
        .finally(() => {
          busy = false;
        });
    },
    true,
  );
})();
