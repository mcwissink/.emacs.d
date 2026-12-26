// ladybug.js --- in-page half of ladybug.el
//
// The body of a function run inside the page by WebDriver "execute script".
// arguments[0] is the operation, arguments[1] its argument object.
//
// "extract" reduces the live, styled DOM to a small fixed vocabulary, which is
// all the Emacs side knows how to draw:
//
//   block  {t:"h",level,c} {t:"p",c} {t:"li",items,ordered,start} {t:"quote",b}
//          {t:"pre",text} {t:"table",rows,head} {t:"img",src,alt,w,h,ref}
//          {t:"hr"} {t:"field",...} {t:"embed",url,kind}
//          any block may carry ids:[...], the #fragment targets it stands for
//   inline "text" or {x:text, b,i,c,s, href,ref} or {btn:ref,x} or {field:{...}}

const KEY = Symbol.for("ladybug");
const S = window[KEY] || (() => {
  const state = { ids: new WeakMap(), els: new Map(), next: 1, changed: performance.now(), changes: 0,
                  doc: Math.random().toString(36).slice(2) };
  Object.defineProperty(window, KEY, { value: state });
  const observer = new MutationObserver(() => { state.changed = performance.now(); state.changes++; });
  const watched = new WeakSet();        // a shadow root has to be watched on its own
  state.watch = root => {
    if (watched.has(root)) return;
    watched.add(root);
    observer.observe(root, { childList: true, subtree: true, characterData: true,
                             // Not class or style: animations never rest.
                             attributeFilter: ["open", "hidden", "disabled", "aria-expanded",
                                               "aria-checked", "aria-selected", "aria-pressed"] });
  };
  state.watch(document);
  return state;
})();

const refOf = el => {
  let id = S.ids.get(el);
  if (!id) {
    id = S.next++;
    S.ids.set(el, id);
    S.els.set(id, new WeakRef(el));
  }
  return id;
};
const byRef = id => {
  const el = S.els.get(id)?.deref();
  return el && el.isConnected ? el : null;
};
const clean = s => (s || "").replace(/\s+/g, " ").trim();

// ---------------------------------------------------------------- cruft

const words = list => new RegExp(`(^|[^a-z])(${list})([^a-z]|$)`, "i");

const CONSENT = words("cookies?|consent|gdpr|ccpa|onetrust|cookiebot|didomi|truste|usercentrics|cmp(box|wrapper)\\w*|qc-cmp2?|sp_message\\w*|privacy-?(banner|notice|popup)");
const CRUFT = words("ads?|advert\\w*|adsbygoogle|ad-?(slot|unit|container|wrapper|banner)|dfp|taboola|outbrain|sponsor(ed)?(-\\w+)?|promo(ted|tion)?|paywall-?prompt|newsletter(-\\w+)?|signup-?(prompt|banner)|social(-?(share|links|bar|media|icons))?|share(-?(bar|buttons?|tools|links|widget))|sharing|sharedaddy|addtoany|addthis|app-?banner|smart-?banner|skip-?(link|nav|to-?content)s?|back-?to-?top|mw-editsection|mw-jump-link|noprint-ad|feedback-?(widget|prompt)|chat-?widget|intercom\\w*");
const RELATED = words("related|recommend(ed|ations?)|read-?(more|next)|more-?(stories|from|articles)|trending|most-?(read|popular)|you-?may|suggested");
const NAVISH = words("nav|navbar|navigation|menu|topbar|breadcrumbs?|toc|sidebar|side-?bar|footer|pagination");
const JUNK_LABEL = /^(share|tweet|pin( it)?|copy link|email|print|save|facebook|twitter|x|linkedin|reddit|whatsapp|pinterest|flipboard|share (on|to|via|this).*|follow( us)?|advertisement|ad|skip( to.*)?|jump to (content|navigation|search)|back to top|¶|#|§|🔗)$/i;

const NEVER = new Set(["SCRIPT", "STYLE", "NOSCRIPT", "TEMPLATE", "HEAD", "META", "LINK",
  "OBJECT", "EMBED", "PARAM", "SOURCE", "TRACK", "CANVAS", "DATALIST", "PROGRESS", "METER",
  "MAP", "AREA", "RT", "RP", "TITLE", "BASE"]);

const nameOf = el => `${el.id || ""} ${typeof el.className === "string" ? el.className : ""}`;

// ------------------------------------------------------------ visibility

const styles = new Map();
const css = el => {
  let s = styles.get(el);
  if (!s) {
    const c = getComputedStyle(el);
    s = { display: c.display, visibility: c.visibility, position: c.position,
          weight: +c.fontWeight || 400, italic: c.fontStyle !== "normal",
          strike: c.textDecorationLine.includes("line-through"),
          cursor: c.cursor, float: c.float, ws: c.whiteSpace, dir: c.flexDirection };
    if (s.position === "absolute" || s.position === "fixed" || c.overflowX !== "visible") {
      s.clipped = /rect\((0|1)px,? (0|1)px,? (0|1)px,? (0|1)px\)/.test(c.clip)
        || /inset\((50|100)%/.test(c.clipPath)
        || (c.overflowX !== "visible" && el.offsetWidth <= 1 && el.offsetHeight <= 1
            && s.display !== "inline" && s.display !== "contents");
    }
    styles.set(el, s);
  }
  return s;
};
const hidden = el => {
  const s = css(el);
  return s.display === "none" || !!s.clipped;
};
const isInline = s => s.display.startsWith("inline") || s.display === "contents"
  || s.display.startsWith("ruby");

const childrenOf = el => {
  if (el.shadowRoot) { S.watch(el.shadowRoot); return el.shadowRoot.childNodes; }
  if (el.tagName === "SLOT") {
    const given = el.assignedNodes();
    if (given.length) return given;
  }
  return el.childNodes;
};

// Cheap measurements over textContent, minus script/style.
const lengths = new Map();
const textLen = el => {
  let n = lengths.get(el);
  if (n === undefined) {
    n = 0;
    for (const c of childrenOf(el)) {
      if (c.nodeType === 3) n += c.data.trim().length;
      else if (c.nodeType === 1 && !NEVER.has(c.tagName) && !hidden(c)) n += textLen(c);
    }
    lengths.set(el, n);
  }
  return n;
};
// innerText and textContent know nothing of web components: the label of a
// <button><slot></slot></button> belongs to the element around the button.
const drawnText = el => {
  let out = "";
  for (const c of childrenOf(el)) {
    if (c.nodeType === 3) out += c.data;
    else if (c.nodeType === 1 && !NEVER.has(c.tagName) && !hidden(c) && css(c).visibility === "visible")
      out += isInline(css(c)) ? drawnText(c) : ` ${drawnText(c)} `;
  }
  return out;
};
const shownText = el => (!el.querySelector("slot") && clean(el.innerText)) || clean(drawnText(el));
// closest(), looking out through shadow roots.
const within = (el, selector) => {
  for (; el; el = el.getRootNode().host) if (el.closest(selector)) return true;
  return false;
};
const linkDensity = el => {
  let n = 0;
  for (const a of el.querySelectorAll("a[href]")) n += textLen(a);
  return n / (textLen(el) || 1);
};

// --------------------------------------------------------------- regions

const landmark = el => {
  const tag = el.tagName, role = el.getAttribute("role");
  if (role === "navigation" || role === "search" || role === "menubar") return "nav";
  if (role === "banner") return "nav";
  if (role === "complementary") return "aside";
  if (role === "contentinfo") return "footer";
  if (tag === "NAV" || tag === "SEARCH") return "nav";
  if (tag === "ASIDE") return "aside";
  if (tag === "HEADER" && !el.closest("main,article,[role=main],section")) return "nav";
  if (tag === "FOOTER" && !el.closest("main,article,[role=main],section")) return "footer";
  return null;
};

// Follow the text down to the smallest element that still holds most of it.
const descend = (root, share) => {
  let el = root;
  const total = el => {
    let n = textLen(el);
    for (const l of el.querySelectorAll("nav,aside,footer,header,[role=navigation]"))
      if (landmark(l) && !l.parentElement.closest("nav,aside,footer,header,[role=navigation]")) n -= textLen(l);
    return n;
  };
  const floor = total(root) * share;
  for (;;) {
    let best = null, most = 0;
    for (const c of el.children) {
      if (NEVER.has(c.tagName) || hidden(c) || landmark(c)) continue;
      const n = total(c);
      if (n > most) { most = n; best = c; }
    }
    if (!best || most < floor || /^(P|UL|OL|DL|TABLE|TBODY|TR|PRE|A|SPAN|FORM)$/.test(best.tagName)) return el;
    el = best;
  }
};

const findMain = () => {
  const all = textLen(document.body);
  const biggest = sel => [...document.querySelectorAll(sel)]
    .filter(e => css(e).display !== "none")
    .sort((a, b) => textLen(b) - textLen(a))[0];
  const main = biggest("main,[role=main]");
  if (main && textLen(main) > Math.min(200, all * 0.2)) return main;
  const article = biggest("article,[itemprop=articleBody]");
  if (article && textLen(article) > all * 0.4) return article;
  return descend(document.body, 0.7);
};

// --------------------------------------------------------------- builder

class Builder {
  constructor() { this.blocks = []; this.run = []; this.ids = []; }
  push(block) {
    if (this.ids.length) { block.ids = this.ids; this.ids = []; }
    this.blocks.push(block);
  }
  text(s, style) {
    const last = this.run[this.run.length - 1];
    const key = JSON.stringify(style);
    if (last && last.key === key && !last.item) last.x += s;
    else this.run.push({ x: s, key, style });
  }
  item(item) { this.run.push({ item }); }
  gap() { this.text(" ", {}); }
  separator() {
    const last = this.run[this.run.length - 1];
    if (last && !(last.x && /^\s*$/.test(last.x) && this.run.length === 1)) this.item({ sep: 1 });
  }
  take() {
    const out = [];
    let space = true;                   // swallow leading whitespace
    for (const r of this.run) {
      if (r.item) {
        if (r.item.sep) {
          while (out.length && typeof out[out.length - 1] === "string" && !out[out.length - 1].trim()) out.pop();
          if (!out.length || out[out.length - 1].sep) continue;
          const last = out[out.length - 1];
          if (typeof last === "string") out[out.length - 1] = last.trimEnd();
          out.push(r.item); space = true; continue;
        }
        out.push(r.item); space = false; continue;
      }
      let x = r.x.replace(/[ \t\r\f\u00a0\u200b\ufeff]*\n[ \t\r\f\u00a0]*/g, "\n").replace(/[ \t\r\f\u00a0]+/g, " ");
      if (space) x = x.replace(/^[ \n]+/, "");
      if (!x) continue;
      space = /[ \n]$/.test(x);
      out.push(Object.keys(r.style).length ? { x, ...r.style } : x);
    }
    this.run = [];
    const blank = i => (typeof i === "string" ? !i.trim() : i.sep || ("x" in i && !i.btn && !i.x.trim()));
    while (out.length && blank(out[out.length - 1])) out.pop();
    while (out.length && blank(out[0])) out.shift();
    return out.map(i => (i.sep ? " · " : i));
  }
  flush() {
    const c = this.take();
    if (c.length) this.push({ t: "p", c });
  }
  done() { this.flush(); return this.blocks; }
}

// Reduce blocks to one inline run, for headings and table cells.
const flatten = blocks => {
  const out = [];
  const add = c => { if (c.length) { if (out.length) out.push(" "); out.push(...c); } };
  for (const b of blocks) {
    if (b.c) add(b.c);
    else if (b.t === "li") for (const it of b.items) add(flatten(it));
    else if (b.t === "quote") add(flatten(b.b));
    else if (b.t === "pre") add([{ x: b.text, c: 1 }]);
    else if (b.t === "table") for (const r of b.rows) for (const c of r) add(c);
    else if (b.t === "field") add([{ field: b }]);
    else if (b.t === "img" && b.alt) add([b.ref ? { x: b.alt, ref: b.ref, href: b.href } : b.alt]);
  }
  return out;
};
const plain = c => clean(c.map(i => (typeof i === "string" ? i : i.x || "")).join(""));

// ---------------------------------------------------------------- walker

const TEXTUAL = /^(text|search|email|url|tel|number|password|date|time|datetime-local|month|week|color|range|file)$/;

const labelOf = el => rawLabel(el).replace(/\s*[:*]+$/, "");
const rawLabel = el => {
  const byId = (el.getAttribute("aria-labelledby") || "").split(/\s+/).filter(Boolean)
    .map(i => el.getRootNode().getElementById?.(i)?.textContent).join(" ");
  const own = [...(el.labels || [])].map(l => {
    const copy = l.cloneNode(true);
    copy.querySelectorAll("input,select,textarea,button,script,style").forEach(e => e.remove());
    return copy.textContent;
  }).join(" ");
  return clean(byId) || clean(own) || clean(el.getAttribute("aria-label"))
    || clean(el.getAttribute("placeholder")) || clean(el.title)
    || clean(el.closest("label")?.innerText) || clean(el.getRootNode().host?.getAttribute("label"))
    || clean((el.getAttribute("autocomplete") || "").replace(/^(on|off)$|^(current|new)-/g, ""))
    || clean((el.name || el.getRootNode().host?.getAttribute("name") || el.id || "").replace(/[_\-[\].]+/g, " "));
};

const fieldOf = el => {
  const tag = el.tagName, role = el.getAttribute("role");
  let kind = tag === "SELECT" ? "select" : tag === "TEXTAREA" ? "textarea"
    : tag === "INPUT" ? el.type : /^(checkbox|switch|menuitemcheckbox)$/.test(role) ? "checkbox"
    : /^(radio|menuitemradio)$/.test(role) ? "radio" : "rich";
  if (kind === "text" && (el.getAttribute("role") === "searchbox" || /^(q|query|search)$/i.test(el.name))) kind = "search";
  const f = { t: "field", ref: refOf(el), kind, label: labelOf(el) };
  if (kind === "password") f.value = "•".repeat(el.value.length);   // never leaves the page
  else if (kind === "select") {
    f.options = [...el.options].map(o => clean(o.label || o.text));
    f.value = [...el.selectedOptions].map(o => clean(o.label || o.text)).join(", ");
    if (el.multiple) f.multiple = 1;
  } else if (kind === "checkbox" || kind === "radio")
    f.on = tag === "INPUT" ? el.checked : el.getAttribute("aria-checked") === "true";
  else if (kind === "rich") f.value = el.innerText;
  else f.value = el.value;
  if (el.list) f.options = [...el.list.options].map(o => o.value).slice(0, 500);
  if (el.required) f.required = 1;
  if (el.disabled || el.readOnly) f.disabled = 1;
  if (el.placeholder && el.placeholder !== f.label) f.hint = clean(el.placeholder);
  if (el.matches(":user-invalid") || el.getAttribute("aria-invalid") === "true")
    f.error = clean(el.validationMessage) || "invalid";
  return f;
};

const imageOf = (el, ctx) => {
  const box = el.getBoundingClientRect();
  const w = Math.round(box.width) || +el.getAttribute("width") || el.naturalWidth || 0;
  const h = Math.round(box.height) || +el.getAttribute("height") || el.naturalHeight || 0;
  const alt = clean(el.alt || el.title);
  const lazy = el.dataset.src || el.dataset.original || el.dataset.lazySrc;
  let src = el.currentSrc || el.src;
  if ((!src || src.startsWith("data:")) && lazy) src = new URL(lazy, document.baseURI).href;
  const math = /math|tex|latex/i.test(nameOf(el));
  if (math) return { math: alt };
  const small = w < 80 || h < 60;
  if (!src || small || /avatar|gravatar|icon|logo|emoji|sprite|badge|pixel|spacer/i.test(`${nameOf(el)} ${src.slice(0, 300)}`) && Math.max(w, h) < 200)
    return { small: alt };
  const img = { t: "img", src, alt, w, h };
  if (ctx.link) { img.ref = ctx.link.ref; img.href = ctx.link.href; }
  return { img };
};

const interactive = "a[href],button,input,select,textarea,summary,[role=button],[role=link],[role=tab],[role=menuitem],[contenteditable=true]";

const extract = opts => {
  if (!document.body) return null;
  const main = findMain();
  const focus = opts.article ? descend(main, 0.6) : main;
  const bodyText = textLen(document.body);
  const wanted = new Set();             // fragments some link points at
  const here = location.href.split("#")[0];
  for (const a of document.querySelectorAll('a[href*="#"]'))
    if (a.hash.length > 1 && a.href.split("#")[0] === here) {
      try { wanted.add(decodeURIComponent(a.hash.slice(1))); } catch { wanted.add(a.hash.slice(1)); }
    }

  const sections = [];
  const cards = [], heads = new Map();
  const more = new Builder(), body = new Builder(), dialogs = new Builder();
  const h1s = [...main.querySelectorAll("h1")].filter(h => !hidden(h) && textLen(h));
  const allH1 = h1s.length ? h1s : [...document.querySelectorAll("h1")].filter(h => !hidden(h) && textLen(h));
  const h1 = allH1.length === 1 ? allH1[0] : null;

  const divert = (kind, el, ctx) => {
    const b = new Builder();
    children(el, { ...ctx, out: b, region: kind, style: {}, link: null });
    const blocks = b.done();
    if (blocks.length)
      sections.push({ kind, label: clean(el.getAttribute("aria-label")).slice(0, 60), blocks });
  };

  const isCruft = (el, ctx) => {
    if (el === main || el === focus || el.contains(main)) return false;
    const name = nameOf(el);
    if (el.tagName === "INS" && /adsbygoogle/.test(name)) return true;
    if (name.length > 1 && textLen(el) < bodyText * 0.4 && !/^(ARTICLE|H[1-6]|CODE|PRE|INPUT|SELECT|TEXTAREA|A)$/.test(el.tagName)) {
      if (CONSENT.test(name)) {
        // Only overlays and page-level chrome: articles about cookies survive.
        if (!main.contains(el) || /fixed|sticky/.test(css(el).position)) return true;
      }
      if (CRUFT.test(name) && !el.querySelector("h1,article")) return true;
    }
    return false;
  };

  const text = (node, ctx) => {
    if (!node.data) return;
    if (node.parentElement && css(node.parentElement).visibility !== "visible") return;
    if (ctx.pre) { ctx.out.text(node.data, ctx.style); return; }
    const own = { ...ctx.style };
    if (ctx.link) Object.assign(own, ctx.link);
    ctx.out.text(/pre/.test(ctx.ws) ? node.data : node.data.replace(/\n/g, " "), own);
  };

  const children = (el, ctx) => {
    const s = css(el);
    // Items laid out side by side read as one line: "author · date · 5 comments".
    const rowish = /flex/.test(s.display) && !/column/.test(s.dir) && !/^(BODY|MAIN|ARTICLE|FORM)$/.test(el.tagName);
    const kids = [...childrenOf(el)];
    if (rowish) {
      const parts = kids.filter(c => c.nodeType === 1 && !NEVER.has(c.tagName) && !hidden(c) && (textLen(c) || c.querySelector("img")));
      if (parts.length > 1 && parts.every(c => textLen(c) < 60 && !c.querySelector("p,ul,ol,table,h1,h2,h3,h4,pre,input,select,textarea,img"))
          && !parts.some(c => /^(H[1-6]|P|UL|OL|TABLE|PRE|INPUT|SELECT|TEXTAREA|IMG)$/.test(c.tagName))) {
        parts.forEach((c, i) => { if (i) ctx.out.separator(); walk(c, { ...ctx, row: true }); });
        return;
      }
    }
    for (const c of kids) {
      if (c.nodeType === 3) text(c, { ...ctx, ws: s.ws });
      else if (c.nodeType === 1) walk(c, ctx);
    }
  };

  const sub = (el, ctx, fn = children) => {
    const b = new Builder();
    fn(el, { ...ctx, out: b, row: false });
    return b.done();
  };

  const table = (el, ctx) => {
    const rows = [...el.rows].filter(r => !hidden(r));
    const cells = rows.reduce((n, r) => Math.max(n, r.cells.length), 0);
    const caption = el.caption && clean(el.caption.textContent);
    const layout = /^(presentation|none)$/.test(el.getAttribute("role")) || el.querySelector("table")
      || cells < 2 || (rows.length < 2 && !el.querySelector("th"))
      || (!el.querySelector("th") && !caption && [...el.querySelectorAll("td")].some(d => textLen(d) > 400 || d.querySelector("h1,h2,h3,ul,ol,form,article")))
      || (!el.querySelector("th") && !el.tHead && !caption && /^0(px)?$/.test(el.getAttribute("cellpadding") || el.getAttribute("border") || ""));
    if (layout) {
      for (const r of rows) {
        ctx.out.flush();
        for (const c of r.cells) {
          if (hidden(c)) continue;
          // A cell with structure stands alone; short ones share a line.
          if (c.querySelector("table,p,ul,ol,h1,h2,h3,pre,form,textarea") || textLen(c) > 300) { ctx.out.flush(); children(c, ctx); ctx.out.flush(); }
          else { ctx.out.gap(); children(c, { ...ctx, row: true }); }
        }
      }
      ctx.out.flush();
      return;
    }
    ctx.out.flush();
    if (caption) ctx.out.push({ t: "p", c: [{ x: caption, b: 1 }] });
    const grid = [], head = [];
    rows.forEach((r, y) => {
      grid[y] ||= [];
      let x = 0;
      for (const c of r.cells) {
        while (grid[y][x]) x++;
        const v = flatten(sub(c, { ...ctx, style: {} }));
        const across = Math.min(c.colSpan || 1, 40), down = Math.min(c.rowSpan || 1, rows.length - y);
        for (let j = 0; j < down; j++)
          for (let i = 0; i < across; i++) (grid[y + j] ||= [])[x + i] = i || j ? [] : v;
        x += across;
      }
      if (r.cells.length && [...r.cells].every(c => c.tagName === "TH")) head.push(y);
    });
    const width = Math.max(0, ...grid.map(r => r.length));
    // Drop columns that hold nothing at all.
    const bodyRows = grid.filter((_, y) => !head.includes(y));
    const keep = [...Array(width).keys()].filter(x => (bodyRows.length ? bodyRows : grid).some(r => r[x]?.length));
    const heads = [], out = [];
    grid.forEach((r, y) => {
      const row = keep.map(x => r[x] || []);
      if (row.some(c => c.length)) { if (head.includes(y)) heads.push(out.length); out.push(row); }
    });
    if (out.length) ctx.out.push({ t: "table", rows: out, head: heads });
  };

  const walk = (el, ctx) => {
    const tag = el.tagName;
    if (NEVER.has(tag)) return;
    const out0 = ctx.out;
    if (el.id && wanted.has(el.id)) out0.ids.push(el.id);
    else if (tag === "A" && el.name && wanted.has(el.name)) out0.ids.push(el.name);
    const s = css(el);
    const role = el.getAttribute("role");

    // Math is typically present twice, visually and for screen readers.
    if (/^math$/i.test(tag) || /\b(katex|mwe-math-element|MathJax)\b/.test(nameOf(el))) {
      const tex = el.querySelector("annotation")?.textContent || el.querySelector("img")?.alt
        || el.getAttribute("alttext") || el.textContent;
      ctx.out.text(` ${clean(tex).replace(/^\{\\(displaystyle|textstyle) (.*)\}$/, "$2")} `, { ...ctx.style, c: 1 });
      return;
    }
    if (hidden(el) && !el.contains(main)) return;
    if (s.visibility !== "visible" && !el.contains(main) && !el.children.length) return;
    if (el.getAttribute("aria-hidden") === "true" && !el.contains(main) && !el.querySelector("img") ) return;
    if (isCruft(el, ctx)) return;

    if (el === main) {
      ctx = { ...ctx, out: opts.article && focus !== main ? new Builder() : body, region: "main" };
      if (el === focus) ctx.out = body;
      children(el, ctx);
      ctx.out.flush();
      return;
    }
    if (el === focus) { children(el, { ...ctx, out: body, region: "main" }); body.flush(); return; }
    if (el === h1) return;

    if ((tag === "DIALOG" || role === "dialog" || role === "alertdialog") && !el.contains(main)) {
      if (!CONSENT.test(nameOf(el) + " " + labelOf(el)) && !/\b(cookies|consent)\b/i.test(el.textContent.slice(0, 600)) && textLen(el)) {
        const b = new Builder();
        children(el, { ...ctx, out: b, region: "dialog", link: null, style: {} });
        const blocks = b.done();
        // An empty shell with a close button is not worth interrupting for.
        if (blocks.some(x => x.t !== "p" || /[a-z\u0080-\uffff]/i.test(plain(x.c.filter(i => !i.btn))))) blocks.forEach(x => dialogs.push(x));
      }
      return;
    }
    if (!el.contains(main)) {
      const mark = landmark(el);
      if (mark && ctx.region !== "dialog" && mark !== ctx.region) {
        // Documentation sites use <aside> for callouts, which are content.
        if (mark === "aside" && ctx.region === "main" && linkDensity(el) < 0.4) {
          ctx.out.flush();
          const b = sub(el, ctx);
          if (b.length) ctx.out.push({ t: "quote", b });
          return;
        }
        if (ctx.region === "main" || ctx.region === "more") { ctx.out.flush(); divert(mark, el, ctx); return; }
      }
      if ((ctx.region === "more" || ctx.region === "main") && !isInline(s) && textLen(el) > 0) {
        const name = nameOf(el);
        if (name.length > 1 && !/^(ARTICLE|H[1-6]|LI|A|BUTTON|TABLE|PRE)$/.test(tag)) {
          if (NAVISH.test(name) && linkDensity(el) > 0.6 && el.querySelectorAll("a[href]").length > 2) {
            ctx.out.flush(); divert(/footer/i.test(name) ? "footer" : "nav", el, ctx); return;
          }
          if (ctx.region === "main" && RELATED.test(name) && linkDensity(el) > 0.5 && textLen(el) < textLen(main) * 0.4) {
            ctx.out.flush(); divert("aside", el, ctx); return;
          }
        }
      }
    }

    const out = ctx.out;
    if (tag === "BR") { out.text("\n", ctx.style); return; }
    if (tag === "HR") { out.flush(); out.push({ t: "hr" }); return; }
    if (tag === "IMG") {
      if (s.visibility !== "visible") return;
      const r = imageOf(el, ctx);
      if (r.img && !ctx.row) { out.flush(); out.push(r.img); }
      else if (r.math) out.text(r.math, { ...ctx.style, c: 1 });
      else if (ctx.link && r.small && !textLen(ctx.link_el)) out.text(r.small, { ...ctx.style, ...ctx.link });
      return;
    }
    if (tag.toLowerCase() === "svg") {
      const t = clean(el.getAttribute("aria-label") || el.querySelector("title")?.textContent);
      if (t && ctx.link && !textLen(ctx.link_el)) out.text(t, { ...ctx.style, ...ctx.link });
      return;
    }
    if (tag === "VIDEO" || tag === "AUDIO") {
      const src = el.currentSrc || el.src || el.querySelector("source")?.src;
      if (src) { out.flush(); out.push({ t: "embed", kind: tag.toLowerCase(), url: src.startsWith("blob:") ? location.href : src, label: labelOf(el) }); }
      return;
    }
    if (tag === "IFRAME") {
      const box = el.getBoundingClientRect();
      if (/^https?:/.test(el.src) && box.width > 200 && box.height > 100
          && !/ads?[.\-/]|doubleclick|googlesyndication|recaptcha|analytics/i.test(el.src)) {
        out.flush(); out.push({ t: "embed", kind: "embed", url: el.src, label: clean(el.title) });
      }
      return;
    }
    const popup = tag === "INPUT" && el.type === "checkbox" && (role === "button" || el.hasAttribute("aria-haspopup"));
    if (popup) {                        // a CSS-only menu
      const label = labelOf(el);
      if (label) { out.gap(); out.item({ btn: refOf(el), x: label, open: el.checked ? 1 : 0 }); out.gap(); }
      return;
    }
    if (tag === "INPUT" || tag === "TEXTAREA" || tag === "SELECT"
        || (el.isContentEditable && !el.parentElement?.isContentEditable)
        || (/^(checkbox|switch|radio|menuitemcheckbox|menuitemradio)$/.test(role) && tag !== "BUTTON")) {
      if (el.type === "hidden") return;
      if (/^(submit|button|reset|image)$/.test(el.type)) {
        out.gap(); out.item({ btn: refOf(el), x: clean(el.value || el.alt || el.getAttribute("aria-label")) || "Submit" }); out.gap();
        return;
      }
      if (tag === "INPUT" && !TEXTUAL.test(el.type) && !/^(checkbox|radio)$/.test(el.type)) return;
      out.flush(); out.push(fieldOf(el));
      return;
    }
    if (tag === "LABEL" && el.control && !hidden(el.control)) {
      // The field shows its own label; keep only the field if it is nested.
      if (el.contains(el.control)) walk(el.control, ctx);
      return;
    }
    if (tag === "LABEL" && !el.control) {   // one that a component ties to its field by script
      const last = out.blocks[out.blocks.length - 1];
      if (last?.t === "field" && last.label && last.label === shownText(el)) return;
    }
    if (tag === "BUTTON" || tag === "SUMMARY" || /^(button|tab|menuitem|option|combobox)$/.test(role) && !el.querySelector("input")) {
      const label = shownText(el).slice(0, 120) || clean(el.getAttribute("aria-label") || el.title);
      if (!label || (JUNK_LABEL.test(label) && !within(el, "form,[role=dialog],dialog"))) return;
      const item = { btn: refOf(el), x: label };
      const open = tag === "SUMMARY" ? (el.parentElement.open ? "true" : "false") : el.getAttribute("aria-expanded");
      if (open) item.open = open === "true" ? 1 : 0;
      if (el.getAttribute("aria-selected") === "true" || el.getAttribute("aria-pressed") === "true") item.on = 1;
      if (el.disabled) item.disabled = 1;
      if (tag === "SUMMARY") out.flush();
      out.gap(); out.item(item); out.gap();
      if (tag === "SUMMARY") out.flush();
      return;
    }
    if (tag === "A" && el.hasAttribute("href")) {
      const label = clean(el.textContent) || clean(drawnText(el));
      if (label ? JUNK_LABEL.test(label) && label.toLowerCase() !== "x" || CRUFT.test(nameOf(el)) && /skip|jump/i.test(nameOf(el))
                : !el.querySelector("img,svg") && !el.getAttribute("aria-label")) return;
      const link = { ref: refOf(el), href: el.href };
      // In a card the headline is the link; the rest only belongs to it.
      if (el.querySelector("h1,h2,h3,h4,h5,h6,[role=heading]")) link.dim = 1;
      if (!label && el.href.split("#")[0] === here && el.hash) return;   // heading anchors
      if (!label && !el.querySelector("img,svg,picture")) {   // an empty link stretched over a card
        for (let p = el.parentElement, i = 0; p && i < 3 && p !== main; p = p.parentElement, i++) {
          const h = p.querySelector("h1,h2,h3,h4,h5,h6");
          if (h && !h.querySelector("a[href]")) { cards.push([h, link]); return; }
        }
      }
      if (!isInline(s)) out.flush();
      if (!label && el.getAttribute("aria-label") && !el.querySelector("img"))
        out.text(clean(el.getAttribute("aria-label")), { ...ctx.style, ...link });
      else children(el, { ...ctx, link, link_el: el });
      if (!isInline(s) && !ctx.row) out.flush();
      return;
    }

    if (tag === "PRE" || (s.ws === "pre" && s.display === "block" && el.querySelector("code"))) {
      out.flush();
      const code = el.innerText.replace(/\n+$/, "").replace(/^\n+/, "");
      const lines = code.split("\n");     // highlighters often double every newline
      const doubled = lines.length > 2 && lines.every((l, i) => i % 2 === 0 || !l.trim());
      if (code.trim()) out.push({ t: "pre", text: doubled ? lines.filter((_, i) => i % 2 === 0).join("\n") : code });
      return;
    }
    const level = /^H[1-6]$/.test(tag) ? +tag[1] : role === "heading" ? +el.getAttribute("aria-level") || 2 : 0;
    if (level) {
      out.flush();
      const link = ctx.link && { ...ctx.link };
      if (link) delete link.dim;
      const c = flatten(sub(el, { ...ctx, link, style: {} }).filter(b => b.t !== "img"));
      if (plain(c)) { const h = { t: "h", level, c }; heads.set(el, h); out.push(h); }
      return;
    }
    if (tag === "UL" || tag === "OL" || tag === "MENU" || role === "list") {
      const lis = [...childrenOf(el)].filter(c => c.nodeType === 1 && !NEVER.has(c.tagName) && !hidden(c) && textLen(c));
      if (lis.length > 1 && lis.every(c => textLen(c) < 40 && !c.querySelector("ul,ol,p,table,h1,h2,h3,h4,input,select,textarea"))
          && ((/flex/.test(s.display) && !/column/.test(s.dir)) || lis.every(c => /^inline/.test(css(c).display) || css(c).float !== "none"))) {
        out.flush();
        lis.forEach((c, i) => { if (i) out.separator(); children(c, { ...ctx, row: true }); });
        out.flush();
        return;
      }
      const items = [];
      for (const c of childrenOf(el)) {
        if (c.nodeType !== 1 || NEVER.has(c.tagName) || hidden(c) || isCruft(c, ctx)) continue;
        const b = new Builder();
        if (c.id && wanted.has(c.id)) b.ids.push(c.id);
        if (c.tagName === "LI") children(c, { ...ctx, out: b, row: false }); else walk(c, { ...ctx, out: b, row: false });
        const blocks = b.done();
        if (blocks.length) items.push(blocks);
      }
      if (!items.length) return;
      out.flush();
      if (items.length === 1 && tag !== "OL" && el.parentElement?.tagName !== "LI" && items[0].every(b => b.t === "p" && plain(b.c).length < 60)) {
        items[0].forEach(b => out.push(b));   // a list of one is a tag or a label
        return;
      }
      const block = { t: "li", items };
      if (tag === "OL") { block.ordered = 1; block.start = el.start || 1; }
      out.push(block);
      return;
    }
    if (tag === "DT") { out.flush(); children(el, { ...ctx, style: { ...ctx.style, b: 1 } }); out.flush(); return; }
    if (tag === "BLOCKQUOTE" || tag === "DD") {
      out.flush();
      const b = sub(el, ctx);
      if (b.length) out.push({ t: tag === "DD" ? "dd" : "quote", b });
      return;
    }
    if (tag === "TABLE") { table(el, ctx); return; }
    if (tag === "LEGEND") { out.flush(); children(el, { ...ctx, style: { b: 1 } }); out.flush(); return; }
    if (tag === "FIGCAPTION") { out.flush(); children(el, { ...ctx, style: { i: 1 } }); out.flush(); return; }

    const style = { ...ctx.style };
    if (/^(CODE|KBD|SAMP|TT|VAR)$/.test(tag)) style.c = 1;
    if (s.weight >= 600 && textLen(el)) style.b = 1; else if (s.weight < 600) delete style.b;
    if (s.italic) style.i = 1;
    if (s.strike) style.s = 1;
    let next = { ...ctx, style };
    // No semantics, but the page says it can be clicked.
    if (s.cursor === "pointer" && !ctx.link && textLen(el) && textLen(el) < 200 && !el.querySelector(interactive)
        && !el.closest("label") && el.parentElement && css(el.parentElement).cursor !== "pointer")
      next = { ...next, link: { ref: refOf(el) }, link_el: el };
    if (tag === "SUP" && textLen(el) && !ctx.link && !el.querySelector("a")) out.text("^", style);
    if (isInline(s) || (ctx.row && !el.querySelector("p,ul,ol,table,h1,h2,h3,pre"))) {
      const boxy = s.display !== "inline" && s.display !== "contents";
      if (boxy) out.gap();
      children(el, next);
      if (boxy) out.gap();
    } else {
      out.flush();
      children(el, next);
      out.flush();
    }
  };

  walk(document.body, { out: main === document.body ? body : more, region: main === document.body ? "main" : "more", style: {}, link: null });
  if (main === document.body) body.flush();
  for (const [h, link] of cards) {
    const block = heads.get(h);
    if (block) block.c = block.c.map(i => (typeof i === "string" ? { x: i, ...link } : "ref" in i || i.btn ? i : { ...i, ...link }));
  }
  const rest = more.done();
  if (rest.length) sections.push({ kind: "more", label: "", blocks: rest });

  const meta = (...names) => {
    for (const n of names) {
      const v = clean(document.querySelector(`meta[property="${n}"],meta[name="${n}"],meta[itemprop="${n}"]`)?.content);
      if (v) return v;
    }
    return "";
  };
  const count = blocks => JSON.stringify(blocks).split('"href":').length - 1;
  for (const x of sections) x.links = count(x.blocks);
  const author = meta("author", "article:author");
  return {
    title: clean(h1?.innerText) || meta("og:title") || clean(document.title) || location.href,
    name: clean(document.title),
    author: /^https?:/.test(author) ? "" : author,
    date: meta("article:published_time", "datePublished", "date").slice(0, 10),
    main: body.done(), dialog: dialogs.done(), sections,
    size: textLen(main),
  };
};

// ------------------------------------------------------------ operations

const fire = (el, type, C = Event, init = {}) =>
  el.dispatchEvent(new C(type, { bubbles: true, cancelable: true, composed: true, ...init }));

const setValue = (el, value) => {
  el.focus();
  if (el.isContentEditable) {
    getSelection().selectAllChildren(el);
    if (!document.execCommand("insertText", false, value)) {
      el.textContent = value;
      fire(el, "input", InputEvent, { data: value, inputType: "insertText" });
    }
    return;
  }
  const proto = el.tagName === "TEXTAREA" ? HTMLTextAreaElement : HTMLInputElement;
  // The native setter, so frameworks that shadow .value notice the change.
  Object.getOwnPropertyDescriptor(proto.prototype, "value").set.call(el, value);
  fire(el, "input", InputEvent, { data: value, inputType: "insertText" });
  fire(el, "change");
};

const formOf = el => el.form || el.closest("form");

// What Enter does in a browser: the page hears the key first, and a form of
// several fields without a submit button is left to the page's own scripts.
// Submitting such a form regardless could put a password in the address.
const submit = el => {
  const form = formOf(el);
  const buttons = form ? [...form.elements].filter(b => /^(submit|image)$/.test(b.type)) : [];
  if (!(el.tagName === "TEXTAREA" && buttons.length)) {
    const key = t => fire(el, t, KeyboardEvent, { key: "Enter", code: "Enter", keyCode: 13, which: 13 });
    const go = key("keydown") && key("keypress");
    key("keyup");
    if (!go) return;
  }
  if (!form) return;
  const button = buttons.find(b => !b.disabled);
  if (button) button.click();
  else if (!buttons.length && [...form.elements].filter(e => e.tagName === "INPUT"
             && !/^(hidden|checkbox|radio|button|reset|file|color|range)$/.test(e.type)).length < 2)
    form.requestSubmit();
};

// What the browser would complain about in a bubble we cannot see.
const invalid = el => {
  const form = formOf(el);
  if (!form || form.noValidate) return null;
  const bad = [...form.elements].find(e => e.willValidate && !e.validity.valid);
  return bad ? { invalid: `${labelOf(bad)}: ${bad.validationMessage || "not valid"}` } : null;
};

const later = fn => { S.changed = performance.now(); setTimeout(fn, 0); return { ok: 1 }; };

const [op, arg] = arguments;
if (/^(click|set|submit)$/.test(op)) S.changes = 0;   // so that "status" tells the effect
switch (op) {
  case "status":
  case "extract": {
    const r = {
      doc: S.doc, url: location.href, ready: document.readyState, type: document.contentType,
      quiet: Math.round(performance.now() - S.changed), changes: S.changes, secure: isSecureContext,
      failed: document.URL.startsWith("about:error") ? clean(document.body?.innerText).slice(0, 300) : "",
    };
    if (op === "extract") r.page = extract(arg);
    return JSON.stringify(r);
  }
  case "click": {
    const el = byRef(arg.ref);
    if (!el) return { gone: 1 };
    if (/^(submit|image)$/.test(el.type) && el.form && !el.formNoValidate) {
      const bad = invalid(el);
      if (bad) return bad;
    }
    if (el.tagName === "A") el.removeAttribute("target");   // stay in this tab
    return later(() => {
      el.scrollIntoView({ block: "center" });
      if (el.tagName !== "A")
        for (const [t, C] of [["pointerdown", PointerEvent], ["mousedown", MouseEvent], ["pointerup", PointerEvent], ["mouseup", MouseEvent]])
          fire(el, t, C, { button: 0, view: window, pointerType: "mouse" });
      el.click ? el.click() : fire(el, "click", MouseEvent);
    });
  }
  case "set": {
    const el = byRef(arg.ref);
    if (!el) return { gone: 1 };
    if (el.tagName === "SELECT") {
      [...el.options].forEach((o, i) => { o.selected = arg.indices.includes(i); });
      fire(el, "input"); fire(el, "change");
    } else setValue(el, arg.value);
    if (arg.submit) return invalid(el) || later(() => submit(el));
    S.changed = performance.now();
    return { ok: 1 };
  }
  case "submit": {
    const el = byRef(arg.ref);
    return el ? invalid(el) || later(() => submit(el)) : { gone: 1 };
  }
  case "storage": {
    const items = [];
    try {
      let size = 0;
      for (let i = 0; i < localStorage.length; i++) {
        const k = localStorage.key(i), v = localStorage.getItem(k);
        // Logins are small; caches are not worth carrying around.
        if (k.length + v.length < 20000 && (size += k.length + v.length) < 200000) items.push([k, v]);
      }
    } catch {}
    return { origin: location.origin, items };
  }
  case "forget":
    try { localStorage.clear(); sessionStorage.clear(); } catch {}
    return null;
  case "element": return byRef(arg.ref);
  case "search": {
    const el = [...document.querySelectorAll("input[type=search],[role=searchbox],[role=search] input,form[action*=search] input,input[name=q],input[name=query],input[name=search]")]
      .find(e => /^(search|text)$/.test(e.type));
    return el ? { ref: refOf(el), label: labelOf(el) } : null;
  }
}
return null;
