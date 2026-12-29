// foxel-live.js --- in-page half of foxel-live.el
//
// The body of a function run inside the page by WebDriver "execute script".
// arguments[0] is the operation, arguments[1] its argument object.
//
// "frame" paints the viewport into a grid of character cells.  A style sheet
// first gives all text one monospaced font whose characters are exactly one
// cell, so the page lays itself out for the grid; then the boxes, texts and
// pictures in view are painted in the order the browser would paint them.
// Pictures only leave a note: Emacs cuts them out of a screenshot.

const KEY = Symbol.for("foxel-live");
const L = window[KEY] || (() => {
  const state = { doc: window[Symbol.for("foxel")]?.doc || Math.random().toString(36).slice(2), dirty: true, seq: 0, last: "", at: 0,
                  ids: new WeakMap(), next: 1, watched: new WeakSet(), sheet: null, metrics: "" };
  Object.defineProperty(window, KEY, { value: state });
  const stir = () => { state.dirty = true; };
  const observer = new MutationObserver(stir);
  state.watch = root => {
    if (state.watched.has(root)) return;
    state.watched.add(root);
    observer.observe(root, { childList: true, subtree: true, characterData: true, attributes: true });
    // Neither scrolling nor what a field holds is a mutation.
    for (const type of ["scroll", "input", "change", "load", "focusin", "focusout", "transitionend",
                        "animationend", "mouseover", "toggle"])
      root.addEventListener(type, stir, { capture: true, passive: true });
  };
  state.watch(document);
  document.addEventListener("selectionchange", stir);
  window.addEventListener("resize", stir);
  return state;
})();

const clean = s => (s || "").replace(/\s+/g, " ").trim();

// ----------------------------------------------------------------- font

const ICONS = '[class*="icon" i],[class*="glyph" i],[class*="symbol" i],[class^="fa-"],[class*=" fa-"],.fa,.fas,.far,.fab';
const ICON_FONT = /icon|awesome|symbol|glyph/i;

const roots = root => {
  const sheets = root.adoptedStyleSheets;
  if (![...sheets].includes(L.sheet)) root.adoptedStyleSheets = [...sheets, L.sheet];
  L.watch(root);
};
const setFont = (cw, ch) => {
  const metrics = `${cw}/${ch}`;
  if (!L.sheet || L.metrics !== metrics) {
    const pen = document.createElement("canvas").getContext("2d");
    pen.font = "100px monospace";
    const size = cw * 100 / pen.measureText("M").width;
    // Constructed, because a content security policy may forbid <style>; the
    // IDs outweigh whatever the site itself calls important.
    L.sheet = L.sheet || new window.CSSStyleSheet();
    L.sheet.replaceSync(`
      :is(*, #x#x#x#x):not(${ICONS}) { font-family: monospace !important; font-variant-ligatures: none !important; }
      :is(*, #x#x#x#x) { font-size: ${size}px !important; line-height: ${ch}px !important;
        letter-spacing: 0 !important; word-spacing: 0 !important; text-indent: 0 !important;
        font-stretch: normal !important; font-size-adjust: none !important; hyphens: manual !important;
        text-align-last: auto !important; scrollbar-width: none !important; }
      :is(p, div, li, td, #x#x#x#x) { text-justify: none !important; }`);
    L.metrics = metrics;
    L.dirty = true;
  }
  roots(document);
};

// --------------------------------------------------------------- colours

const colours = L.colours || (L.colours = new Map());
const colour = text => {
  let c = colours.get(text);
  if (c) return c;
  const m = /^rgba?\(([\d.]+), ([\d.]+), ([\d.]+)(?:, ([\d.]+))?\)$/.exec(text);
  if (m) c = [+m[1], +m[2], +m[3], m[4] === undefined ? 1 : +m[4]];
  else {                                // oklch() and friends: let the browser work it out
    const canvas = document.createElement("canvas");
    canvas.width = canvas.height = 1;
    const pen = canvas.getContext("2d");
    pen.fillStyle = "rgba(0,0,0,0)";
    pen.fillStyle = text;
    pen.fillRect(0, 0, 1, 1);
    const d = pen.getImageData(0, 0, 1, 1).data;
    c = [d[0], d[1], d[2], d[3] / 255];
  }
  if (colours.size > 5000) colours.clear();
  colours.set(text, c);
  return c;
};
const mix = (under, c, a) => {
  if (a >= 0.996) return (Math.round(c[0]) << 16) | (Math.round(c[1]) << 8) | Math.round(c[2]);
  const f = (u, o) => Math.round(u + (o - u) * a);
  return (f(under >> 16, c[0]) << 16) | (f((under >> 8) & 255, c[1]) << 8) | f(under & 255, c[2]);
};
const hex = n => "#" + n.toString(16).padStart(6, "0");

// ------------------------------------------------------------ characters

const WIDE = /[\u1100-\u115f\u2e80-\u303e\u3041-\ua4cf\uac00-\ud7a3\uf900-\ufaff\ufe30-\ufe6f\uff00-\uff60\uffe0-\uffe6\u{1f300}-\u{1faff}\u{20000}-\u{3fffd}]/u;
const JOINS = /^[\p{M}\u200b-\u200f\u2060\ufe00-\ufe0f\ufeff]$/u;
const PICTORIAL = /\p{Emoji_Presentation}|\p{Extended_Pictographic}\ufe0f|[\ue000-\uf8ff]/u;
const cells = s => {                    // -> [character, width] for each cell
  const out = [];
  for (const c of s) {
    if (JOINS.test(c)) { if (out.length && c !== "\u200b" && c !== "\ufeff") out[out.length - 1][0] += c; }
    else out.push([c, WIDE.test(c) ? 2 : 1]);
  }
  return out;
};

// ------------------------------------------------------------------ grid

const BOLD = 1, ITALIC = 2, STRIKE = 4, UNDER = 8;

class Grid {
  constructor(cols, rows, cw, ch, ground) {
    Object.assign(this, { cols, rows, cw, ch });
    const n = cols * rows;
    this.text = new Array(n).fill("");  // "" is empty, null the right half of a wide character
    this.fg = new Int32Array(n);
    this.bg = new Int32Array(n).fill(ground);
    this.flags = new Uint8Array(n);
    this.item = new Int32Array(n);
    this.run = new Int32Array(n);       // which text a cell belongs to
    this.pic = new Uint8Array(n);       // and if so, which place of the page it shows:
    this.x = new Float32Array(n);
    this.y = new Float32Array(n);
    this.under = new Int32Array(n).fill(-1);
    this.over = new Int32Array(n).fill(-1);
    this.runs = 0;
  }
  clear(i) {
    this.text[i] = ""; this.flags[i] = 0; this.item[i] = 0; this.run[i] = 0; this.pic[i] = 0;
    this.under[i] = this.over[i] = -1;
  }
  span(from, to, size, max) {           // the cells mostly covered, but at least one
    const a = Math.round(from / size), b = Math.max(a + 1, Math.round(to / size));
    return [Math.max(0, a), Math.min(max, b)];
  }
  fill(box, c, a) {
    const { cols, cw, ch } = this;
    const [r0, r1] = this.span(box.top, box.bottom, ch, this.rows);
    const [c0, c1] = this.span(box.left, box.right, cw, cols);
    for (let r = r0; r < r1; r++) for (let i = r * cols + c0, e = r * cols + c1; i < e; i++) {
      this.bg[i] = mix(this.bg[i], c, a);
      if (a > 0.9) this.clear(i);
      else if (this.text[i]) this.fg[i] = mix(this.fg[i], c, a);
    }
  }
  rule(which, y, left, right, c, a) {
    const r = Math.min(this.rows - 1, Math.max(0, Math.floor(y / this.ch)));
    const [c0, c1] = this.span(left, right, this.cw, this.cols);
    for (let i = r * this.cols + c0, e = r * this.cols + c1; i < e; i++)
      this[which][i] = mix(this.bg[i], c, a);
  }
  bar(x, top, bottom, c, a) {
    const k = Math.min(this.cols - 1, Math.max(0, Math.floor(x / this.cw)));
    const [r0, r1] = this.span(top, bottom, this.ch, this.rows);
    for (let r = r0; r < r1; r++) {
      const i = r * this.cols + k;
      if (this.text[i] || this.pic[i]) continue;
      this.text[i] = "│"; this.fg[i] = mix(this.bg[i], c, a); this.flags[i] = 0;
    }
  }
  free(r, c, n) {
    if (r < 0 || r >= this.rows) return false;
    for (let i = r * this.cols + Math.max(0, c), e = r * this.cols + Math.min(this.cols, c + n); i < e; i++)
      if (this.run[i]) return false;
    return true;
  }
  // Put STRING where BOX is.  Cells are coarser than pixels, so a text may
  // step aside by one cell rather than hide another it does not touch.
  put(string, box, clip, look) {
    const { cw, ch, cols } = this, list = cells(string), width = list.reduce((n, x) => n + x[1], 0);
    const middle = (box.top + box.bottom) / 2;
    if (middle < clip.top || middle > clip.bottom) return;
    let row = Math.floor(middle / ch), col = Math.round(box.left / cw);
    if (!this.free(row, col, width)) {
      const lean = middle / ch - row > 0.5 ? 1 : -1;
      if (this.free(row, col + 1, width)) col++;
      else if (this.free(row + lean, col, width)) row += lean;
      else if (this.free(row - lean, col, width)) row -= lean;
    } else if (box.left / cw - col > -0.25 && !look.glued && col > 0 && this.run[row * cols + col - 1]
               && this.free(row, col, width + 1)) col++;   // a margin too thin for a cell
    if (row < 0 || row >= this.rows) return;
    const run = ++this.runs;
    let last = -1, k = col;
    for (const [c, w] of list) {
      const x = (k + w / 2) * cw;
      if (k >= 0 && k + w <= cols && x >= clip.left && x <= clip.right + cw * 0.3) {
        const i = row * cols + k;
        for (let j = 0; j < w; j++) {
          this.text[i + j] = j ? null : c;
          this.fg[i + j] = mix(this.bg[i + j], look.colour, look.alpha);
          this.flags[i + j] = look.flags;
          this.item[i + j] = look.item; this.run[i + j] = run; this.pic[i + j] = 0;
        }
        last = i;
      } else if (last >= 0) {
        if (clip.dots) this.text[last] = "…";
        break;
      }
      k += w;
    }
    return [row, col];
  }
  picture(box, item, ghost) {
    // A see-through canvas over the whole page, waiting for its confetti.
    if (ghost && this.runs) return;
    const { cw, ch, cols } = this;
    if (box.bottom - box.top < ch * 3.4 && box.right - box.left < cw * 12) { this.icon(box, item); return; }
    const a = Math.max(0, Math.floor(box.top / ch)), b = Math.min(this.rows, Math.ceil(box.bottom / ch));
    const l = Math.max(0, Math.floor(box.left / cw)), m = Math.min(cols, Math.ceil(box.right / cw));
    for (let r = a; r < b; r++) {
      const high = (Math.min(box.bottom, (r + 1) * ch) - Math.max(box.top, r * ch)) / ch;
      if (high < 0.25) continue;
      for (let k = l; k < m; k++) {
        const wide = (Math.min(box.right, (k + 1) * cw) - Math.max(box.left, k * cw)) / cw, i = r * cols + k;
        if (wide < 0.3 || (this.text[i] !== "" && (wide < 0.8 || high < 0.8))) continue;
        this.clear(i);
        this.pic[i] = 1; this.item[i] = item; this.x[i] = k * cw; this.y[i] = r * ch;
      }
    }
  }
  // Text moves by up to half a cell to fit the grid, and icons beside it move
  // likewise: their cells show the place around the icon, not that of the cell.
  icon(box, item) {
    const { cw, ch, cols, rows } = this, x = (box.left + box.right) / 2, y = (box.top + box.bottom) / 2;
    const high = Math.max(1, Math.ceil((box.bottom - box.top) / ch - 0.3)), wide = Math.max(1, Math.ceil((box.right - box.left) / cw - 0.3));
    const r0 = high === 1 ? Math.floor(y / ch) : Math.round(y / ch - high / 2), k0 = Math.round(x / cw - wide / 2);
    const run = ++this.runs;
    for (let r = Math.max(0, r0); r < Math.min(rows, r0 + high); r++)
      for (let k = Math.max(0, k0); k < Math.min(cols, k0 + wide); k++) {
        const i = r * cols + k;
        if (this.text[i] !== "" && this.text[i] !== "│") continue;
        this.clear(i);
        this.pic[i] = 1; this.item[i] = item; this.run[i] = run;
        this.x[i] = Math.max(0, x + (k - k0 - wide / 2) * cw); this.y[i] = Math.max(0, y + (r - r0 - high / 2) * ch);
      }
  }
}

// ----------------------------------------------------------------- paint

const ROLES = /^(button|link|tab|menuitem\w*|option|checkbox|radio|switch|combobox|textbox|searchbox|treeitem|slider)$/;
const PICTURES = new Set(["IMG", "SVG", "CANVAS", "VIDEO", "IFRAME", "EMBED", "OBJECT", "METER", "PROGRESS", "MATH"]);
const SKIP = new Set(["SCRIPT", "STYLE", "NOSCRIPT", "TEMPLATE", "HEAD", "META", "LINK", "TITLE", "BR", "WBR", "SOURCE",
                      "TRACK", "PARAM", "DATALIST", "OPTION", "OPTGROUP"]);

const editable = el => el && (el.isContentEditable || el.tagName === "TEXTAREA"
  || (el.tagName === "INPUT" && !/^(button|submit|reset|image|checkbox|radio|file|range|color|hidden)$/.test(el.type)));
const focused = () => {
  let el = document.activeElement;
  while (el?.shadowRoot?.activeElement) el = el.shadowRoot.activeElement;
  return el;
};

const paint = ({ cols, rows, cw, ch, graphics }) => {
  const width = innerWidth, height = innerHeight;
  const items = [], itemIndex = new Map(), pictures = [];
  let moving = 0, caret = null;
  const active = focused();
  const range = document.createRange();

  const itemOf = (el, s, parent) => {
    const tag = el.tagName, role = el.getAttribute("role") || "";
    const type = tag === "A" && el.href ? "link" : editable(el) && !(el.isContentEditable && el.parentElement?.isContentEditable) ? "field"
      : /^(BUTTON|SUMMARY|SELECT|INPUT|LABEL)$/.test(tag) || ROLES.test(role)
        || (s.cursor === "pointer" && !parent) ? "button" : null;
    if (!type || el.isContentEditable && type !== "field" && type !== "link") return parent;
    if (!itemIndex.has(el)) {
      if (!L.ids.has(el)) L.ids.set(el, L.next++);
      const item = { id: L.ids.get(el), type, label: "" };
      item.name = () => clean(el.getAttribute("aria-label") || el.title || el.placeholder || el.alt
                              || el.textContent.slice(0, 200)).slice(0, 80);
      if (type === "link") item.href = String(el.href?.baseVal ?? el.href);
      items.push(item);
      itemIndex.set(el, items.length);
    }
    return itemIndex.get(el);
  };

  // Scrolled away containers are skipped, except around things fixed in view.
  const keep = new Set();
  for (const x of [0.02, 0.3, 0.6, 0.98]) for (const y of [0.01, 0.06, 0.5, 0.94, 0.99])
    for (let el = document.elementFromPoint(width * x, height * y), fixed = false; el; el = el.parentElement || el.getRootNode().host) {
      if (keep.has(el)) break;
      if (!fixed) { const p = getComputedStyle(el).position; fixed = p === "fixed" || p === "sticky"; }
      if (fixed) keep.add(el);
    }

  const layer = z => ({ z, base: [], flow: [], kids: [] });
  const meet = (a, b) => ({ left: Math.max(a.left, b.left), top: Math.max(a.top, b.top),
                            right: Math.min(a.right, b.right), bottom: Math.min(a.bottom, b.bottom), dots: a.dots });
  const some = b => b.right > b.left && b.bottom > b.top;

  const texts = (node, el, s, ctx) => {
    let data = node.data;
    if (!/\S/.test(data)) return;
    range.selectNodeContents(node);
    const all = range.getBoundingClientRect();
    if (all.bottom < ctx.clip.top || all.top > ctx.clip.bottom || all.right < ctx.clip.left - cw || all.left > ctx.clip.right) return;
    let c = colour(s.webkitTextFillColor || s.color), alpha = c[3] * ctx.alpha;
    if (c[3] < 0.05 && /text/.test(s.backgroundClip)) { c = colour(getComputedStyle(el.parentElement).color); alpha = c[3] * ctx.alpha; }
    if (alpha < 0.05) return;
    const look = { colour: c, alpha, item: ctx.item,
                   flags: (+s.fontWeight >= 600 ? BOLD : 0) | (s.fontStyle !== "normal" ? ITALIC : 0)
                     | (ctx.lines.includes("line-through") ? STRIKE : 0) | (ctx.lines.includes("underline") ? UNDER : 0) };
    const icon = ICON_FONT.test(s.fontFamily);
    const change = { uppercase: x => x.toUpperCase(), lowercase: x => x.toLowerCase(),
                     capitalize: x => x.replace(/^\P{L}*\p{L}/u, y => y.toUpperCase()) }[s.textTransform] || (x => x);
    const out = (string, box, glued) => {
      if (icon || PICTORIAL.test(string)) {
        const at = meet(box, ctx.clip);
        if (graphics && some(at)) { pictures.push(string); ctx.layer.flow.push(g => g.picture(at, look.item)); return; }
        if (icon) return;
      }
      ctx.layer.flow.push(g => g.put(string, box, ctx.clip, glued ? { ...look, glued } : look));
    };
    const words = [];
    for (const m of data.matchAll(/\S+/g)) words.push(m);
    const rect = m => { range.setStart(node, m.index); range.setEnd(node, m.index + m[0].length); return range.getBoundingClientRect(); };
    let i = 0;
    if (words.length > 40) {            // find the first in view by halving
      let hi = words.length;
      while (i < hi) { const mid = (i + hi) >> 1; if (rect(words[mid]).bottom < ctx.clip.top) i = mid + 1; else hi = mid; }
    }
    let run = null;                     // words of one line go together
    const done = () => { if (run) out(run.text, run, run.glued); run = null; };
    for (; i < words.length; i++) {
      const m = words[i], b = rect(m), word = change(m[0]);
      if (b.top > ctx.clip.bottom && words.length > 40) break;
      if (!b.width) continue;
      if (b.height > ch * 1.6 && m[0].length > 1) {   // broken across lines
        done();
        let piece = "", box = null;
        for (let k = 0; k < m[0].length; k++) {
          range.setStart(node, m.index + k); range.setEnd(node, m.index + k + 1);
          const r = range.getBoundingClientRect();
          if (box && Math.abs(r.top - box.top) > ch / 2) { out(piece, box); piece = ""; box = null; }
          piece += m[0][k];
          box = box ? { left: box.left, top: box.top, right: r.right, bottom: box.bottom } : r;
        }
        if (box) out(piece, box);
        continue;
      }
      const picture = PICTORIAL.test(word);
      if (run && !picture && !run.picture && Math.abs(b.top - run.top) < 2 && Math.abs(b.left - run.right - cw) < 1.5) {
        run.text += " " + word; run.right = b.right;
      } else {
        done();
        run = { text: word, left: b.left, top: b.top, right: b.right, bottom: b.bottom, picture,
                glued: m.index === 0 && s.display === "inline" };
      }
    }
    done();
  };

  const inner = (box, s) => ({ left: box.left + parseFloat(s.borderLeftWidth) + parseFloat(s.paddingLeft),
                               top: box.top + parseFloat(s.borderTopWidth) + parseFloat(s.paddingTop),
                               right: box.right - parseFloat(s.borderRightWidth), bottom: box.bottom });

  const field = (el, s, box, ctx) => {
    const area = el.tagName === "TEXTAREA", at = inner(box, s), clip = { ...meet(at, ctx.clip), dots: false };
    let value = el.tagName === "SELECT" ? `${clean(el.selectedOptions[0]?.label)} ▾`
      : el.type === "file" ? [...el.files].map(f => f.name).join(", ") || "Choose a file"
      : /^(button|submit|reset)$/.test(el.type) ? el.value || el.type
      : el.type === "password" ? "•".repeat(el.value.length) : el.value;
    const empty = !value;
    if (empty) value = el.placeholder || "";
    let c = colour(s.color), alpha = c[3] * ctx.alpha * (empty ? 0.55 : 1);
    const look = { colour: c, alpha, flags: 0, item: ctx.item };
    let lines;
    if (area) {
      const wide = Math.max(1, Math.floor((at.right - at.left - parseFloat(s.paddingRight)) / cw));
      lines = [];                       // [text, offset], broken as the browser would, nearly
      let offset = 0;
      for (const paragraph of value.split("\n")) {
        let rest = paragraph;
        while (rest.length > wide) {
          const space = rest.lastIndexOf(" ", wide), cut = space > 0 ? space + 1 : wide;
          lines.push([rest.slice(0, cut), offset]); offset += cut; rest = rest.slice(cut);
        }
        lines.push([rest, offset]); offset += rest.length + 1;
      }
    } else {
      lines = [[value, 0]];
      at.top = (box.top + box.bottom - ch) / 2;
      clip.top = Math.min(clip.top, at.top);
      if (/^(button|submit|reset)$/.test(el.type) || s.textAlign === "center")
        at.left = Math.max(at.left, (box.left + box.right - value.length * cw) / 2);
    }
    const x = at.left - el.scrollLeft, y = at.top - (area ? el.scrollTop : 0);
    lines.forEach(([t], i) => ctx.layer.flow.push(g => {
      const b = { left: x, right: x + t.length * cw, top: y + i * ch, bottom: y + (i + 1) * ch };
      if (t || i === 0) g.put(t || " ", b, clip, look);
    }));
    if (el === active && editable(el)) {
      let p = 0;
      try { p = el.selectionDirection === "backward" ? el.selectionStart : el.selectionEnd; } catch {}
      p = p ?? el.value.length;
      let n = 0;
      while (!empty && n + 1 < lines.length && lines[n + 1][1] <= p) n++;
      caret = [y + (n + 0.5) * ch, x + (empty ? 0 : p - lines[n][1]) * cw];
    }
  };

  const walk = (el, up) => {
    const tag = el.tagName.toUpperCase();
    if (SKIP.has(tag)) return;
    const s = getComputedStyle(el);
    if (s.display === "none") return;
    const flat = s.display === "contents";
    const box = el.getBoundingClientRect();
    if (!flat && el !== document.body && el !== document.documentElement && box.width && box.height && !keep.has(el)) {
      const deep = Math.max(box.height, s.overflowY === "visible" ? el.scrollHeight || 0 : 0);
      if (box.top > height || box.top + deep < 0) return;
    }
    const opacity = +s.opacity;
    if (opacity < 0.05) return;
    if (/inset\((50|100)%/.test(s.clipPath) || (s.clip !== "auto" && /rect\((0|1)px,? (0|1)px/.test(s.clip))) return;

    const ctx = { ...up, alpha: up.alpha * opacity };
    const placed = s.position !== "static", z = parseInt(s.zIndex, 10) || 0;
    if (s.position === "fixed") ctx.clip = up.screen;
    else if (s.position === "absolute") ctx.clip = up.outer;
    const isolated = opacity < 1 || s.transform !== "none" || s.filter !== "none" || s.isolation === "isolate" || /transform|opacity/.test(s.willChange)
      || s.position === "fixed" || s.position === "sticky" || (s.zIndex !== "auto" && (placed || /flex|grid/.test(up.display)));
    if (placed || isolated) {
      ctx.layer = layer(z);
      up.stack.kids.push(ctx.layer);
      if (isolated) ctx.stack = ctx.layer;
    }
    ctx.display = s.display;
    const visible = s.visibility === "visible" && (flat || some(meet(box, ctx.clip)));
    ctx.item = el === document.body || el === document.documentElement ? 0 : itemOf(el, s, up.item);
    // Decorations show on all that is inside, whatever its own style says.
    ctx.lines = (s.display.startsWith("inline-") ? "" : up.lines) + s.textDecorationLine;

    const picture = PICTURES.has(tag) || (tag === "INPUT" && /^(checkbox|radio|range|color|image)$/.test(el.type));
    if (visible && !flat) {
      const base = ctx.layer === up.layer ? ctx.layer.flow : ctx.layer.base;
      const seen = meet(box, ctx.clip), a = ctx.alpha;
      const ground = colour(s.backgroundColor);
      const round = s.display === "inline" && box.height > ch * 1.6 ? [...el.getClientRects()].map(r => meet(r, ctx.clip)).filter(some) : [seen];
      if (ground[3] > 0.02 && !/^text$/.test(s.backgroundClip) && !picture) {
        for (const r of round)
          if (r.bottom - r.top < ch * 0.3) base.push(g => g.rule("under", (r.top + r.bottom) / 2, r.left, r.right, ground, ground[3] * a));
          else if (r.right - r.left < cw * 0.6) base.push(g => g.bar((r.left + r.right) / 2, r.top, r.bottom, ground, ground[3] * a));
          else base.push(g => g.fill(r, ground, ground[3] * a));
      }
      const image = s.backgroundImage;
      const leaf = !el.firstElementChild && !el.firstChild;
      if (image !== "none" && !picture && !/^text$/.test(s.backgroundClip)) {
        if (/url\(/.test(image) && !(box.width >= width && box.height >= height && !leaf)) {
          if (graphics && a > 0.3) { pictures.push(image.slice(0, 300)); base.push(g => g.picture(seen, ctx.item)); }
        } else {
          const first = /(rgba?|oklch|oklab|color|lab|lch|hsla?)\([^)]*\)/.exec(image), c = first && colour(first[0]);
          if (c && c[3] > 0.1) base.push(g => g.fill(seen, c, c[3] * a));
        }
      }
      if (box.width > cw * 1.5 && !picture) for (const [side, style] of [["Top", s.borderTopStyle], ["Bottom", s.borderBottomStyle], ["Left", s.borderLeftStyle], ["Right", s.borderRightStyle]]) {
        if (style === "none" || parseFloat(s[`border${side}Width`]) < 0.5) continue;
        const c = colour(s[`border${side}Color`]);
        if (c[3] * a < 0.08) continue;
        const level = side === "Top" || side === "Bottom";
        if (level) {
          const edge = side === "Top" ? box.top : box.bottom - 1;
          if (edge < ctx.clip.top - 1 || edge > ctx.clip.bottom || edge < 0 || edge > height) continue;
          // The line belongs to the cells the box itself was given.
          const row = side === "Top" ? Math.round(box.top / ch) : Math.max(Math.round(box.top / ch) + 1, Math.round(box.bottom / ch)) - 1;
          base.push(g => g.rule(side === "Top" ? "over" : "under", (row + 0.5) * ch, seen.left, seen.right, c, c[3] * a));
        } else if (box.height > ch * 1.5) {
          const edge = side === "Left" ? box.left : box.right - 1;
          if (edge < ctx.clip.left - 1 || edge > ctx.clip.right) continue;
          base.push(g => g.bar(side === "Left" ? Math.round(edge / cw) * cw + 1 : Math.round((edge + 1) / cw) * cw - 1, seen.top, seen.bottom, c, c[3] * a));
        }
      }
      if (s.display === "list-item" && s.listStyleType !== "none" && s.listStyleImage === "none" && s.listStylePosition === "outside") {
        const n = /decimal/.test(s.listStyleType) ? `${el.value || [...el.parentElement.children].filter(e => e.tagName === "LI").indexOf(el) + 1}.` : "•";
        const c = colour(s.color), top = box.top + parseFloat(s.paddingTop);
        ctx.layer.flow.push(g => g.put(n, { left: box.left - (n.length + 1) * cw, top, bottom: top + ch }, { ...ctx.clip, left: 0 },
                                       { colour: c, alpha: c[3] * a, flags: 0, item: 0 }));
      }
      if (picture) {
        const about = tag === "IMG" ? `${el.currentSrc || el.src}${el.complete}` : tag === "SVG" ? `svg${el.childElementCount}${s.color}${s.fill}` : `${tag}${el.checked}${el.value}`;
        const ghost = s.pointerEvents === "none" && /^(CANVAS|SVG)$/.test(tag) && box.width > width * 0.8 && box.height > height * 0.8;
        if (!ghost && /^(CANVAS|VIDEO|IFRAME|EMBED|OBJECT)$/.test(tag) && some(seen) && box.width > 20 && box.height > 20) moving = 1;
        const label = clean(el.alt || el.getAttribute("aria-label") || el.title);
        if (graphics) {
          if (a > 0.1) { pictures.push(about.slice(-300)); ctx.layer.flow.push(g => g.picture(seen, ctx.item, ghost)); }
        } else {
          const c = colour(s.color), mark = tag === "INPUT" && /^(checkbox|radio)$/.test(el.type) ? (el.checked ? "[x]" : "[ ]")
            : label ? `[${label}]` : box.width > 60 ? `[${tag.toLowerCase()}]` : ctx.item ? "*" : "";
          const mid = (box.top + box.bottom) / 2;
          if (mark) ctx.layer.flow.push(g => g.put(mark, { left: box.left, top: mid - ch / 2, bottom: mid + ch / 2 }, { ...seen, right: Math.max(seen.right, seen.left + 3 * cw), dots: true },
                                                   { colour: c, alpha: 0.7 * a, flags: 0, item: ctx.item }));
        }
        return;
      }
      if (/^(INPUT|TEXTAREA|SELECT)$/.test(tag)) { field(el, s, box, ctx); return; }
      if (graphics && leaf && box.width < 100 && box.height < 100
          && (s.maskImage !== "none" || !/^(none|normal|"")$/.test(getComputedStyle(el, "::before").content))) {
        pictures.push(el.className);
        ctx.layer.flow.push(g => g.picture(seen, ctx.item));
      }
    } else if (picture || /^(INPUT|TEXTAREA|SELECT)$/.test(tag)) return;

    if (!flat && (s.overflowX !== "visible" || s.overflowY !== "visible") && el !== document.body && el !== document.documentElement) {
      ctx.clip = { ...meet(ctx.clip, box), dots: s.textOverflow === "ellipsis" };
      if (!some(ctx.clip) && !keep.has(el) && !el.querySelector("*")) return;
    }
    if (placed || s.transform !== "none") ctx.outer = ctx.clip;
    if (s.transform !== "none") ctx.screen = ctx.clip;

    if (el.shadowRoot) roots(el.shadowRoot);
    const given = tag === "SLOT" ? el.assignedNodes() : [];
    const children = el.shadowRoot ? el.shadowRoot.childNodes : given.length ? given : el.childNodes;
    if (tag === "DETAILS" && !el.open) {
      const summary = [...children].find(c => c.tagName === "SUMMARY");
      if (summary) walk(summary, ctx);
      return;
    }
    for (const c of children) {
      if (c.nodeType === 1) walk(c, ctx);
      else if (c.nodeType === 3 && s.visibility === "visible") texts(c, el, s, ctx);
    }
  };

  const screen = { left: 0, top: 0, right: Math.min(width, cols * cw), bottom: Math.min(height, rows * ch), dots: false };
  const root = layer(0);
  let ground = 0xffffff;
  for (const el of [document.documentElement, document.body]) {
    const c = el && colour(getComputedStyle(el).backgroundColor);
    if (c && c[3] > 0) { ground = mix(ground, c, c[3]); break; }
    if (el && /dark/.test(getComputedStyle(el).colorScheme) && !/light/.test(getComputedStyle(el).colorScheme)) ground = 0x1c1b22;
  }
  if (document.body) walk(document.documentElement, { clip: screen, screen, outer: screen, layer: root, stack: root, alpha: 1, item: 0, lines: "", display: "block" });

  const grid = new Grid(cols, rows, cw, ch, ground);
  const flush = l => {
    const kids = l.kids.map((k, i) => [k, i]).sort((a, b) => a[0].z - b[0].z || a[1] - b[1]).map(x => x[0]);
    for (const op of l.base) op(grid);
    for (const k of kids) if (k.z < 0) flush(k);
    for (const op of l.flow) op(grid);
    for (const k of kids) if (k.z >= 0) flush(k);
  };
  flush(root);

  if (active?.isContentEditable) {
    const selection = active.getRootNode().getSelection?.() || getSelection();
    if (selection.rangeCount) {
      const r = selection.getRangeAt(selection.rangeCount - 1).cloneRange();
      r.collapse(false);
      let b = r.getClientRects()[0];
      if (!b) {                         // an empty line has no rectangle of its own
        const n = selection.focusNode;
        b = (n?.nodeType === 1 ? n.childNodes[selection.focusOffset] || n : n?.parentElement)?.getBoundingClientRect?.()
          || active.getBoundingClientRect();
        b = { left: b.left, top: b.top, bottom: Math.min(b.bottom, b.top + ch) };
      }
      caret = [(b.top + b.bottom) / 2, b.left];
    }
  }

  // Cells -> runs of [text or width of a picture, style, item]
  const styles = [], known = new Map(), out = [], used = new Map();
  for (let r = 0; r < rows; r++) {
    const line = [];
    let current = null, before = null, x = -1, y = -1;
    for (let i = r * cols, e = i + cols; i < e; i++) {
      const pic = grid.pic[i], blank = grid.text[i] === "" || grid.text[i] === " ";
      const key = pic ? "pic" : `${blank ? -1 : grid.fg[i]},${grid.bg[i]},${grid.flags[i]},${grid.under[i]},${grid.over[i]}`;
      let item = grid.item[i];
      if (item) { if (!used.has(item)) used.set(item, used.size); item = used.get(item) + 1; }
      const apart = pic && (Math.abs(grid.x[i] - x) > 0.01 || grid.y[i] !== y);
      if (pic) { x = grid.x[i] + cw; y = grid.y[i]; } else x = -1;
      if (key !== before || item !== current[2] || apart) {
        let style = -1;
        if (!pic) {
          style = known.get(key);
          if (style === undefined) {
            style = styles.length;
            known.set(key, style);
            styles.push([blank ? null : hex(grid.fg[i]), hex(grid.bg[i]), grid.flags[i],
                         grid.under[i] < 0 ? null : hex(grid.under[i]), grid.over[i] < 0 ? null : hex(grid.over[i])]);
          }
        }
        line.push(current = pic ? [0, style, item, Math.round(grid.x[i] * 10) / 10, Math.round(grid.y[i] * 10) / 10] : ["", style, item]);
        before = key;
      }
      if (pic) current[0]++;
      else if (grid.text[i] !== null) current[0] += grid.text[i] || " ";
    }
    out.push(line);
  }
  const listed = [...used.keys()].map(i => { const { name, ...rest } = items[i - 1]; return { ...rest, label: name() }; });
  let shapes = "";                      // where the pictures ended up
  for (let i = 0; i < grid.pic.length; i++) if (grid.pic[i]) shapes += `${i.toString(36)}:${grid.x[i]}:${grid.y[i]},`;
  let sum = 0;
  for (const c of `${scrollX},${scrollY} ${pictures.join(" ")} ${shapes}`) sum = (sum * 31 + c.codePointAt(0)) | 0;
  const some_ = shapes !== "";
  return { rows: out, styles, items: listed, pictures: some_ ? sum : null, moving: some_ && moving ? 1 : 0,
           ground: hex(ground),
           caret: caret && [Math.floor(caret[0] / ch), Math.round(caret[1] / cw)] };
};

// ------------------------------------------------------------ operations

const scroller = (x, y, down) => {
  const room = el => {
    const root = el === document.scrollingElement, o = getComputedStyle(el).overflowY;
    if (!root && !/auto|scroll|overlay/.test(o)) return false;
    const max = el.scrollHeight - el.clientHeight;
    // A list drawn upside down, as in chats, counts from its end.
    const [low, high] = getComputedStyle(el).flexDirection === "column-reverse" ? [-max, 0] : [0, max];
    return max > 1 && (down === 0 || (down > 0 ? el.scrollTop < high - 1 : el.scrollTop > low + 1));
  };
  let el = document.elementFromPoint(x, y);
  while (el?.shadowRoot) { const deeper = el.shadowRoot.elementFromPoint(x, y); if (!deeper || deeper === el) break; el = deeper; }
  let under = false;
  for (; el; el = el.parentElement || el.getRootNode().host) {
    if (room(el)) return el;
    if (el !== document.scrollingElement && /auto|scroll/.test(getComputedStyle(el).overflowY) && el.scrollHeight > el.clientHeight + 1) under = true;
  }
  if (under) return null;               // that one is at its end already
  if (document.scrollingElement && room(document.scrollingElement)) return document.scrollingElement;
  let best = null, most = 0;
  for (const e of document.querySelectorAll("*")) {
    if (e.scrollHeight <= e.clientHeight + 1 || !e.clientHeight) continue;
    const b = e.getBoundingClientRect(), size = b.width * b.height;
    if (size > most && b.bottom > 0 && b.top < innerHeight && room(e)) { best = e; most = size; }
  }
  return best;
};

const [op, arg] = arguments;
switch (op) {
  case "frame": {
    const state = { doc: L.doc, url: location.href, title: clean(document.title), ready: document.readyState,
                    size: [innerWidth, innerHeight, outerWidth - innerWidth, outerHeight - innerHeight],
                    editing: editable(focused()) || focused()?.tagName === "IFRAME" ? 1 : 0 };
    const now = performance.now();
    if (!document.body) return JSON.stringify(state);
    setFont(arg.cw, arg.ch);
    // Styles may also change through :hover, a timer or an animation, unannounced.
    const shape = `${arg.cols}x${arg.rows}${arg.graphics}`;
    if (L.dirty || arg.seen !== L.seq || L.shape !== shape || now - L.at > 2500) {
      L.dirty = false; L.shape = "";    // should this fail, it is tried again
      const frame = paint(arg), text = JSON.stringify(frame);
      L.at = performance.now(); L.shape = shape;
      state.took = Math.round(L.at - now);
      if (text !== L.last) { L.last = text; L.seq++; }
      if (arg.seen !== L.seq) state.frame = frame;
      L.meta = { pictures: frame.pictures, moving: frame.moving };
    }
    state.seq = L.seq;
    return JSON.stringify({ ...state, ...L.meta });
  }
  case "off":                           // give the page its own look back
    for (const root of [document])
      root.adoptedStyleSheets = [...root.adoptedStyleSheets].filter(s => s !== L.sheet);
    if (L.sheet) { L.sheet.replaceSync(""); L.sheet = null; }
    return null;
  case "scroll": {
    const el = scroller(arg.x, arg.y, arg.to ? 0 : arg.dy);
    if (!el) return null;
    if (arg.to) el.scrollTo({ top: (arg.to === "end" ? 1 : -1) * (getComputedStyle(el).flexDirection === "column-reverse" && arg.to === "end" ? 0 : 1e9), behavior: "instant" });
    else el.scrollBy({ top: arg.dy, behavior: "instant" });
    L.dirty = true;
    return 1;
  }
  case "media": {                       // what is at a point, for other programs
    const all = [], dig = root => {
      for (const el of root.elementsFromPoint(arg.x, arg.y)) {
        if (all.includes(el)) continue;
        if (el.shadowRoot && el.shadowRoot !== root) dig(el.shadowRoot);
        all.push(el);
      }
    };
    dig(document);
    const web = url => /^https?:/.test(url || "") ? url : undefined;
    let link;
    for (let el = all[0]; el && !link; el = el.parentElement || el.getRootNode().host)
      if (el.tagName === "A") link = /^(https?|mailto):/.test(el.href) ? el.href : undefined;
    const player = all.find(el => /^(VIDEO|AUDIO)$/.test(el.tagName));
    const src = player && (web(player.currentSrc) || web(player.src) || web(player.querySelector("source")?.src));
    if (src) return JSON.stringify({ link, src, kind: player.tagName.toLowerCase() });
    if (player) return JSON.stringify({ link });      // only the page can play it
    const image = all.find(el => el.tagName === "IMG" && (el.currentSrc || el.src));
    const frame = all.find(el => el.tagName === "IFRAME");
    return JSON.stringify(image ? { link, src: image.currentSrc || image.src, kind: "image" }
                                : { link: link || web(frame?.src) });
  }
  case "insert": {                      // paste
    const el = focused();
    if (!editable(el)) return null;
    const data = new DataTransfer();
    data.setData("text/plain", arg.text);
    // Editors take it from the event; plain fields need it done for them.
    const taken = !el.dispatchEvent(new ClipboardEvent("paste", { clipboardData: data, bubbles: true, cancelable: true, composed: true }));
    if (!taken) document.execCommand("insertText", false, arg.text);
    L.dirty = true;
    return 1;
  }
}
return null;
