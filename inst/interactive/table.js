// Enhance the existing table. Rows and cells retain their event handlers,
// formatting and original coordinates throughout the lifetime of the view.
(function (table, options) {
  "use strict";
  if (!table || table.dataset.interactive) return;
  const cols = options.columns;
  const lazy = table.tagName === "TEMPLATE";
  if (lazy) {
    // With scripting enabled, noscript contains the fallback as plain text.
    // html_build.R emits only <tr>, <td> and generated classes in this body.
    const source = table.previousElementSibling.textContent;
    const data = source.slice(source.lastIndexOf("<tbody>"));
    for (const col of cols) col.display = [];
    // Quarto may re-encode plain text (for example > becomes &gt;) inside
    // noscript. Decode only text captured between tags, never markup.
    const decoder = document.createElement("textarea");
    let index = 0;
    for (const [, cls, value] of data.matchAll(/<td(?: class="([^"]*)")?>([^<]*)/g)) {
      const col = cols[index++ % cols.length];
      if (cls) (col.classes ??= [])[col.display.length] = cls;
      if (value.includes("&")) {
        decoder.innerHTML = value;
        col.display.push(decoder.textContent);
      } else col.display.push(value);
    }
    for (const col of cols) {
      if (!col.labelRanks) continue;
      const ranks = new Map();
      col.ranks = col.display.map(value => {
        if (!ranks.has(value)) ranks.set(value, col.labelRanks[ranks.size]);
        return ranks.get(value);
      });
    }
    const shell = table.content.querySelector("table");
    table.replaceWith(shell);
    table = shell;
    table.dataset.lazy = "true";
  }
  const indices = cols.map((_, j) => j);
  const headings = Array.from(table.tHead.rows);
  const header = headings.pop();
  const headers = Array.from(header.cells);
  const body = table.tBodies[0];
  const groups = new Set(options.groups);
  const rows = [];
  let group = null;
  let pending = [];
  const groupRows = new Map();
  const text = cell => cell.textContent.trim();
  const labels = headers.map((h, j) => text(h) || "Column " + (j + 1));
  for (const [i, tr] of Array.from(body.rows).entries()) {
    if (groups.has(i + 1)) {
      pending.push(tr);
      groupRows.set(tr, Array.from(tr.cells));
      continue;
    }
    if (pending.length) {
      group = pending;
      pending = [];
    }
    const cells = Array.from(tr.cells);
    rows.push({tr, cells, group, id: rows.length, text: cells.map(text)});
  }
  if (lazy) {
    for (let id = 0; id < cols[0].display.length; id++) {
      rows.push({id, text: cols.map(c => String(c.display[id] ?? "NA").trim())});
    }
  }
  const spanners = headings.flatMap(tr => Array.from(tr.cells, cell => {
    const start = Number(cell.dataset.col) - 1;
    return {cell, members: indices.slice(start, start + cell.colSpan)};
  }));
  const root = table.parentElement;
  root.classList.add("tt-interactive");
  table.dataset.interactive = "true";

  function el(tag, parent, content, cls) {
    const node = document.createElement(tag);
    if (content != null) node.textContent = content;
    if (cls) node.className = cls;
    if (parent) parent.append(node);
    return node;
  }
  function button(parent, label, action, hint = label) {
    const b = el("button", parent, label, "tt-control");
    b.type = "button";
    b.title = hint;
    b.setAttribute("aria-label", hint);
    b.addEventListener("click", action);
    return b;
  }
  function input(parent, type, label, action) {
    const field = el("input", parent, null, "tt-control");
    field.type = type;
    field.setAttribute("aria-label", label);
    field.addEventListener("input", action);
    return field;
  }
  const toolbar = el("div", root, null, "tt-bar");
  const tags = el("div", root, null, "tt-bar");
  const frame = el("div", root, null, "tt-frame");
  frame.append(table);
  if (options.height) frame.style.maxHeight = options.height;
  if (options.sticky) {
    table.tHead.classList.add("tt-sticky");
    function matchSurface() {
      for (let node = table; node; node = node.parentElement) {
        const bg = getComputedStyle(node).backgroundColor;
        if (bg !== "rgba(0, 0, 0, 0)" && bg !== "transparent") {
          table.tHead.style.backgroundColor = bg;
          return;
        }
      }
      table.tHead.style.removeProperty("background-color");
    }
    matchSurface();
    const observer = new MutationObserver(matchSurface);
    for (let node = table; node; node = node.parentElement) {
      observer.observe(node, {attributes: true, attributeFilter: ["class", "style", "data-bs-theme"]});
    }
    if (!options.height) frame.classList.add("tt-page-scroll");
  }
  const footer = el("div", root, null, "tt-bar");
  const status = el("span", footer);
  status.setAttribute("role", "status");
  const pager = el("div", footer, null, "tt-pager");
  const selected = new Set();
  const searchCols = indices.filter(j => cols[j].search);
  const spanCols = indices.filter(j => cols[j].span);
  const filterFields = [];
  const toggles = [];
  let pageRows = [];
  const sortButtons = [];
  let matching = [];
  let printing = false;
  let page = 0;
  // Keep intrinsic column widths stable when a page contains shorter values.
  let initialWidths = [];
  let search, selectAll, clearSelection;

  function canMove(from, to) {
    if (!cols[from]?.reorder || !cols[to]?.reorder) return false;
    return spanners.every(s => s.members.includes(from) === s.members.includes(to));
  }
  function defaults() {
    return {order: indices.slice(), hidden: [], widths: {}, sort: [], filters: {},
      search: "", size: options.sizes[0] || 0};
  }
  // Storage is optional, including on file: URLs and in private browsing.
  const scope = options.persist === true ?
    document.querySelectorAll("table[data-interactive]").length : options.persist;
  const key = "tinytable:" + location.pathname + ":" + scope;
  const schema = JSON.stringify([1, labels, options.sizes, cols.map(c =>
    [c.type, c.sort, c.filter, c.resize, c.reorder, c.hide, c.search, !!c.raw])]);
  function restore() {
    if (options.persist) {
      try {
        const saved = JSON.parse(localStorage.getItem(key));
        if (saved?.schema === schema) {
          const s = saved.state;
          const record = obj => obj && typeof obj === "object" && !Array.isArray(obj);
          if (record(s.filters) && record(s.widths) &&
              Object.entries(s.filters).every(([j, f]) => cols[j]?.filter && record(f)) &&
              Object.entries(s.widths).every(([j, w]) => cols[j]?.resize && Number.isFinite(w) && w > 0) &&
              Array.isArray(s.order) && s.order.length === cols.length && indices.every(j => s.order.includes(j) &&
              (s.order[j] === j || canMove(j, s.order[j]))) &&
              s.hidden.every(j => cols[j].hide) && s.hidden.length < cols.length &&
              s.sort.every(k => cols[k.j].sort && [1, -1].includes(k.dir)) && typeof s.search === "string" &&
              (options.sizes.length ? options.sizes.includes(s.size) : s.size === 0)) return s;
        }
      } catch (_) { /* Ignore unavailable or obsolete preferences. */ }
    }
    return defaults();
  }
  let state = restore();
  function save() {
    if (!options.persist) return;
    try { localStorage.setItem(key, JSON.stringify({schema, state})); } catch (_) {}
  }

  // Popovers stay outside the scrolling area and are dismissed by Escape.
  function menu(parent, label, title, build) {
    const panel = el("div", root, null, "tt-panel");
    panel.setAttribute("popover", "auto");
    panel.setAttribute("role", "group");
    panel.setAttribute("aria-label", title);
    const trigger = button(parent, label, event => {
      event.preventDefault();
      if (panel.matches(":popover-open")) return panel.hidePopover();
      if (build) {
        build(panel, heading);
        build = null;
      }
      panel.showPopover();
      const box = trigger.getBoundingClientRect();
      panel.style.left = Math.max(4, Math.min(box.left, innerWidth - panel.offsetWidth - 8)) + "px";
      panel.style.top = Math.max(4, Math.min(box.bottom + 4, innerHeight - panel.offsetHeight - 8)) + "px";
      panel.querySelector("input,select")?.focus();
    }, title);
    // Treat the trigger as part of the popover during pointer light dismiss.
    trigger.popoverTargetElement = panel;
    trigger.setAttribute("aria-expanded", "false");
    panel.addEventListener("toggle", e => trigger.setAttribute("aria-expanded", String(e.newState === "open")));
    panel.addEventListener("keydown", e => {
      if (e.key === "Escape") trigger.focus();
    });
    const heading = el("div", panel, null, "tt-panel-heading");
    el("strong", heading, title);
    return trigger;
  }

  if (searchCols.length) {
    const box = el("div", toolbar, null, "tt-search");
    search = input(box, "search", "Search table", () => {
      state.search = search.value;
      update();
    });
    search.placeholder = "Search";
    search.value = state.search;
    const clear = button(box, "×", () => {
      search.value = state.search = "";
      search.focus();
      update();
    }, "Clear search");
    search.addEventListener("keydown", e => {
      if (e.key === "Escape" && search.value) {
        e.preventDefault();
        clear.click();
      }
    });
  }
  function syncToggle(j, shown) {
    if (!toggles[j]) return;
    toggles[j].checked = shown.includes(j);
    toggles[j].disabled = toggles[j].checked && shown.length === 1;
  }
  if (cols.some(c => c.hide)) {
    menu(toolbar, "Columns", "Visible columns", panel => {
      const shown = visible();
      for (const j of indices) {
        if (!cols[j].hide) continue;
        const label = el("label", panel);
        toggles[j] = input(label, "checkbox", labels[j], () => {
          state.hidden = indices.filter(i => toggles[i] && !toggles[i].checked);
          layout();
          render();
        });
        syncToggle(j, shown);
        label.append(labels[j]);
      }
    });
  }

  // Work exclusively with the visible text unless the author opted into raw keys.
  const value = (row, j) => cols[j].raw?.[row.id] ?? row.text[j];
  const lower = str => str.toLocaleLowerCase();
  function typed(s, type, integer64) {
    if (type === "range") {
      if (integer64 && /^[+-]?\d+$/.test(s)) return BigInt(s);
      return /^[+-]?(\d+\.?\d*|\.\d+)(e[+-]?\d+)?$/i.test(s) ? Number(s) : null;
    }
    if (type === "datetime") {
      const m = /^(\d{4}-\d\d-\d\d)[ T](\d\d:\d\d)(:\d\d)?(\.\d+)?$/.exec(s);
      if (!m) return null;
      return m[1] + "T" + m[2] + (m[3] || ":00") + (m[4] || ".").padEnd(7, "0");
    }
    if (type === "date") return /^\d{4}-\d\d-\d\d$/.test(s) ? s : null;
    if (type === "boolean") return /^(true|false)$/i.test(s) ? lower(s) : null;
    return s;
  }
  function checkboxList(panel, values, change) {
    const virtual = values.length > 100;
    const allValues = values;
    const find = virtual ? input(panel, "search", "Find values", () => {
      const query = lower(find.value);
      values = allValues.filter(v => lower(v).includes(query));
      populate();
    }) : null;
    const list = virtual ? el("div", panel, null, "tt-options") : panel;
    const content = virtual ? el("div", list) : list;
    let selected = new Set();
    const boxes = new Map();
    function add(i) {
      const v = values[i];
      const label = el("label", content);
      const box = input(label, "checkbox", v || "(blank)", () => {
        if (box.checked) selected.add(v);
        else selected.delete(v);
        change("values", Array.from(selected));
      });
      box.checked = selected.has(v);
      label.append(v || "(blank)");
      boxes.set(i, box);
      if (virtual) {
        label.style.top = (2 * i) + "em";
        label.title = v;
        box.dataset.index = i;
        box.setAttribute("aria-posinset", i + 1);
        box.setAttribute("aria-setsize", values.length);
        box.tabIndex = -1;
        const next = boxes.get(i + 1);
        if (next) content.insertBefore(label, next.parentElement);
      }
    }
    function populate() {
      content.replaceChildren();
      boxes.clear();
      list.scrollTop = 0;
      list.setAttribute("aria-label", values.length + " values");
      content.style.height = (2 * values.length) + "em";
      for (let i = 0; i < Math.min(values.length, 12); i++) add(i);
      if (boxes.size) boxes.get(0).tabIndex = 0;
    }
    if (virtual) {
      find.placeholder = "Find values";
      list.setAttribute("role", "group");
      list.tabIndex = -1; // Firefox otherwise tabs to the scroll container before its options.
      list.addEventListener("focusin", e => {
        for (const box of boxes.values()) box.tabIndex = box === e.target ? 0 : -1;
      });
      // Keep a few rows above and below the viewport for keyboard navigation.
      function draw() {
        if (!values.length) return;
        const step = content.getBoundingClientRect().height / values.length;
        if (!step) return;
        const start = Math.min(values.length - 1, Math.max(0, Math.floor(list.scrollTop / step) - 3));
        const end = Math.min(values.length, Math.ceil((list.scrollTop + list.clientHeight) / step) + 3);
        for (const [i, box] of boxes) {
          if ((i < start || i >= end) && box !== document.activeElement) {
            box.parentElement.remove();
            boxes.delete(i);
          }
        }
        for (let i = end - 1; i >= start; i--) if (!boxes.has(i)) add(i);
        if (![...boxes.values()].some(box => box.tabIndex === 0)) boxes.get(start).tabIndex = 0;
      }
      list.addEventListener("scroll", draw);
      list.addEventListener("keydown", e => {
        const i = Number(e.target.dataset.index);
        const keys = {ArrowDown: i + 1, ArrowUp: i - 1, Home: 0, End: values.length - 1,
          PageDown: Math.min(i + 8, values.length - 1), PageUp: Math.max(i - 8, 0)};
        const next = keys[e.key];
        if (!Number.isInteger(next)) return;
        e.preventDefault();
        if (next < 0 || next >= values.length) return;
        if (!boxes.has(next)) {
          list.scrollTop = next * content.getBoundingClientRect().height / values.length;
          draw();
        }
        boxes.get(next).focus();
      });
      populate();
    } else {
      values.forEach((_, i) => add(i));
    }
    return f => {
      selected = new Set(f.values);
      if (find?.value) {
        find.value = "";
        values = allValues;
        populate();
      }
      for (const [i, box] of boxes) box.checked = selected.has(values[i]);
    };
  }

  function filterColumn(j) {
    const col = cols[j];
    let type = col.filter, keys, reset;
    const parse = v => typed(v, type, col.type === "integer64");
    function prepare() {
      if (keys) return;
      const missing = new Set(col.missing);
      const values = rows.map(r => missing.has(r.id + 1) ? null : value(r, j));
      const automatic = type === "auto";
      if (automatic) {
        type = col.type === "integer64" ? "range" : col.type;
        if (type === "text" && new Set(values).size <= 10) type = "select";
      }
      keys = type === "text" || type === "select" ? values :
        values.map(v => v === null ? null : parse(v));
      if (automatic && keys !== values && keys.some((k, i) => k === null && values[i] !== null)) {
        type = "text";
        keys = values;
      }
    }
    // An automatic filter can change type when formatting or cardinality changes.
    if (state.filters[j]) {
      prepare();
      const allowed = type === "select" ? ["values"] : type === "boolean" ? ["Value"] :
        type === "text" ? ["Contains"] : ["Minimum", "Maximum", "Minimum comparison", "Maximum comparison"];
      if (col.missing.length) allowed.push("Missing");
      const saved = state.filters[j];
      if (Object.keys(saved).some(name => !allowed.includes(name) ||
          (name === "values" ? !Array.isArray(saved[name]) : typeof saved[name] !== "string"))) {
        delete state.filters[j];
      }
    }
    const fields = [];
    const current = () => state.filters[j] || {};
    function change(name, v) {
      const f = current();
      if (!v || !v.length) delete f[name];
      else f[name] = v;
      if (Object.keys(f).length) state.filters[j] = f;
      else delete state.filters[j];
      reset.disabled = !state.filters[j];
      // A comparator alone is a preference. Keep the page and missing rows.
      if (name.endsWith(" comparison") && !f[name.split(" ")[0]]) save();
      else update();
    }
    function clear() {
      delete state.filters[j];
      sync();
    }
    function sync() { fields.forEach(fn => fn(current())); }
    const trigger = menu(headers[j], "▽", "Filter " + labels[j], (panel, heading) => {
      prepare();
      reset = button(heading, "↺", () => {
        clear();
        update();
        panel.querySelector("input,select")?.focus();
      }, "Clear filter");
      fields.push(() => { reset.disabled = !state.filters[j]; });
      function choices(name, items, parent = el("label", panel, name)) {
        const box = el("select", parent, null, "tt-control");
        box.setAttribute("aria-label", name);
        items.forEach(([v, title, description]) => {
          const option = el("option", box, title);
          option.value = v;
          if (description) option.setAttribute("aria-label", description);
        });
        box.onchange = () => change(name, box.value);
        fields.push(f => { box.value = f[name] || ""; });
      }
      if (type === "select") {
        const ranks = new Map();
        keys.forEach((key, i) => {
          if (key !== null && !ranks.has(key)) ranks.set(key, col.ranks?.[i]);
        });
        const values = Array.from(ranks.keys());
        if (col.ranks) values.sort((a, b) => ranks.get(a) - ranks.get(b));
        fields.push(checkboxList(panel, values, change));
      } else if (type === "boolean") {
        choices("Value", [["", "All"], ["true", "True"], ["false", "False"]]);
      } else {
        const textFilter = type === "text";
        const kind = type === "range" ? "number" : type === "datetime" ? "datetime-local" : type;
        for (const name of textFilter ? ["Contains"] : ["Minimum", "Maximum"]) {
          const row = textFilter ? el("label", panel, name) : el("div", panel, null, "tt-bound");
          const min = name === "Minimum";
          if (!textFilter) {
            choices(name + " comparison", min
              ? [["", "≥", "Greater than or equal to"], ["strict", ">", "Greater than"]]
              : [["", "≤", "Less than or equal to"], ["strict", "<", "Less than"]], row);
          }
          const field = input(row, kind, name + " " + labels[j], () => change(name, field.value));
          if (kind === "number") field.placeholder = min ? "Min" : "Max";
          if (kind === "number" || kind === "datetime-local") field.step = "any";
          fields.push(f => { field.value = f[name] || ""; });
        }
      }
      if (col.missing.length) choices("Missing", [["", "Default"], ["only", "Only missing"],
        ["exclude", "Exclude missing"], ["include", "Include missing"]]);
      sync();
    });

    // Persisted filters can be active before their menus have ever opened.
    function predicate() {
      prepare();
      const f = current();
      const contains = f.Contains && lower(f.Contains);
      const selected = f.values && new Set(f.values);
      const min = f.Minimum && parse(f.Minimum);
      const max = f.Maximum && parse(f.Maximum);
      return row => {
        const k = keys[row.id];
        if (f.Missing === "only") return k === null;
        if (k === null) return f.Missing === "include";
        if (contains && !lower(k).includes(contains)) return false;
        if (selected && !selected.has(k)) return false;
        if (f.Value && k !== f.Value) return false;
        if (f.Minimum && (f["Minimum comparison"] ? k <= min : k < min)) return false;
        if (f.Maximum && (f["Maximum comparison"] ? k >= max : k > max)) return false;
        return true;
      };
    }
    filterFields[j] = {trigger, clear, predicate};
  }

  function sortBy(j, multi) {
    const previous = state.sort.find(k => k.j === j);
    if (!multi) state.sort = [];
    if (!previous) state.sort.push({j, dir: 1});
    else if (previous.dir === 1) {
      previous.dir = -1;
      if (!multi) state.sort.push(previous);
    } else state.sort = state.sort.filter(k => k.j !== j);
    update();
  }
  function compare(a, b) {
    for (const {j, dir} of state.sort) {
      const x = cols[j].ranks[a.id], y = cols[j].ranks[b.id];
      if (x === y) continue;
      if (x === null) return 1;
      if (y === null) return -1;
      return (x - y) * dir;
    }
    return a.id - b.id;
  }
  function update() {
    page = 0;
    const query = lower(state.search.trim());
    const active = indices.filter(j => filterFields[j] && state.filters[j] &&
      Object.keys(state.filters[j]).some(name => !name.endsWith(" comparison")));
    tags.replaceChildren();
    filterFields.forEach(({trigger}, j) => trigger.classList.toggle("tt-active", active.includes(j)));
    const predicates = active.map(j => filterFields[j].predicate());
    function removeFilters(columns) {
      columns.forEach(j => filterFields[j].clear());
      update();
      const target = filterFields[columns[0]].trigger;
      (target.closest("th").hidden ? toolbar.querySelector("button") : target)?.focus();
    }
    active.forEach(j => button(tags, labels[j] + " ×", () => removeFilters([j]), "Clear filter " + labels[j]));
    if (active.length > 1) button(tags, "Clear filters", () => removeFilters(active));
    sortButtons.forEach((b, j) => {
      const pos = state.sort.findIndex(k => k.j === j);
      const asc = state.sort[pos]?.dir === 1;
      b.textContent = pos < 0 ? "↕" : (asc ? "↑" : "↓") + (state.sort.length > 1 ? pos + 1 : "");
      if (pos === 0) headers[j].setAttribute("aria-sort", asc ? "ascending" : "descending");
      else headers[j].removeAttribute("aria-sort");
    });
    const buckets = new Map();
    for (const row of rows) {
      if (query && !searchCols.some(j => lower(row.text[j]).includes(query) ||
          (cols[j].raw && lower(value(row, j)).includes(query)))) continue;
      if (!predicates.every(matches => matches(row))) continue;
      if (!buckets.has(row.group)) buckets.set(row.group, []);
      buckets.get(row.group).push(row);
    }
    matching = [];
    for (const bucket of buckets.values()) {
      if (state.sort.length) bucket.sort(compare);
      for (const row of bucket) matching.push(row);
    }
    render();
  }

  function move(from, to) {
    if (from === to || !canMove(from, to)) return;
    const order = state.order;
    // Only move eligible columns. Fixed columns keep their original slots.
    const movable = order.filter(j => canMove(from, j));
    const target = movable.indexOf(to);
    movable.splice(movable.indexOf(from), 1);
    movable.splice(target, 0, from);
    state.order = order.map(j => canMove(from, j) ? movable.shift() : j);
    layout();
    render();
    headers[from].focus();
  }
  function resize(j, width) {
    width = Math.max(48, Math.round(width));
    state.widths[j] = width;
    headers[j].style.minWidth = width + "px";
    headers[j].style.width = width + "px";
    save();
  }
  let dragged, dropTarget;
  const marker = el("div", null, null, "tt-drop-marker");
  function clearTarget() {
    marker.remove();
    dropTarget = undefined;
  }
  function endDrag() {
    clearTarget();
    dragged = undefined;
  }
  headers.forEach((h, j) => {
    const col = cols[j];
    if (col.sort) {
      sortButtons[j] = button(h, "↕", e => sortBy(j, e.shiftKey), "Sort by " + labels[j]);
      h.addEventListener("click", e => {
        if (!e.target.closest("button,input,a,select")) sortBy(j, e.shiftKey);
      });
      h.classList.add("tt-sortable");
    }
    if (col.filter) filterColumn(j);
    if (col.reorder) {
      h.draggable = true;
      h.tabIndex = 0;
      h.title = "Drag or press Alt + Left/Right to move";
      h.addEventListener("dragstart", e => {
        dragged = j;
        e.dataTransfer.effectAllowed = "move";
        e.dataTransfer.setData("text/plain", labels[j]);
      });
      h.addEventListener("dragend", endDrag);
      h.addEventListener("dragover", e => {
        if (dragged === j || !canMove(dragged, j)) return clearTarget();
        e.preventDefault();
        e.dataTransfer.dropEffect = "move";
        dropTarget = j;
        // move() fills the target slot, on the edge away from the source.
        const box = h.getBoundingClientRect();
        const edge = headers[dragged].getBoundingClientRect().left < box.left ? box.right : box.left;
        const bounds = frame.getBoundingClientRect();
        const x = edge - bounds.left + frame.scrollLeft;
        marker.style.left = Math.max(2, Math.min(x, frame.scrollWidth - 2)) + "px";
        marker.style.top = box.top - bounds.top + frame.scrollTop + "px";
        marker.style.height = table.getBoundingClientRect().bottom - box.top + "px";
        if (!marker.parentNode) frame.append(marker);
      });
      h.addEventListener("dragleave", e => {
        if (dropTarget === j && !h.contains(e.relatedTarget)) clearTarget();
      });
      h.addEventListener("drop", e => {
        e.preventDefault();
        const from = dragged;
        endDrag();
        move(from, j);
      });
      h.addEventListener("keydown", e => {
        if (!e.altKey || !["ArrowLeft", "ArrowRight"].includes(e.key)) return;
        e.preventDefault();
        const allowed = visible().filter(k => canMove(j, k));
        move(j, allowed[allowed.indexOf(j) + (e.key === "ArrowLeft" ? -1 : 1)]);
      });
    }
    if (col.resize) {
      const grip = button(h, "", () => {}, "Resize " + labels[j]);
      grip.classList.add("tt-grip");
      grip.title = "Drag or use Left/Right to resize";
      grip.onkeydown = e => {
        if (!["ArrowLeft", "ArrowRight"].includes(e.key)) return;
        e.preventDefault();
        e.stopPropagation();
        resize(j, h.offsetWidth + (e.key === "ArrowLeft" ? -10 : 10));
      };
      grip.onpointerdown = e => {
        e.preventDefault();
        const start = e.clientX, width = h.offsetWidth;
        grip.setPointerCapture(e.pointerId);
        grip.onpointermove = ev => resize(j, width + ev.clientX - start);
        grip.onlostpointercapture = () => { grip.onpointermove = null; };
      };
    }
  });
  function visible() { return state.order.filter(j => !state.hidden.includes(j)); }
  function layout() {
    const shown = visible();
    for (const j of state.order) {
      const hidden = !shown.includes(j);
      const h = headers[j];
      h.hidden = hidden;
      syncToggle(j, shown);
      if (state.widths[j]) h.style.width = h.style.minWidth = state.widths[j] + "px";
      else {
        h.style.removeProperty("width");
        h.style.minWidth = initialWidths[j] ? initialWidths[j] + "px" : "";
      }
      header.append(h);
      if (!lazy) for (const row of rows) {
        row.cells[j].hidden = hidden;
        row.tr.append(row.cells[j]);
      }
    }
    for (const {cell, members} of spanners) {
      const count = members.filter(j => shown.includes(j)).length;
      cell.hidden = count === 0;
      cell.colSpan = Math.max(1, count);
    }
    for (const [tr, cells] of groupRows) {
      if (cells.length === 1) cells[0].colSpan = shown.length + Number(!!options.select);
      else {
        if (options.select && tr.cells.length === cells.length) tr.insertCell(0).className = "tt-check";
        for (const j of state.order) {
          cells[j].hidden = !shown.includes(j);
          tr.append(cells[j]);
        }
      }
    }
    if (table.tFoot) {
      for (const tr of table.tFoot.rows) tr.cells[0].colSpan = shown.length + Number(!!options.select);
    }
  }

  function selectionChanged() {
    syncSelection();
    table.dispatchEvent(new CustomEvent("tinytable:selection", {
      bubbles: true, detail: {rows: Array.from(selected, id => id + 1)}
    }));
  }
  function syncSelection() {
    if (!options.select) return;
    for (const row of pageRows) {
      row.check.checked = selected.has(row.id);
      row.tr.classList.toggle("tt-selected", selected.has(row.id));
    }
    if (selectAll) {
      const count = matching.filter(row => selected.has(row.id)).length;
      selectAll.checked = !!count && count === matching.length;
      selectAll.indeterminate = count > 0 && count < matching.length;
      selectAll.disabled = !matching.length;
    }
    clearSelection.hidden = !selected.size;
    clearSelection.textContent = "Clear selection (" + selected.size + ")";
  }
  if (options.select) {
    const first = document.createElement("th");
    table.tHead.rows[0].prepend(first);
    first.scope = "col";
    first.setAttribute("aria-label", "Row selection");
    first.rowSpan = headings.length + 1;
    first.className = "tt-check";
    const multiple = options.select === "multiple";
    if (multiple) {
      selectAll = input(first, "checkbox", "Select all matching rows", () => {
        for (const row of matching) {
          if (selectAll.checked) selected.add(row.id);
          else selected.delete(row.id);
        }
        selectionChanged();
      });
    }
    clearSelection = button(toolbar, "Clear selection", () => { selected.clear(); selectionChanged(); });
  }
  function addSelection(row) {
    const cell = row.tr.insertCell(0);
    cell.className = "tt-check";
    const toggle = () => {
      const wasSelected = selected.has(row.id);
      if (options.select !== "multiple") selected.clear();
      if (wasSelected) selected.delete(row.id);
      else selected.add(row.id);
      selectionChanged();
    };
    row.check = input(cell, "checkbox", "Select row " + (row.id + 1), toggle);
    row.tr.addEventListener("click", e => {
      if (!e.target.closest("input,button,a,summary,select,textarea,label") &&
          !window.getSelection()?.toString()) toggle();
    });
  }

  // Lazy rows live only for the current page (or one print operation). Keep
  // original column indices independent of the current visual order.
  function pageRow(data) {
    const row = {...data, tr: el("tr"), cells: []};
    for (const j of state.order) {
      const col = cols[j];
      const cell = el("td", row.tr, col.display[row.id] ?? "NA", col.classes?.[row.id]);
      cell.dataset.row = row.id + 1;
      cell.dataset.col = j + 1;
      cell.hidden = state.hidden.includes(j);
      row.cells[j] = cell;
    }
    return row;
  }

  const sizes = options.sizes;
  if (sizes.length > 1) {
    const label = el("label", footer, "Rows per page ");
    const box = el("select", label, null, "tt-control");
    for (const size of sizes.slice().sort((a,b) => a-b)) el("option", box, size);
    box.value = state.size;
    box.onchange = () => { state.size = Number(box.value); page = 0; render(); };
    box.classList.add("tt-size");
    footer.append(pager);
  }
  const firstPage = button(pager, "«", () => { page = 0; render(); }, "First page");
  const prevPage = button(pager, "‹", () => { page--; render(); }, "Previous page");
  const pageInfo = el("span", pager);
  const nextPage = button(pager, "›", () => { page++; render(); }, "Next page");
  const lastPage = button(pager, "»", () => { page = Math.ceil(matching.length / state.size) - 1; render(); }, "Last page");

  // MathJax's initial document scan can miss detached pages. Serialize
  // typesetting and skip rows that left the page while startup was pending.
  const typeset = new WeakSet();
  let mathQueue = Promise.resolve();
  function typesetPage() {
    const math = window.MathJax;
    if (!math?.typesetPromise || lazy) return;
    mathQueue = mathQueue.then(() => math.startup?.promise).then(async () => {
      const fresh = Array.from(body.rows).filter(tr => !typeset.has(tr));
      if (!fresh.length) return;
      await math.typesetPromise(fresh);
      fresh.forEach(tr => typeset.add(tr));
    }).catch(error => console.warn("tinytable: MathJax typesetting failed", error));
  }
  if (document.readyState !== "complete") window.addEventListener("load", typesetPage, {once: true});

  function render() {
    const count = matching.length;
    const size = printing ? 0 : state.size;
    const start = size * page;
    const end = size ? Math.min(start + size, count) : count;
    const pages = size ? Math.ceil(count / size) : 1;
    pager.hidden = pages < 2;
    firstPage.disabled = prevPage.disabled = page === 0;
    nextPage.disabled = lastPage.disabled = page >= pages - 1;
    pageInfo.textContent = (page + 1) + " / " + pages;
    status.textContent = count ? (start + 1) + "–" + end + " of " + count +
      (count < rows.length ? " matching (of " + rows.length + ")" : " rows") : "No matching rows";
    const fragment = document.createDocumentFragment();
    let previous;
    const anchors = new Map();
    pageRows = matching.slice(start, end);
    if (lazy) pageRows = pageRows.map(pageRow);
    for (const row of pageRows) {
      if (options.select && !row.check) addSelection(row);
      if (row.group && row.group !== previous?.group) fragment.append(...row.group);
      for (const j of spanCols) {
        const cell = row.cells[j], keys = cols[j].span;
        const merge = previous && previous.group === row.group &&
          keys[row.id] != null && keys[row.id] === keys[previous.id];
        cell.hidden = merge || state.hidden.includes(j);
        cell.rowSpan = 1;
        if (merge) anchors.get(j).rowSpan++;
        else anchors.set(j, cell);
      }
      fragment.append(row.tr);
      previous = row;
    }
    if (end === count && count && pending.length) fragment.append(...pending);
    body.replaceChildren(fragment);
    typesetPage();
    syncSelection();
    save();
  }

  function exportText(sep) {
    const shown = visible();
    const data = [labels];
    for (const row of matching) {
      if (!selected.size || selected.has(row.id)) data.push(row.text);
    }
    function quote(s) {
      // Keep spreadsheet applications from interpreting text as a formula.
      if (/^[=+@-]/.test(s) && !Number.isFinite(Number(s))) s = "'" + s;
      return s.includes(sep) || /["\r\n]/.test(s) ? '"' + s.replaceAll('"', '""') + '"' : s;
    }
    return data.map(row => shown.map(j => quote(row[j])).join(sep)).join("\r\n");
  }
  if (options.csv) button(toolbar, "CSV", () => {
    const url = URL.createObjectURL(new Blob(["\ufeff", exportText(",")], {type: "text/csv;charset=utf-8"}));
    const link = el("a");
    link.href = url;
    link.download = "table.csv";
    link.click();
    setTimeout(() => URL.revokeObjectURL(url), 1000);
  }, "Download CSV");
  if (options.clipboard) button(toolbar, "Copy", async () => {
    try {
      await navigator.clipboard.writeText(exportText("\t"));
      status.textContent = "Copied to clipboard";
    } catch (_) { status.textContent = "Clipboard unavailable. Check browser permissions."; }
  }, "Copy to clipboard");
  if (options.reset) button(toolbar, "↺", () => {
    state = defaults();
    if (search) search.value = "";
    const size = footer.querySelector(".tt-size");
    if (size) size.value = state.size;
    selected.clear();
    filterFields.forEach(f => f.clear());
    layout();
    update();
    if (options.select) selectionChanged();
  }, "Reset");
  window.addEventListener("beforeprint", () => { printing = true; render(); });
  window.addEventListener("afterprint", () => { printing = false; render(); });
  if (options.sizes.length && table.style.width === "auto") {
    // Measure one representative row without constructing every lazy row.
    if (lazy) {
      const sample = body.insertRow();
      if (options.select) sample.insertCell().className = "tt-check";
      for (const col of cols) {
        let longest = 0;
        col.display.forEach((s, i) => {
          if (s.length > col.display[longest].length) longest = i;
        });
        el("td", sample, col.display[longest], col.classes?.[longest]);
      }
    }
    initialWidths = headers.map(h => h.getBoundingClientRect().width);
    if (lazy) {
      body.replaceChildren();
      table.classList.add("tt-measured");
    }
    headers.forEach(h => { h.style.boxSizing = "border-box"; });
  }
  layout();
  update();
})
