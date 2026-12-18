() => {
  const css = document.createElement("style");
  css.textContent = "* { animation:none!important; transition:none!important } .navbar, .quarto-secondary-nav, #quarto-sidebar, #quarto-margin-sidebar { visibility:hidden!important }";
  document.head.append(css);
  const tables = [...document.querySelectorAll("table")];
  for (const table of tables) {
    for (let p = table.parentElement; p; p = p.parentElement) {
      if (getComputedStyle(p).overflowX !== "visible") p.style.setProperty("overflow", "visible", "important");
    }
  }
  return tables.map(table => {
    const b = table.getBoundingClientRect();
    const cells = [table, ...table.querySelectorAll("td,th,caption")].map(e => {
      const a = e.getBoundingClientRect(), s = getComputedStyle(e);
      const row = {
        tag: e.tagName, text: e === table ? "" : e.innerText,
        row: e.dataset.row ?? null, col: e.dataset.col ?? null,
        scope: e.scope ?? null, rowSpan: e.rowSpan ?? null, colSpan: e.colSpan ?? null,
        x: a.x-b.x, y: a.y-b.y, width: a.width, height: a.height,
      };
      for (const k of ["color","backgroundColor","fontFamily","fontSize","fontWeight","fontStyle",
          "fontVariant","lineHeight","textDecoration","textAlign","verticalAlign","padding",
          "borderTop","borderRight","borderBottom","borderLeft","whiteSpace","boxShadow","visibility"]) {
        row[k] = s[k];
      }
      for (const side of ["::before","::after"]) {
        const pseudo = getComputedStyle(e,side);
        for (const k of ["borderTop","borderRight","borderBottom","borderLeft"]) {
          row[side+k] = pseudo[k].startsWith("0px ") ? "0px" : pseudo[k];
        }
      }
      return row;
    });
    return [[b.x+scrollX,b.y+scrollY,b.width,b.height],cells];
  });
}
