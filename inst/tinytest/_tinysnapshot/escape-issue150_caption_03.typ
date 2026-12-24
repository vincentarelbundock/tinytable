#show figure: set block(breakable: false)
#figure( // start preamble figure
  caption: text([banana\_fish \$100 & \<b\>bold\<\/b\>]),
  kind: table, // end preamble figure

block[ // start block

  #let style-dict = (
    // tinytable style-dict after
    "0_0": 0, "0_1": 0, "0_2": 0, "0_3": 0
  )

  #let style-array = ( 
    // tinytable cell style after
    (align: center,),
  )

  // Helper function to get cell style
  #let get-style(x, y) = {
    let key = str(y) + "_" + str(x)
    if key in style-dict { style-array.at(style-dict.at(key)) } else { none }
  }

  #show table.cell: it => {
    if style-array.len() == 0 { return it }
    
    let style = get-style(it.x, it.y)
    if style == none { return it }
    
    let tmp = it
    if ("fontsize" in style) { tmp = text(size: style.fontsize, tmp) }
    if ("color" in style) { tmp = text(fill: style.color, tmp) }
    if ("indent" in style) { tmp = pad(left: style.indent, tmp) }
    if ("underline" in style) { tmp = underline(tmp) }
    if ("italic" in style) { tmp = emph(tmp) }
    if ("bold" in style) { tmp = strong(tmp) }
    if ("mono" in style) { tmp = math.mono(tmp) }
    if ("strikeout" in style) { tmp = strike(tmp) }
    if ("smallcaps" in style) { tmp = smallcaps(tmp) }
    tmp
  }

  // tinytable align-figure before
  #let tinytable-coldata = (
    ([blah\_blah\_underscore], [21.0#super[b]], [21.0], [22.8],),
    ([dollar\$sign], [6#super[b]], [6], [4],),
    ([percent%sign], [160], [160], [108],),
    ([ampersand&sign], [110], [110], [93],),
  )

  #let tinytable-spans = ()

  #context layout(size => {
    let tinytable-measure = cell => measure(grid(columns: 1, inset: table.inset, cell)).width
    let tinytable-naturals = tinytable-coldata.map(col => measure(grid(columns: 1, inset: table.inset, ..col)).width)
    for (a, b, cell) in tinytable-spans {
      let w = tinytable-measure(cell)
      let cur = tinytable-naturals.slice(a, b).sum()
      if w > cur {
        for k in range(a, b) {
          tinytable-naturals.at(k) = if cur > 0pt { tinytable-naturals.at(k) * (w / cur) } else { w / (b - a) }
        }
      }
    }
    let tinytable-total = calc.min(tinytable-naturals.sum(), size.width)
    block(width: tinytable-total)[

  #table( // tinytable table start
    columns: tinytable-naturals.map(w => w.pt() * 1fr),
    stroke: none,
    rows: auto,
    align: (x, y) => {
      let style = get-style(x, y)
      if style != none and "align" in style { style.align } else { left }
    },
    fill: (x, y) => {
      let style = get-style(x, y)
      if style != none and "background" in style { style.background }
    },
 table.hline(y: 2, start: 0, end: 4, stroke: 0.05em),
 table.hline(y: 5, start: 0, end: 4, stroke: 0.08em),
 table.hline(y: 0, start: 0, end: 4, stroke: 0.08em),
    // tinytable lines before

    // tinytable header start
    table.header(
      repeat: true,
table.cell(colspan: 2, align: center)[foo\_bar #place(bottom, dy: 0.4em, line(length: 100%, stroke: 0.03em))], table.cell(colspan: 2, align: center)[banana\_fish #place(bottom, dy: 0.4em, line(length: 100%, stroke: 0.03em))],
[blah\_blah\_underscore], [dollar\$sign], [percent%sign], [ampersand&sign],
    ),
    // tinytable header end

    // tinytable cell content after
[21.0#super[b]], [6#super[b]], [160], [110],
[21.0], [6], [160], [110],
[22.8], [4], [108], [93],

    // tinytable footer after

    table.footer(
      repeat: false,
      // tinytable notes after
    table.cell(align: left, colspan: 4, text([banana\_fish \$100 & \<b\>bold\<\/b\>])),
    table.cell(align: left, colspan: 4, text([#super[b] banana\_fish \$100 & \<b\>bold\<\/b\>])),
    ),
    

  ) // end table

  ]
  })

  // tinytable align-figure after

] // end block
) // end figure 
