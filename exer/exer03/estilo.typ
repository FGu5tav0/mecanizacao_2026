// ===== Estilo customizado =====
#let cor-principal = rgb("#0F766E")
#let cor-suave = rgb("#E6F4F1")
#let cor-texto = rgb("#1F2937")
#let fonte-sans = ("Inter", "Segoe UI", "Arial")

#set text(lang: "pt", fill: cor-texto)
#set par(justify: true, leading: 0.45em)

// Barra decorativa no topo + cabeçalho e rodapé
#set page(
  background: place(top, rect(width: 100%, height: 0.5cm, fill: cor-principal)),
  header: context {
    if counter(page).get().first() > 1 [
      #set text(size: 8pt, fill: luma(110), font: fonte-sans)
      #grid(columns: (1fr, auto), [], [])
      #v(-0.5em)
      #line(length: 100%, stroke: 0.4pt + luma(200))
    ]
  },
  footer: context {
    set text(size: 7.5pt, fill: luma(110), font: fonte-sans)
    line(length: 100%, stroke: 0.4pt + luma(200))
    v(-0.4em)
    grid(columns: (1fr, auto), [], [Página #counter(page).display() de #counter(page).final().first()])
  },
)

// Títulos
#show heading: set text(font: fonte-sans, fill: cor-principal, weight: "bold")
#show heading.where(level: 1): it => {
  v(0.45em, weak: true)
  text(size: 10pt)[#it]
  v(-0.55em)
  line(length: 100%, stroke: 1.1pt + cor-principal)
  v(0.15em)
}

// Links, código e citações
#show link: set text(fill: cor-principal)
#show raw.where(block: true): it => block(fill: luma(246), stroke: 0.5pt + luma(220), inset: 10pt, radius: 4pt, width: 100%, it)
#show raw.where(block: false): it => box(fill: cor-suave, inset: (x: 3pt), outset: (y: 3pt), radius: 2pt, it)
#show quote.where(block: true): it => block(stroke: (left: 3pt + cor-principal), inset: (left: 12pt, y: 6pt), text(style: "italic", it.body))

// Tabelas
#set table(
  stroke: (x, y) => if y == 0 { (bottom: 1pt + cor-principal) } else { (bottom: 0.4pt + luma(210)) },
  fill: (x, y) => if y == 0 { cor-suave },
  inset: 4pt,
)

// Blocos de destaque (sem dependências externas)
#let destaque(titulo, cor, corpo) = block(
  width: 100%, breakable: false, inset: (x: 9pt, y: 4.5pt), radius: 4pt,
  fill: cor.lighten(88%), stroke: (left: 3.5pt + cor),
)[
  #text(font: fonte-sans, weight: "bold", fill: cor, size: 8pt)[#upper(titulo)] \
  #corpo
]

// Helpers de formulário para impressão
#let traco(largura) = box(width: largura, baseline: 0.1em, line(length: 100%, stroke: 0.5pt + luma(140)))

#let campo(rotulo) = grid(
  columns: (auto, 1fr),
  column-gutter: 0.35em,
  align: (left + bottom, bottom),
  [*#rotulo*],
  line(length: 100%, stroke: 0.5pt + luma(140)),
)

#let campo-data() = box(width: auto)[
  *Data:* #traco(1.6em) / #traco(1.6em) / #traco(2.8em)
]

#let opcao(texto) = [
  #text(weight: "semibold")[\[#h(0.95em)\]] #texto
]

#let nota-item(total: 10) = box(width: auto)[
  #traco(1.8em) / #total
]

#let linhas-escrita(n: 4, espaco: 1.45em) = {
  for _ in range(n) {
    v(espaco)
    line(length: 100%, stroke: 0.45pt + luma(160))
  }
}
