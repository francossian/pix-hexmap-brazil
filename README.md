# Pix hex map of Brazil

Hexagon maps of the Pix instant payments received by individuals in Brazil, per inhabitant, October 2026.
The main piece is an animation that switches between **how many Pix** and **how much money** people receive, each compared with the Brazil average.

Built on the regional analysis by Alvaro Franco Martins ([analise-pix-regioes](https://github.com/alvarofrancomartins/analise-pix-regioes)).
Visualization: Franco Guiragossian.

![Pix per inhabitant vs Brazil average](output/pix_hex_anim_pt.gif)

## Data

- **Pix:** Banco Central do Brasil, Pix Dados Abertos, `TransacoesPixPorMunicipio` (`QT_RecebedorPF`, `VL_RecebedorPF`), monthly from November 2020.
- **Population:** IBGE municipal population estimates (2026).
- **Boundaries:** IBGE municipal boundaries.

The values count money moved, not income: the same money can be counted more than once, including transfers between one person's own accounts.

## Method

1. **Grid:** a grid of hexagons about 110 km across is laid over Brazil, in an equal-area projection (Albers).
2. **Split:** each municipality is cut by the grid. Each piece gets a share of the municipality's Pix count, value and population, in proportion to its area.
3. **Sum:** each hexagon sums its pieces and divides: total Pix ÷ total population, total R$ ÷ total population.
4. **Drop:** coastal hexagons with less than 25% land, and Fernando de Noronha.
5. **Classes:** each hexagon is classed by its percent difference from the Brazil average. ±5% counts as average, then 10-point bands up to 35%, then 35–50% and over 50%.

## Scripts

Run them from the project root, for example `Rscript R/hex_anim.R pt`.

| Script | Output |
|---|---|
| `R/get_data.R` | Downloads the Pix and IPCA data into `data/` |
| `R/hex_anim.R [pt\|es\|en]` | `output/pix_hex_anim_<lang>.gif` and `.mp4` (the main piece) |
| `R/hex_contrast.R [pt\|es\|en]` | Two side-by-side maps: count and value |
| `R/hex_bivariate.R [pt\|es\|en]` | A 3×3 bivariate map |
| `R/palette_options.R` | Palette comparison sheet |

## Requirements

- **R packages:** sf, dplyr, ggplot2, patchwork, ggtext, ragg, gifski, av and httr2.
- **Fonts:** Inter and Inter Display. They are not included in the repo, so put the `.ttf` files in `fonts/` ([download Inter](https://rsms.me/inter/)).
