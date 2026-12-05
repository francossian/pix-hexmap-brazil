# =============================================================================
# Pix recebidos por PF: quem faz mais Pix vs quem recebe mais dinheiro (collaboration with Alvaro Franco Martins)
# Two hexagon maps of Brazil, same grid: Pix received per inhabitant (count) and R$ received per inhabitant,
# October 2026 (the month behind Alvaro's figures). Each hexagon sums its municipalities by area share
# (municipality polygons cut by the hex grid), so empty Amazon hexagons still get their share.
# Data: BCB Pix_DadosAbertos TransacoesPixPorMunicipio (QT_RecebedorPF, VL_RecebedorPF); IBGE population
# estimates 2026 (table 6579). Run from the project root: Rscript R/hex_contrast.R [pt|es|en]
# =============================================================================
suppressMessages({library(sf); library(dplyr); library(ggplot2); library(patchwork)})
source("R/theme_30dmc.R")          # house fonts and helpers
sf_use_s2(FALSE)

LANG <- commandArgs(trailingOnly = TRUE)[1]; if (is.na(LANG)) LANG <- "pt"
tr <- function(pt, es, en) switch(LANG, pt = pt, es = es, en = en)
num <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = if (LANG == "en") "," else ".",
                                   decimal.mark = if (LANG == "en") "." else ",")
MONTH <- 202610
OUT <- paste0("output/pix_hex_bivariado_", LANG, ".png"); dir.create("output", showWarnings = FALSE)
CRS <- "+proj=aea +lat_1=-2 +lat_2=-22 +lat_0=-12 +lon_0=-54 +datum=WGS84 +units=m +no_defs"
HEX <- 190e3                                                      # distance between hexagon centres (m)

# ---- Data: municipalities with Pix and population ---------------------------------------------------
pix <- readRDS("data/pix_pf_recebedor_monthly.rds") |> filter(AnoMes == MONTH) |>
  select(Municipio_Ibge, Estado_Ibge, qt = QT_RecebedorPF, vl = VL_RecebedorPF)
pop <- readRDS("data/pop_estimativas_2020_2026.rds") |> filter(year == 2026) |> select(Municipio_Ibge, pop)
mun <- st_read("data/br_municipios_ibge_min.geojson", quiet = TRUE) |> st_make_valid() |>
  transmute(Municipio_Ibge = as.integer(codarea)) |> st_transform(CRS) |>
  inner_join(pix, by = "Municipio_Ibge") |> inner_join(pop, by = "Municipio_Ibge")
mun <- mun |> filter(Municipio_Ibge != 2605459)                  # Fernando de Noronha: a lone dot far offshore
cat(nrow(mun), "municipalities\n")
reg <- c(`1` = "N", `2` = "NE", `3` = "SE", `4` = "S", `5` = "CO")
mun$regiao <- reg[substr(mun$Estado_Ibge, 1, 1)]

# ---- Hex grid and area-share aggregation ----------------------------------------------------------------
br <- st_union(mun)
hex <- st_make_grid(br, cellsize = HEX, square = FALSE) |> st_sf() |> mutate(hid = row_number())
hex <- hex[lengths(st_intersects(hex, br)) > 0, ]
mun$a_mun <- as.numeric(st_area(mun))
pieces <- suppressWarnings(st_intersection(mun |> select(Municipio_Ibge, qt, vl, pop, a_mun), hex))
pieces$w <- as.numeric(st_area(pieces)) / pieces$a_mun
agg <- pieces |> st_drop_geometry() |> group_by(hid) |>
  summarise(qt = sum(qt * w), vl = sum(vl * w), pop = sum(pop * w), land = sum(a_mun * w), .groups = "drop") |>
  filter(pop > 0, land >= 0.25 * HEX^2 * sqrt(3) / 2) |>          # drop coastal slivers under 25% land
  mutate(qt_pc = qt / pop, vl_pc = vl / pop)
hex <- hex |> inner_join(agg, by = "hid")
cat(nrow(hex), "hexagons | qt_pc", round(quantile(hex$qt_pc, c(.05, .5, .95)), 1),
    "| vl_pc", round(quantile(hex$vl_pc, c(.05, .5, .95))), "\n")

# ---- Bivariate classes: tertiles of hexagons on each axis ------------------------------------------------
q_qt <- quantile(hex$qt_pc, c(1, 2) / 3); q_vl <- quantile(hex$vl_pc, c(1, 2) / 3)
hex <- hex |> mutate(bq = findInterval(qt_pc, q_qt) + 1, bv = findInterval(vl_pc, q_vl) + 1, bi = paste0(bq, "-", bv))
cat("tertile cuts: qt", round(q_qt, 1), "| vl", round(q_vl), "\n"); print(table(hex$bi))
# Joshua Stevens-style 3x3 teal-to-purple palette (count across, value up)
BIV <- c("1-1" = "#E8E8E8", "2-1" = "#ACE4E4", "3-1" = "#5AC8C8",
         "1-2" = "#DFB0D6", "2-2" = "#A5ADD3", "3-2" = "#5698B9",
         "1-3" = "#BE64AC", "2-3" = "#8C62AA", "3-3" = "#3B4994")

m <- ggplot(hex) + geom_sf(aes(fill = bi), colour = "#FFFFFF", linewidth = 0.4) +
  scale_fill_manual(values = BIV, guide = "none") + coord_sf(crs = CRS, datum = NA) + theme_void()

# ---- Key: 3x3 squares, arrows along each axis ---------------------------------------------------------------
key <- expand.grid(bq = 1:3, bv = 1:3) |> mutate(bi = paste0(bq, "-", bv))
kq <- tr("Mais Pix por habitante →", "Más Pix por habitante →", "More Pix per inhabitant →")
kv <- tr("Mais R$ por habitante →", "Más R$ por habitante →", "More R$ per inhabitant →")
k <- ggplot(key, aes(bq, bv, fill = bi)) + geom_tile(colour = "#FFFFFF", linewidth = 0.8) +
  scale_fill_manual(values = BIV, guide = "none") + coord_equal() +
  labs(x = kq, y = kv) + theme_void(base_family = FONT) +
  theme(axis.title.x = element_text(size = 9, colour = COL_SUBTLE, margin = margin(t = 4)),
        axis.title.y = element_text(size = 9, colour = COL_SUBTLE, angle = 90, margin = margin(r = 4)))

title <- tr("Onde se faz muito Pix, e onde o Pix vale muito",
            "Dónde hay muchos Pix, y dónde valen mucho",
            "Where people make many Pix, and where each Pix is worth a lot")
subtitle <- tr("Pix recebidos por pessoas físicas, por habitante, em outubro de 2026. <span style='color:#2FA3A3'>**Verde-água**</span>: muitos Pix de valor baixo (Norte e Nordeste). <span style='color:#B0509F'>**Magenta**</span>: poucos Pix de valor alto (Centro-Oeste). <span style='color:#3B4994'>**Azul-escuro**</span>: muito dos dois. **Cinza**: pouco dos dois.",
               "Pix recibidos por personas, por habitante, en octubre de 2026. <span style='color:#2FA3A3'>**Turquesa**</span>: muchos Pix de poco valor (Norte y Nordeste). <span style='color:#B0509F'>**Magenta**</span>: pocos Pix de mucho valor (Centro-Oeste). <span style='color:#3B4994'>**Azul oscuro**</span>: mucho de los dos. **Gris**: poco de los dos.",
               "Pix received by individuals, per inhabitant, October 2026. <span style='color:#2FA3A3'>**Teal**</span>: many low-value Pix (North and Northeast). <span style='color:#B0509F'>**Magenta**</span>: fewer, high-value Pix (Centre-West). <span style='color:#3B4994'>**Dark blue**</span>: a lot of both. **Grey**: little of both.")
caption <- tr("**Fonte:** Banco Central do Brasil (Pix Dados Abertos, por município), IBGE (estimativas de população 2026) · Classes: terços dos 290 hexágonos (~110 km), que somam seus municípios por fração de área · Análise: Alvaro Franco Martins<br>**Visualização:** Franco Guiragossian · dataviz.ar",
              "**Fuente:** Banco Central do Brasil (Pix Dados Abertos, por municipio), IBGE (estimaciones de población 2026) · Clases: tercios de los 290 hexágonos (~110 km), que suman sus municipios por fracción de área · Análisis: Alvaro Franco Martins<br>**Visualización:** Franco Guiragossian · dataviz.ar",
              "**Source:** Banco Central do Brasil (Pix open data, by municipality), IBGE (2026 population estimates) · Classes: thirds of the 290 hexagons (~110 km), each summing its municipalities by area share · Analysis: Alvaro Franco Martins<br>**Visualization:** Franco Guiragossian · dataviz.ar")

plot <- m + inset_element(k, left = 0.0, bottom = 0.02, right = 0.30, top = 0.32, align_to = "panel") +
  plot_annotation(title = title, subtitle = subtitle, caption = caption,
    theme = theme(plot.background = element_rect(fill = "#FFFFFF", colour = NA), plot.margin = margin(22, 26, 14, 26),
      plot.title = ggtext::element_textbox_simple(family = FONT_TITLE, face = "bold", size = 21, colour = COL_INK, lineheight = 1.1, margin = margin(b = 12)),
      plot.subtitle = ggtext::element_textbox_simple(family = FONT, size = 11.5, colour = COL_SUBTLE, lineheight = 1.35, margin = margin(b = 6)),
      plot.caption = ggtext::element_textbox_simple(family = FONT, size = 8.5, colour = COL_CAPTION, lineheight = 1.35, margin = margin(t = 8))))
ggsave(OUT, plot, device = ragg::agg_png, width = 8, height = 9, units = "in", dpi = 300, bg = "#FFFFFF")
cat("saved", OUT, "\n")
