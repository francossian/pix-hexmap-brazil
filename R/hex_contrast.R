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
OUT <- paste0("output/pix_hex_contraste_", LANG, ".png"); dir.create("output", showWarnings = FALSE)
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

# regional figures (ratio of sums, as in Alvaro's analysis)
regs <- mun |> st_drop_geometry() |> group_by(regiao) |>
  summarise(qt = sum(qt) / sum(pop), vl = sum(vl) / sum(pop), .groups = "drop")
reg_name <- tr(c(N = "Norte", NE = "Nordeste", CO = "Centro-Oeste", SE = "Sudeste", S = "Sul"),
               c(N = "Norte", NE = "Nordeste", CO = "Centro-Oeste", SE = "Sudeste", S = "Sur"),
               c(N = "North", NE = "Northeast", CO = "Centre-West", SE = "Southeast", S = "South"))
print(regs)
regions_sf <- mun |> group_by(regiao) |> summarise(.groups = "drop")

# ---- Palette: one Pix-teal ramp, 5 classes per panel ------------------------------------------------------
RAMP <- c("#E3F1EF", "#A9D8D1", "#5FB3A8", "#24857A", "#0B4F48")
COL_HI <- "#0B4F48"
classify <- function(x, br) cut(x, c(-Inf, br, Inf), right = FALSE)
BR_QT <- c(10, 14, 18, 22); BR_VL <- c(3000, 4500, 6000, 7500)
lab_qt <- c(paste0("< ", BR_QT[1]), paste0(head(BR_QT, -1), "–", BR_QT[-1]), paste0(tail(BR_QT, 1), "+"))
k <- \(v) sapply(v, \(x) num(x / 1000, if (x %% 1000 == 0) 0 else 1))           # in thousands; the unit goes in the legend title
lab_vl <- c(paste0("< ", k(BR_VL[1])), paste0(k(head(BR_VL, -1)), "–", k(BR_VL[-1])), paste0(k(tail(BR_VL, 1)), "+"))
hex$c_qt <- classify(hex$qt_pc, BR_QT); hex$c_vl <- classify(hex$vl_pc, BR_VL)

# ---- One panel: hex map + ranked region bars under it -----------------------------------------------------
panel <- function(col, labs, title, metric, lead, fmt, leg = NULL) {
  m <- ggplot() +
    geom_sf(data = hex, aes(fill = .data[[col]]), colour = "#FFFFFF", linewidth = 0.35) +
    geom_sf(data = regions_sf, fill = NA, colour = "#1E1E1E", linewidth = 0.35) +
    scale_fill_manual(values = setNames(RAMP, levels(hex[[col]])), labels = labs, drop = FALSE, name = leg,
                      guide = guide_legend(nrow = 1, label.position = "bottom", title.position = "top", title.hjust = 0.5, keywidth = unit(30, "pt"),
                                           keyheight = unit(8, "pt"))) +
    coord_sf(crs = CRS, datum = NA) + theme_void(base_family = FONT) +
    labs(title = title) +
    theme(plot.title = element_text(family = FONT_TITLE, face = "bold", size = 15, colour = COL_INK, hjust = 0.5,
                                    margin = margin(b = 6)),
          legend.position = "bottom", legend.title = element_text(size = 8.5, colour = COL_SUBTLE, margin = margin(b = 3)), legend.text = element_text(size = 8.5, colour = COL_SUBTLE, margin = margin(t = 2)),
          legend.key.spacing.x = unit(1, "pt"))
  b <- regs |> mutate(v = .data[[metric]], name = reg_name[regiao], hi = regiao == lead) |>
    arrange(v) |> mutate(name = factor(name, name))
  bars <- ggplot(b, aes(v, name)) +
    geom_col(aes(fill = hi), width = 0.62) +
    geom_text(aes(label = fmt(v)), hjust = -0.15, family = FONT, size = pt2mm(9), colour = COL_INK) +
    scale_fill_manual(values = c(`TRUE` = COL_HI, `FALSE` = "#C9D6D3"), guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.28))) +
    theme_void(base_family = FONT) +
    theme(axis.text.y = element_text(size = 9.5, colour = COL_INK, hjust = 1, margin = margin(r = 4)))
  m / bars + plot_layout(heights = c(1, 0.32))
}
p_qt <- panel("c_qt", lab_qt, tr("Quantos Pix", "Cuántos Pix", "How many Pix"), "qt", "N", \(v) num(v, 1),
              leg = tr("Pix por habitante", "Pix por habitante", "Pix per inhabitant"))
p_vl <- panel("c_vl", lab_vl, tr("Quanto dinheiro", "Cuánta plata", "How much money"), "vl", "CO", \(v) paste0("R$ ", num(v)),
              leg = tr("mil R$ por habitante", "miles de R$ por habitante", "thousand R$ per inhabitant"))

title <- tr("O Norte faz mais Pix. O Centro-Oeste recebe mais dinheiro.",
            "El Norte hace más Pix. El Centro-Oeste recibe más plata.",
            "The North makes the most Pix. The Centre-West receives the most money.")
subtitle <- tr("Pix recebidos por pessoas físicas, por habitante, em outubro de 2026. No Norte, cada Pix vale em média R$ 229; no Centro-Oeste, R$ 430.",
               "Pix recibidos por personas, por habitante, en octubre de 2026. En el Norte cada Pix vale en promedio R$ 229; en el Centro-Oeste, R$ 430.",
               "Pix received by individuals, per inhabitant, in October 2026. In the North each Pix averages R$ 229; in the Centre-West, R$ 430.")
caption <- tr("**Fonte:** Banco Central do Brasil (Pix Dados Abertos, por município), IBGE (estimativas de população 2026) · Hexágonos de ~110 km: cada um soma seus municípios por fração de área · Análise: Alvaro Franco Martins<br>**Visualização:** Franco Guiragossian · dataviz.ar",
              "**Fuente:** Banco Central do Brasil (Pix Dados Abertos, por municipio), IBGE (estimaciones de población 2026) · Hexágonos de ~110 km: cada uno suma sus municipios por fracción de área · Análisis: Alvaro Franco Martins<br>**Visualización:** Franco Guiragossian · dataviz.ar",
              "**Source:** Banco Central do Brasil (Pix open data, by municipality), IBGE (2026 population estimates) · ~110 km hexagons, each summing its municipalities by area share · Analysis: Alvaro Franco Martins<br>**Visualization:** Franco Guiragossian · dataviz.ar")

plot <- (wrap_elements(full = p_qt) | wrap_elements(full = p_vl)) +
  plot_annotation(title = title, subtitle = subtitle, caption = caption,
    theme = theme(plot.background = element_rect(fill = "#FFFFFF", colour = NA), plot.margin = margin(22, 26, 14, 26),
      plot.title = ggtext::element_textbox_simple(family = FONT_TITLE, face = "bold", size = 22, colour = COL_INK, margin = margin(b = 8)),
      plot.subtitle = ggtext::element_textbox_simple(family = FONT, size = 12, colour = COL_SUBTLE, lineheight = 1.3, margin = margin(b = 10)),
      plot.caption = ggtext::element_textbox_simple(family = FONT, size = 8.5, colour = COL_CAPTION, lineheight = 1.35, margin = margin(t = 10))))
ggsave(OUT, plot, device = ragg::agg_png, width = 10, height = 7.2, units = "in", dpi = 300, bg = "#FFFFFF")
cat("saved", OUT, "\n")
