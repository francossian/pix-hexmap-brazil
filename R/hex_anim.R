# =============================================================================
# Pix recebidos por PF: one hex map that goes back and forth (boomerang) between
# how many Pix (count per inhabitant) and how much money (R$ per inhabitant), October 2026.
# Both measures are shown as a ratio to the Brazil average, on the same colour scale, so a hexagon
# that changes colour between the two states is one where count and value tell different stories.
# Same hex grid and area-share aggregation as hex_contrast.R.
# Run from the project root: Rscript R/hex_anim.R [pt|es|en]  -> output/pix_hex_anim_<lang>.gif / .mp4
# =============================================================================
suppressMessages({library(sf); library(dplyr); library(ggplot2); library(patchwork)})
source("R/theme_30dmc.R")
sf_use_s2(FALSE)

LANG <- commandArgs(trailingOnly = TRUE)[1]; if (is.na(LANG)) LANG <- "pt"
tr <- function(pt, es, en) switch(LANG, pt = pt, es = es, en = en)
MONTH <- 202610
CRS <- "+proj=aea +lat_1=-2 +lat_2=-22 +lat_0=-12 +lon_0=-54 +datum=WGS84 +units=m +no_defs"
HEX <- 190e3
FRAMES <- file.path(tempdir(), paste0("pix_frames_", LANG)); unlink(FRAMES, recursive = TRUE); dir.create(FRAMES)
dir.create("output", showWarnings = FALSE)

# ---- Data and hexagons (as in hex_contrast.R) ----------------------------------------------------------
pix <- readRDS("data/pix_pf_recebedor_monthly.rds") |> filter(AnoMes == MONTH) |>
  select(Municipio_Ibge, Estado_Ibge, qt = QT_RecebedorPF, vl = VL_RecebedorPF)
pop <- readRDS("data/pop_estimativas_2020_2026.rds") |> filter(year == 2026) |> select(Municipio_Ibge, pop)
mun <- st_read("data/br_municipios_ibge_min.geojson", quiet = TRUE) |> st_make_valid() |>
  transmute(Municipio_Ibge = as.integer(codarea)) |> st_transform(CRS) |>
  inner_join(pix, by = "Municipio_Ibge") |> inner_join(pop, by = "Municipio_Ibge") |>
  filter(Municipio_Ibge != 2605459)                                # Fernando de Noronha
mun$regiao <- c(`1` = "N", `2` = "NE", `3` = "SE", `4` = "S", `5` = "CO")[substr(mun$Estado_Ibge, 1, 1)]
br <- st_union(mun)
hex <- st_make_grid(br, cellsize = HEX, square = FALSE) |> st_sf() |> mutate(hid = row_number())
hex <- hex[lengths(st_intersects(hex, br)) > 0, ]
mun$a_mun <- as.numeric(st_area(mun))
pieces <- suppressWarnings(st_intersection(mun |> select(qt, vl, pop, a_mun), hex))
pieces$w <- as.numeric(st_area(pieces)) / pieces$a_mun
agg <- pieces |> st_drop_geometry() |> group_by(hid) |>
  summarise(qt = sum(qt * w), vl = sum(vl * w), pop = sum(pop * w), land = sum(a_mun * w), .groups = "drop") |>
  filter(pop > 0, land >= 0.25 * HEX^2 * sqrt(3) / 2)
hex <- hex |> inner_join(agg, by = "hid")

# ---- Ratio to the Brazil average, log2 (0 = average, +1 = double, -1 = half) -----------------------------
BR_QT <- sum(mun$qt) / sum(mun$pop); BR_VL <- sum(mun$vl) / sum(mun$pop)
hex <- hex |> mutate(zq = log2(qt / pop / BR_QT), zv = log2(vl / pop / BR_VL))
regs <- mun |> st_drop_geometry() |> group_by(regiao) |>
  summarise(aq = sum(qt) / sum(pop), av = sum(vl) / sum(pop), .groups = "drop") |>
  mutate(iq = aq / BR_QT - 1, iv = av / BR_VL - 1, tk = av / aq)
BR_TK <- BR_VL / BR_QT                                            # R$ per Pix, Brazil
cat("Brazil:", round(BR_QT, 1), "Pix |", round(BR_VL), "R$ per inhabitant\n"); print(regs)
cat("zq range", round(range(hex$zq), 2), "| zv range", round(range(hex$zv), 2), "\n")

# ---- Look ---------------------------------------------------------------------------------------------
# bands of % difference from the Brazil average: +-5% is "about average"; 10-point steps up to 35%, then 35-50 and 50+
EDGES <- c(-50, -35, -25, -15, -5, 5, 15, 25, 35, 50)
PAL <- c("#A87A00", "#D4A20A", "#EDC531", "#F8DF7A", "#FDF1C4",              # below average: flag yellow, darkening to gold
         "#ECEBE7",                                                          # within +-5%
         "#D9EED6", "#A6D7A2", "#62B56E", "#1F8F47", "#00602F")             # above average: flag green
band <- function(z) cut(100 * (2^z - 1), c(-Inf, EDGES, Inf), labels = FALSE)   # z = log2 ratio -> class 1..11
COL_OFF <- "#B3B3B3"
reg_name <- tr(c(N = "Norte", NE = "Nordeste", CO = "Centro-Oeste", SE = "Sudeste", S = "Sul"),
               c(N = "Norte", NE = "Nordeste", CO = "Centro-Oeste", SE = "Sudeste", S = "Sur"),
               c(N = "North", NE = "Northeast", CO = "Centre-West", SE = "Southeast", S = "South"))
ORDER <- c("N", "NE", "CO", "SE", "S")
st_a <- tr("Quantos Pix", "Cuántos Pix", "How many Pix")
st_b <- tr("Quanto dinheiro", "Cuánta plata", "How much money")
pct <- function(x) paste0(ifelse(x >= 0, "+", "−"), formatC(abs(round(100 * x)), format = "d"), "%")
mix <- function(a, b, t) grDevices::rgb(grDevices::colorRamp(c(a, b))(t), maxColorValue = 255)

tkr <- function(r) round(regs$tk[regs$regiao == r])
g <- function(w) paste0("<span style='color:#00602F'>", w, "</span>")      # "more" in the darkest green of the scale
title <- tr(paste0("O Norte faz ", g("mais"), " Pix.<br>O Centro-Oeste faz Pix de ", g("mais"), " valor."),
            paste0("El Norte hace ", g("más"), " Pix.<br>El Centro-Oeste hace Pix de ", g("más"), " valor."),
            paste0("The North makes ", g("more"), " Pix.<br>The Centre-West makes Pix worth ", g("more"), "."))
subtitle <- tr(sprintf("Pix recebidos por pessoas físicas, por habitante, em outubro de 2026, comparados com a média do Brasil. O mapa alterna entre a <b>quantidade</b> de Pix e o <b>valor</b> em reais. Cada Pix vale em média R$ %d no Norte e R$ %d no Centro-Oeste.", tkr("N"), tkr("CO")),
               sprintf("Pix recibidos por personas, por habitante, en octubre de 2026, comparados con el promedio de Brasil. El mapa alterna entre la <b>cantidad</b> de Pix y el <b>valor</b> en reales. Cada Pix vale en promedio R$ %d en el Norte y R$ %d en el Centro-Oeste.", tkr("N"), tkr("CO")),
               sprintf("Pix received by individuals, per inhabitant, in October 2026, compared with the Brazil average. The map switches between the <b>number</b> of Pix and their <b>value</b> in reais. Each Pix averages R$ %d in the North and R$ %d in the Centre-West.", tkr("N"), tkr("CO")))
caption <- tr("**Fonte:** Banco Central do Brasil (Pix Dados Abertos, por município), IBGE (estimativas de população 2026) · Valor movimentado, não renda: o mesmo dinheiro pode ser contado mais de uma vez, inclusive transferências entre contas da mesma pessoa · Hexágonos de ~110 km: cada um soma os dados dos seus municípios por fração de área<br>**Visualização:** Franco Guiragossian, a partir da análise de Alvaro Franco Martins",
              "**Fuente:** Banco Central do Brasil (Pix Dados Abertos, por municipio), IBGE (estimaciones de población 2026) · Valor movido, no ingreso: el mismo dinero puede contarse más de una vez, incluidas transferencias entre cuentas de la misma persona · Hexágonos de ~110 km: cada uno suma los datos de sus municipios por fracción de área<br>**Visualización:** Franco Guiragossian, a partir del análisis de Alvaro Franco Martins",
              "**Source:** Banco Central do Brasil (Pix open data, by municipality), IBGE (2026 population estimates) · Money moved, not income: the same money can be counted more than once, including transfers between one person's own accounts · ~110 km hexagons, each summing the data of its municipalities by area share<br>**Visualization:** Franco Guiragossian, based on Alvaro Franco Martins’s analysis")
dec <- if (LANG == "en") "." else ","; big <- if (LANG == "en") "," else "."
abs_q <- function(x) paste(formatC(x, format = "f", digits = 1, decimal.mark = dec), "Pix")
abs_v <- function(x) paste("R$", formatC(round(x), format = "d", big.mark = big))
leg_side <- tr(c("abaixo da média", "acima da média"), c("debajo del promedio", "encima del promedio"), c("below average", "above average"))

# discrete legend: 11 equal keys, labels on the edges between them
# the Brazil average is marked on the neutral key, with its value for the state on screen
mean_lab <- function(t) if (t < 0.5) {
  tr(paste0("Média do Brasil: <b>", abs_q(BR_QT), "</b> por habitante"), paste0("Promedio de Brasil: <b>", abs_q(BR_QT), "</b> por habitante"),
     paste0("Brazil average: <b>", abs_q(BR_QT), "</b> per inhabitant"))
} else {
  tr(paste0("Média do Brasil: <b>", abs_v(BR_VL), "</b> por habitante (", abs_v(BR_TK), " por Pix)"),
     paste0("Promedio de Brasil: <b>", abs_v(BR_VL), "</b> por habitante (", abs_v(BR_TK), " por Pix)"),
     paste0("Brazil average: <b>", abs_v(BR_VL), "</b> per inhabitant (", abs_v(BR_TK), " per Pix)"))
}
legend_plot <- function(t) {
  k <- tibble::tibble(x = 1:11, f = PAL)
  e <- tibble::tibble(x = 1:10 + 0.5, lab = ifelse(EDGES > 0, paste0("+", EDGES), sub("-", "−", EDGES)))
  e$lab[c(1, 10)] <- paste0(e$lab[c(1, 10)], "%")
  ggplot() + geom_tile(data = k, aes(x, 1, fill = f), width = 0.94, height = 0.5) + scale_fill_identity() +
    annotate("segment", x = 6, xend = 6, y = 0.7, yend = 1.55, colour = COL_INK, linewidth = 0.5) +
    ggtext::geom_richtext(aes(x = 6, y = 1.6, label = mean_lab(t)), family = FONT, size = pt2mm(9), colour = COL_INK,
                          vjust = 0, fill = NA, label.colour = NA, label.padding = unit(0, "pt")) +
    geom_text(data = e, aes(x, 0.55, label = lab), family = FONT, size = pt2mm(8.5), colour = COL_SUBTLE, vjust = 1) +
    annotate("text", x = c(0.6, 11.4), y = -0.05, label = paste0(c("← ", ""), leg_side, c("", " →")), hjust = c(0, 1),
             family = FONT, size = pt2mm(8.5), colour = COL_SUBTLE, vjust = 1) +
    scale_x_continuous(limits = c(0.4, 11.6), expand = c(0, 0)) + scale_y_continuous(limits = c(-0.45, 2.05)) +
    coord_cartesian(clip = "off") + theme_void() + theme(plot.margin = margin(4, 80, 0, 80))
}

# ---- One frame at blend t (0 = count, 1 = value) -----------------------------------------------------------
frame <- function(t) {
  # header: two state names, the active one in ink, with an underline that slides between them
  head <- ggplot() + xlim(0, 1) + ylim(0, 1) + theme_void() +
    annotate("text", x = 0.27, y = 0.55, label = st_a, family = FONT_TITLE, fontface = "bold", size = pt2mm(17),
             colour = mix(COL_INK, COL_OFF, t)) +
    annotate("text", x = 0.73, y = 0.55, label = st_b, family = FONT_TITLE, fontface = "bold", size = pt2mm(17),
             colour = mix(COL_OFF, COL_INK, t)) +
    annotate("text", x = 0.5, y = 0.55, label = "↔", family = FONT, size = pt2mm(13), colour = COL_OFF) +
    annotate("segment", x = 0.27 - 0.13 + 0.46 * t, xend = 0.27 + 0.13 + 0.46 * t, y = 0.08, yend = 0.08,
             linewidth = 1.6, colour = "#1F8F47", lineend = "round")
  z <- (1 - t) * hex$zq + t * hex$zv
  hex$cl <- band(z)
  map <- ggplot(hex) + geom_sf(aes(fill = PAL[cl]), colour = "#A3A3A3", linewidth = 0.3) + scale_fill_identity() +
    coord_sf(crs = CRS, datum = NA) + theme_void(base_family = FONT)
  b <- regs |> mutate(v = (1 - t) * iq + t * iv, name = factor(reg_name[regiao], rev(reg_name[ORDER])),
                      fill = PAL[band(log2(1 + v))],
                      lab = paste0(pct(v), "  ·  ", if (t < 0.5) abs_q(aq) else abs_v(av)))
  bars <- ggplot(b, aes(v, name)) +
    geom_col(aes(fill = fill), width = 0.66, colour = "#9A9A9A", linewidth = 0.2) +
    geom_vline(xintercept = 0, colour = COL_INK, linewidth = 0.4) +
    geom_text(aes(x = v + ifelse(v >= 0, 0.015, -0.015), label = lab, hjust = ifelse(v >= 0, 0, 1)),
              family = FONT, size = pt2mm(9.5), colour = COL_INK) +
    scale_fill_identity() + scale_x_continuous(limits = c(-0.62, 0.62)) +
    labs(x = NULL, y = NULL, title = tr("Cada região vs. a média do Brasil, por habitante", "Cada región vs. el promedio de Brasil, por habitante",
                                        "Each region vs. the Brazil average, per inhabitant")) +
    theme_void(base_family = FONT) +
    theme(axis.text.y = element_text(size = 10, colour = COL_INK, hjust = 1, margin = margin(r = 6)),
          plot.title = element_text(size = 9.5, colour = COL_SUBTLE, hjust = 0.5, margin = margin(b = 4)),
          plot.margin = margin(10, 40, 0, 20))
  (wrap_elements(full = head) / map / wrap_elements(full = legend_plot(t)) / wrap_elements(full = bars)) +
    plot_layout(heights = c(0.07, 1, 0.11, 0.3)) +
    plot_annotation(title = title, subtitle = subtitle, caption = caption,
      theme = theme(plot.background = element_rect(fill = "#FFFFFF", colour = NA), plot.margin = margin(20, 24, 12, 24),
        plot.title = ggtext::element_markdown(family = FONT_TITLE, face = "bold", size = 20, colour = COL_INK, lineheight = 1.15, margin = margin(b = 8)),
        plot.subtitle = ggtext::element_textbox_simple(family = FONT, size = 11.5, colour = COL_SUBTLE, lineheight = 1.3, margin = margin(b = 8)),
        plot.caption = ggtext::element_textbox_simple(family = FONT, size = 7.5, colour = COL_CAPTION, lineheight = 1.35, margin = margin(t = 8))))
}

# ---- Boomerang: hold count, morph to value, hold value, morph back (20 fps) ------------------------------------
FPS <- 20; HOLD <- 40; MORPH <- 18
ease <- function(s) (1 - cos(pi * s)) / 2
ts <- c(rep(0, HOLD), ease(seq_len(MORPH) / (MORPH + 1)), rep(1, HOLD), rev(ease(seq_len(MORPH) / (MORPH + 1))))
uniq <- unique(round(ts, 4))
for (u in uniq) {
  f <- file.path(FRAMES, sprintf("u_%.4f.png", u))
  ragg::agg_png(f, width = 1100, height = 1400, res = 140, background = "#FFFFFF"); print(frame(u)); invisible(dev.off())
}
files <- file.path(FRAMES, sprintf("u_%.4f.png", round(ts, 4)))
if (LANG == "pt") { file.copy(files[1], "output/pix_hex_anim_pt_quantidade.png", overwrite = TRUE)
                    file.copy(files[HOLD + MORPH + 1], "output/pix_hex_anim_pt_valor.png", overwrite = TRUE) }
gifski::gifski(files, gif_file = paste0("output/pix_hex_anim_", LANG, ".gif"), width = 1100, height = 1400, delay = 1 / FPS, progress = FALSE)
av::av_encode_video(rep(files, 3), output = paste0("output/pix_hex_anim_", LANG, ".mp4"), framerate = FPS, verbose = FALSE)
cat("saved output/pix_hex_anim_", LANG, ".gif / .mp4 (", length(uniq), "unique frames )\n", sep = "")
