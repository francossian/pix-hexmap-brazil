# Palette options for hex_anim.R: the "how much money" state drawn with five diverging palettes (11 bands).
# Run from the project root: Rscript R/palette_options.R -> output/paleta_opcoes.png
suppressMessages({library(sf); library(dplyr); library(ggplot2); library(patchwork)})
source("R/theme_30dmc.R")
sf_use_s2(FALSE)

MONTH <- 202610
CRS <- "+proj=aea +lat_1=-2 +lat_2=-22 +lat_0=-12 +lon_0=-54 +datum=WGS84 +units=m +no_defs"
HEX <- 190e3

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
  mutate(iq = aq / BR_QT - 1, iv = av / BR_VL - 1)
cat("Brazil:", round(BR_QT, 1), "Pix |", round(BR_VL), "R$ per inhabitant\n"); print(regs)
EDGES <- c(-50, -35, -25, -15, -5, 5, 15, 25, 35, 50)
band <- function(z) cut(100 * (2^z - 1), c(-Inf, EDGES, Inf), labels = FALSE)
NEU <- "#ECEBE7"
mk <- function(dark_lo, light_lo, light_hi, dark_hi) c(colorRampPalette(c(dark_lo, light_lo), space = "Lab")(5), NEU,
                                                     colorRampPalette(c(light_hi, dark_hi), space = "Lab")(5))
OPT <- list(
  "1 · Azul pizarra / durazno"   = mk("#A65A2E", "#F5DCC8", "#D9E3EE", "#2E5A87"),
  "2 · Violeta / mostaza"        = mk("#9A6B12", "#F2E2B8", "#E3DDEE", "#5B4A8B"),
  "3 · Turquesa / rosa (Tropic)" = mk("#B0487F", "#F0D3E3", "#CFE6E6", "#13777A"),
  "4 · Azul marino / coral"      = mk("#B5523F", "#F6D6CC", "#D5DFEE", "#253F73"),
  "5 · Actual (gov.br)"          = c("#7A3300", "#B35500", "#E07B1A", "#F4AE5C", "#FADBB0", NEU, "#D3E2F7", "#9DBEEC", "#5A8FDB", "#1F5BB8", "#0C326F"))
for (n in names(OPT)) cat(n, ":", paste(OPT[[n]], collapse = " "), "\n")
hex$cl <- band(hex$zv)
panel <- function(n) {
  p <- OPT[[n]]
  m <- ggplot(hex) + geom_sf(aes(fill = p[cl]), colour = "#FFFFFF", linewidth = 0.2) + scale_fill_identity() +
    coord_sf(crs = CRS, datum = NA) + theme_void(base_family = FONT) + labs(title = n) +
    theme(plot.title = element_text(family = FONT_TITLE, face = "bold", size = 11, hjust = 0.5, colour = COL_INK))
  s <- ggplot(data.frame(x = 1:11, f = p)) + geom_tile(aes(x, 1, fill = f), width = 0.94) + scale_fill_identity() +
    geom_text(aes(x, 0.2, label = f), family = FONT, size = pt2mm(5), angle = 90, hjust = 1, colour = COL_SUBTLE) +
    scale_y_continuous(limits = c(-0.9, 1.5)) + theme_void()
  m / s + plot_layout(heights = c(1, 0.28))
}
pl <- wrap_plots(lapply(names(OPT), \(n) wrap_elements(full = panel(n))), nrow = 2) +
  plot_annotation(title = "Opções de paleta · estado \"Quanto dinheiro\"", theme = theme(plot.title = element_text(family = FONT_TITLE, face = "bold", size = 15),
                  plot.background = element_rect(fill = "#FFFFFF", colour = NA)))
ggsave("output/paleta_opcoes.png", pl, device = ragg::agg_png, width = 12, height = 8.5, dpi = 150, bg = "#FFFFFF")
