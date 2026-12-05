# =============================================================================
# #30DayMapChallenge 2026 · shared look for every day
# source(here::here("R/theme_30dmc.R")) at the top of each day's script
# =============================================================================

library(ggplot2)
library(ggtext)
library(patchwork)
library(glue)
library(systemfonts)
library(ragg)

# ---- Canvas (4:5 → 2400 × 3000 px) --------------------------------------------

CANVAS_W   <- 8       # in
CANVAS_H   <- 10      # in
CANVAS_DPI <- 300

# ---- Font: Inter, loaded from fonts/ (no system install needed) ---------------

FONTS_DIR <- here::here("fonts")

register_font(
  name       = "Inter",
  plain      = file.path(FONTS_DIR, "Inter-Regular.ttf"),
  bold       = file.path(FONTS_DIR, "Inter-Bold.ttf"),
  italic     = file.path(FONTS_DIR, "Inter-Italic.ttf"),
  bolditalic = file.path(FONTS_DIR, "Inter-BoldItalic.ttf")
)
register_font(                                   # optical size for big text
  name  = "Inter Display",
  plain = file.path(FONTS_DIR, "InterDisplay-SemiBold.ttf"),
  bold  = file.path(FONTS_DIR, "InterDisplay-Bold.ttf")
)

FONT       <- "Inter"
FONT_TITLE <- "Inter Display"

# ---- Type scale (pt) -------------------------------------------------------------

FS_TITLE    <- 27
FS_SUBTITLE <- 12.5
FS_HEAD     <- 11    # panel headings
FS_BODY     <- 9.5   # labels inside panels
FS_SMALL    <- 8     # axis text, scale bars
FS_CAPTION  <- 9.5

pt2mm <- function(pt) pt / .pt                  # geom_text sizes are in mm

# ---- Colour tokens -------------------------------------------------------------
# Neutrals are fixed for the whole series; each day picks its own data colours.

COL_BG      <- "#FAF9F6"
COL_INK     <- "#1E1E1E"
COL_SUBTLE  <- "#5C5C5C"
COL_CAPTION <- "#8A8A8A"
COL_LAND    <- "#ECE9E2"   # focus area
COL_LAND_2  <- "#F3F1EC"   # context (neighbours)
COL_LINE    <- "#FFFFFF"   # internal boundaries on land
COL_RULE    <- "#C9C5BC"   # frames, reference lines

# ---- Maps --------------------------------------------------------------------------

CRS_AR <- "+proj=laea +lat_0=-38 +lon_0=-64 +datum=WGS84 +units=m +no_defs"

theme_map <- function() {
  theme_void(base_family = FONT) +
    theme(
      plot.background  = element_rect(fill = COL_BG, colour = NA),
      panel.background = element_rect(fill = COL_BG, colour = NA),
      plot.title = element_text(size = FS_HEAD, face = "bold", colour = COL_INK,
                                margin = margin(b = 6)),
      plot.subtitle = element_text(size = FS_SMALL, colour = COL_SUBTLE,
                                   margin = margin(b = 6))
    )
}

# ---- Header & footer ----------------------------------------------------------------

CAPTION_LABELS <- list(
  es = c(source = "Fuente", by = "Visualización", day = "Día"),
  en = c(source = "Source", by = "Visualization", day = "Day")
)

caption_30dmc <- function(day, theme, source, note = NULL, lang = "es",
                          by = "Franco Guiragossian · dataviz.ar") {
  lab <- CAPTION_LABELS[[lang]]
  stopifnot(!is.null(lab))
  glue(
    "**{lab[['source']]}:** {source}",
    if (!is.null(note)) "<br>{note}" else "",
    "<br>**{lab[['by']]}:** {by} · #30DayMapChallenge · ",
    "{lab[['day']]} {day}: {theme}"
  )
}

# Thousands separator per language: 4.748 (es) / 4,748 (en)
fmt_int_lang <- function(x, lang = "es") {
  if (lang == "en") format(x, big.mark = ",") else format(x, big.mark = ".", decimal.mark = ",")
}

# Wraps a patchwork in the standard title / subtitle / caption block
annotate_30dmc <- function(title, subtitle, caption) {
  plot_annotation(
    title = title, subtitle = subtitle, caption = caption,
    theme = theme(
      plot.background = element_rect(fill = COL_BG, colour = NA),
      plot.title = element_textbox_simple(
        family = FONT_TITLE, face = "bold", size = FS_TITLE, colour = COL_INK,
        lineheight = 1.05, margin = margin(b = 16)
      ),
      plot.subtitle = element_textbox_simple(
        family = FONT, size = FS_SUBTITLE, colour = COL_SUBTLE,
        lineheight = 1.3, margin = margin(b = 18)
      ),
      plot.caption = element_textbox_simple(
        family = FONT, size = FS_CAPTION, colour = COL_CAPTION,
        lineheight = 1.35, margin = margin(t = 16)
      ),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      plot.margin = margin(32, 32, 22, 32)
    )
  )
}

save_30dmc <- function(plot, file) {
  ggsave(file, plot, device = agg_png, width = CANVAS_W, height = CANVAS_H,
         units = "in", dpi = CANVAS_DPI, bg = COL_BG)
  invisible(file)
}
