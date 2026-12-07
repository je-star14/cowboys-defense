# Shared set-up for the analysis scripts: paths, palette, chart theme, small formatters.

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})
source(file.path("R", "features.R"))

OUT <- "outputs"
PROC <- file.path("data", "processed")
dir.create(OUT, showWarnings = FALSE)
dir.create(PROC, showWarnings = FALSE, recursive = TRUE)
SEASONS <- 2016:2026
FOCUS <- 2025:2026
PARSONS_DAL <- 2021:2024

# Palette (dataviz reference instance): blue = Dallas / Parsons, orange = second series, grey = league.
COL_FOCUS <- "#257de0"; COL_ALT <- "#f47230"; COL_LEAGUE <- "#9a9a9a"; COL_TEXT <- "#191919"
theme_proj <- function() {
  theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "#ececec", linewidth = 0.3),
          plot.title = element_text(face = "bold", colour = COL_TEXT),
          plot.subtitle = element_text(colour = "#666666"),
          plot.caption = element_text(colour = "#666666", hjust = 0),
          axis.text = element_text(colour = "#666666"),
          legend.position = "top", legend.justification = "left",
          plot.background = element_rect(fill = "white", colour = NA))
}
fmt_pct <- function(x, d = 0) sprintf(paste0("%.", d, "f%%"), 100 * x)
ordinal <- function(n) paste0(n, ifelse(n %% 100 %in% 11:13, "th",
                                         c("th", "st", "nd", "rd", rep("th", 6))[n %% 10 + 1]))
