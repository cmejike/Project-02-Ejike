# =============================================================================
# fig_theme.R  -  shared look for every figure (sourced by scripts 02-04)
# Warm palette, checked for color-blind separation with the dataviz validator.
# The same colors are used in the slides and the explorer app.
# =============================================================================

PAL <- list(
  ink       = "#2b2622",   # text
  muted     = "#6b5e55",   # secondary text
  grid      = "#efe6dc",   # gridlines
  bg        = "#fffdf9",   # figure background
  present   = "#d9653b",   # terracotta: symptom reported
  absent    = "#1f7fa6",   # teal: symptom absent / resolved
  absent_lt = "#6fb3d3",   # light teal: absent, never present
  missing   = "#ece5dc",   # warm gray: no data
  censored  = "#7a6a5e",   # dark warm gray: follow-up ended
  ramp      = c("#7fb6d0", "#4a95ba", "#1f6f93", "#0f4560")  # ordinal (infection year)
)

theme_lc <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      text = ggplot2::element_text(color = PAL$ink),
      axis.text = ggplot2::element_text(color = PAL$muted),
      legend.position = "top", legend.justification = "left",
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = PAL$grid, linewidth = 0.3),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0, size = base_size - 1,
                                         color = PAL$ink),
      plot.title = ggplot2::element_text(face = "bold"),
      plot.title.position = "plot",
      plot.subtitle = ggplot2::element_text(color = PAL$muted),
      plot.caption = ggplot2::element_text(color = PAL$muted, hjust = 0),
      plot.background = ggplot2::element_rect(fill = PAL$bg, color = NA),
      panel.background = ggplot2::element_rect(fill = PAL$bg, color = NA)
    )
}

save_fig <- function(plot, file, width, height) {
  dir.create(here::here("images"), showWarnings = FALSE)
  ggplot2::ggsave(here::here("images", file), plot, width = width, height = height,
                  dpi = 300, bg = PAL$bg)
}
