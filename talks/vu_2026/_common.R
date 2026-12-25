# _common.R -- shared plotting constants for the Bern research talk.
# Copied from ShortWS_CognitiveModelling_bmm/_common.R.
#
# Source from the deck with a relative path: source("_common.R").
# here::here() would resolve to the job-applications repo root, not this folder.
#
# The colors match custom.scss and are a colorblind-safe blue/orange pair.

wk_colors <- c(
  blue   = "#0028a5",  # primary: data, model predictions
  orange = "#dc6800",  # accent: highlights, reference lines
  grey   = "#7f7f7f"   # de-emphasis: chance lines, raw-data background
)

# Shared ggplot2 theme -- large base size for projection.
theme_workshop <- function(base_size = 18) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(face = "bold"),
      # transparent, so no grey box sits around a figure on the slide
      plot.background = ggplot2::element_rect(fill = "transparent", colour = NA),
      panel.background = ggplot2::element_rect(fill = "transparent", colour = NA),
      legend.background = ggplot2::element_rect(fill = "transparent", colour = NA)
    )
}

# PNGs with a transparent background (the deck has no global figure frame)
knitr::opts_chunk$set(dev.args = list(bg = "transparent"))
