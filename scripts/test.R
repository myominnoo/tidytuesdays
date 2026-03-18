# ============================================================
# TidyTuesday 2026-03-10 | CAPphrase
# "How likely is it, though?" — corrected version
# ============================================================
# install.packages(c("tidyverse","showtext","cowplot","ragg"))
# ============================================================

library(tidyverse)
library(showtext)
library(cowplot)

# ── 1. Fonts ──────────────────────────────────────────────────────────────────
font_add_google("Space Mono", "space_mono") # monospaced body
font_add_google("Libre Baskerville", "baskerville") # bold caption headline
showtext_auto()
showtext_opts(dpi = 300)

# ── 2. Colours ────────────────────────────────────────────────────────────────
col_bg_outer <- "#c8c4bb" # warm grey outer frame (mat)
col_bg_dark <- "#141414" # near-black for the inner chart area
col_text <- "#ccc8c0" # muted off-white – axes, title, labels
col_caption_head <- "#dedad3" # slightly brighter – caption headline
col_attr <- "#888884" # muted – attribution small text
col_point <- "white"
col_vline <- "#2e2e2e" # subtle dark vertical rules

# ── 3. Data ───────────────────────────────────────────────────────────────────
absolute_judgements <- readr::read_csv(
  paste0(
    "https://raw.githubusercontent.com/rfordatascience/tidytuesday/",
    "main/data/2026/2026-03-10/absolute_judgements.csv"
  ),
  show_col_types = FALSE
)

# KEY FIX: arrange DESCENDING so "Almost No Chance" (lowest median) ends up
# at the TOP of the y-axis and "Will Happen" at the BOTTOM.
# ggplot draws factor level 1 at the bottom, so descending order = lowest at top.
phrase_order <- absolute_judgements |>
  group_by(term) |>
  summarise(med = median(probability, na.rm = TRUE), .groups = "drop") |>
  arrange(desc(med)) |>
  pull(term)

plot_data <- absolute_judgements |>
  filter(!is.na(probability)) |>
  mutate(term = factor(term, levels = phrase_order))

# ── 4. Main plot – ALL dark background ────────────────────────────────────────
# By making plot.background dark (not just panel.background), the axis text
# and title all sit on the dark area. cowplot will add the grey outer frame.

p <- ggplot(plot_data, aes(x = probability, y = term)) +

  # Subtle vertical reference lines
  geom_vline(
    xintercept = c(0, 25, 50, 75, 100),
    colour = col_vline,
    linewidth = 0.28
  ) +

  # Semi-transparent squares — alpha stacks at dense points (round numbers glow)
  geom_point(
    shape = 15,
    size = 1.55,
    alpha = 0.045,
    colour = col_point
  ) +

  scale_x_continuous(
    breaks = c(0, 25, 50, 75, 100),
    labels = c("0%", "25%", "50%", "75%", "100%"),
    limits = c(-2, 102),
    position = "top",
    expand = c(0, 0)
  ) +
  scale_y_discrete(expand = expansion(add = c(0.6, 0.6))) +

  labs(
    title = "How likely is it, though?",
    x = NULL,
    y = NULL
  ) +

  theme_minimal(base_family = "space_mono") +
  theme(
    # Both plot AND panel backgrounds are dark —
    # this ensures axis text is always on dark, not grey
    plot.background = element_rect(fill = col_bg_dark, colour = NA),
    panel.background = element_rect(fill = col_bg_dark, colour = NA),

    plot.title = element_text(
      colour = col_text,
      size = 13,
      hjust = 0,
      family = "space_mono",
      margin = margin(t = 10, b = 4)
    ),
    plot.title.position = "panel",

    axis.text.x.top = element_text(
      colour = col_text,
      size = 9,
      family = "space_mono",
      margin = margin(b = 2)
    ),
    axis.ticks.x.top = element_blank(),

    axis.text.y = element_text(
      colour = col_text,
      size = 8,
      family = "space_mono",
      hjust = 1,
      margin = margin(r = 5)
    ),
    axis.ticks.y = element_blank(),

    panel.grid = element_blank(),
    plot.margin = margin(t = 10, r = 18, b = 10, l = 8)
  )

# ── 5. Compose with cowplot ───────────────────────────────────────────────────
# Layer order:
#   1. Grey rect covering the whole canvas (outer frame / mat)
#   2. Dark plot positioned above centre
#   3. Caption headline (bold serif) centred below the plot
#   4. Attribution (small monospace) below that

final <- ggdraw() +
  # Grey outer background
  draw_grob(
    grid::rectGrob(gp = grid::gpar(fill = col_bg_outer, col = NA))
  ) +
  # Main dark plot (occupies top ~77% of canvas)
  draw_plot(
    p,
    x = 0.025,
    y = 0.21,
    width = 0.955,
    height = 0.76
  ) +
  # Bold caption headline
  draw_label(
    paste0("One thing\u2019s for sure, we like round numbers."),
    x = 0.5,
    y = 0.135,
    hjust = 0.5,
    fontfamily = "baskerville",
    fontface = "bold",
    size = 17,
    colour = "#2a2823" # dark text on grey background
  ) +
  # Small attribution text
  draw_label(
    paste0(
      "Data Visualisation: Cara Thompson, Building Stories with Data LTD\n",
      "Source: Kucharski AJ (2026) CAPphrase, doi: 10.5281/zenodo.18750055",
      "  #TidyTuesday"
    ),
    x = 0.5,
    y = 0.055,
    hjust = 0.5,
    fontfamily = "space_mono",
    size = 7,
    colour = col_attr
  ) +
  theme(plot.background = element_rect(fill = col_bg_outer, colour = NA))

# ── 6. Save ───────────────────────────────────────────────────────────────────
out_file <- "probability_phrases.png"

ragg::agg_png(
  out_file,
  width = 9,
  height = 8,
  units = "in",
  res = 300,
  background = col_bg_outer
)
print(final)
invisible(dev.off())

message("Saved: ", out_file)
