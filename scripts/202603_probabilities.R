# Setup ----
library(ggplot2)

sysfonts::font_add_google("Space Mono", "space_mono") # monospaced body
sysfonts::font_add_google("Libre Baskerville", "baskerville") # bold caption headline
showtext::showtext_auto()
showtext::showtext_opts(dpi = 300)

probabilities <- tidytuesdayR::tt_load("2026-03-10")

# Get the data ready

phrase_order <- probabilities$absolute_judgements |>
  dplyr::group_by(term) |>
  dplyr::summarise(mean = mean(probability)) |>
  dplyr::arrange(mean) |>
  dplyr::pull(term)

# Plot it!
plot_data <-
  probabilities$absolute_judgements |>
  dplyr::mutate(
    term = factor(term, levels = phrase_order),
    term = forcats::fct_rev(term),
  )


col_point <- "white"
col_text <- "black" # muted off-white – axes, title, labels

# main plot

plot_data |>
  ggplot(
    aes(x = probability, y = term)
  ) +
  geom_point(
    shape = 15,
    size = 6,
    alpha = 0.01,
    color = "red",
  ) +
  scale_x_continuous(
    position = "top",
    labels = function(x) paste0(x, "%"),
    limits = c(-2, 102),
    expand = expansion(add = c(0.9, 0.9)),
    breaks = seq(0, 100, 25)
  ) +
  scale_y_discrete(
    expand = expansion(add = c(0.6, 0.6))
  ) +
  labs(
    title = "How likely is 'likely'?",
    subtitle = "We all mean something different.",
    caption = "'The words sound precise. The numbers say otherwise.' Data viz by Myo\nSource: Kucharski AJ (2026) CAPphrase, doi: 10.5281/zenodo.18750055",
    x = NULL,
    y = NULL,
  ) +
  theme_minimal(
    base_size = 20,
    base_family = "space_mono",
  ) +
  theme(
    plot.title = element_text(
      colour = "#2a2823",
      size = 28,
      face = "bold",
      hjust = 0,
      margin = margin(t = 10, b = 10)
    ),
    plot.subtitle = element_text(
      colour = "#2a2823",
      size = 18,
      face = "italic",
      hjust = 0,
      margin = margin(t = 0, b = 20)
    ),
    plot.caption = element_text(
      colour = "#2a2823",
      size = 12,
      face = "italic",
      margin = margin(t = 10, b = 20)
    ),
    axis.text.x.top = element_text(
      colour = col_text,
      margin = margin(b = 2)
    ),
    axis.ticks.x.top = element_blank(),
    axis.text.y = element_text(
      colour = col_text,
      hjust = 1,
      margin = margin(r = 5)
    ),
    axis.ticks.y = element_blank(),

    panel.grid = element_blank(),
    plot.margin = margin(t = 10, r = 18, b = 10, l = 8),
  ) +
  geom_vline(
    xintercept = seq(0, 100, 25),
    color = "white",
    linewidth = 0.28,
  )


# Final export ----
ggsave(
  filename = here::here("plots", "202603_probabilities.png"),
  dpi = 400,
  width = 10,
  height = 7
)
