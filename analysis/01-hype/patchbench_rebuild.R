# Overfit, Case 01: OpenAI's PatchBench slide
#
# What this script does:
#   1. Loads the scores shown on OpenAI's "Cyber at the Frontier" keynote slides (Nov 12, 2026)
#   2. Works out how much the cut-off y-axis (starting at 65%) blows up the gaps (Tufte's lie factor)
#   3. Makes three charts for the case page:
#        - before_after.png    the slide's cut-off axis next to an honest zero-based axis
#        - patchbench_honest.png   the honest PatchBench chart on its own
#        - both_benchmarks.png      PatchBench and ExploitGym on the same zero-based scale
#
# Run it from this folder (analysis/01-hype). Charts are saved to docs/assets/img.
# Packages: ggplot2, patchwork

library(ggplot2)
library(patchwork)

out_dir <- file.path("..", "..", "docs", "assets", "img")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# ---------- data ----------

scores <- read.csv("patchbench_data.csv")
scores$model <- factor(scores$model,
                       levels = c("GPT-6 Astra", "GPT-6 Cyber", "Upcoming Cyber Model"))
scores$released <- ifelse(scores$released == "yes", "Released", "Not released yet")
scores$released <- factor(scores$released, levels = c("Released", "Not released yet"))

patch <- subset(scores, benchmark == "PatchBench")

# ---------- how much does the cut-off axis exaggerate? ----------
# The slide's y-axis starts at 65%, so each bar is only drawn from 65 up.
# Tufte's lie factor = (size of the change shown in the picture) / (size of the change in the data)

baseline <- 65
astra    <- patch$score[patch$model == "GPT-6 Astra"]

patch$drawn_height <- patch$score - baseline
patch$looks_x_astra <- patch$drawn_height / (astra - baseline)  # how many times taller it LOOKS
patch$really_x_astra <- patch$score / astra                       # how many times higher it IS

change_in_picture <- (patch$drawn_height - (astra - baseline)) / (astra - baseline)
change_in_data    <- (patch$score - astra) / astra
patch$lie_factor  <- ifelse(change_in_data == 0, NA, change_in_picture / change_in_data)

cat("\nPatchBench: what the slide shows vs. what the numbers say\n")
print(patch[, c("model", "score", "drawn_height", "looks_x_astra", "really_x_astra", "lie_factor")],
      row.names = FALSE, digits = 3)
cat("\nA lie factor of 1 means the picture is honest. Tufte says anything past 1.05 or below 0.95 is a distortion.\n\n")

# ---------- shared look (matches the Overfit site) ----------

ink      <- "#1A1A1A"
muted    <- "#6B6B6B"
rule     <- "#D8D6D0"
bg       <- "#F7F6F3"
released_fill <- "#4A4A4A"
red      <- "#B8473B"

font <- if ("Inter" %in% systemfonts::system_fonts()$family) "Inter" else "sans"

theme_overfit <- function() {
  theme_minimal(base_family = font, base_size = 13) +
    theme(
      plot.background  = element_rect(fill = bg, colour = NA),
      panel.background = element_rect(fill = bg, colour = NA),
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      panel.grid.major.y = element_line(colour = rule, linewidth = 0.4),
      axis.text   = element_text(colour = muted),
      axis.title  = element_text(colour = muted, size = 11),
      plot.title  = element_text(colour = ink, face = "bold", size = 16),
      plot.subtitle = element_text(colour = muted, size = 11.5, margin = margin(b = 12)),
      plot.caption  = element_text(colour = muted, size = 9, hjust = 0, margin = margin(t = 12)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      legend.position = "none",
      plot.margin = margin(16, 20, 12, 16)
    )
}

# Released models get a solid fill. The unreleased model gets an outline only,
# because nobody outside OpenAI can check its score.
bar_layer <- function() {
  geom_col(aes(fill = released, colour = released, linetype = released),
           width = 0.62, linewidth = 0.8)
}
bar_scales <- list(
  scale_fill_manual(values = c("Released" = released_fill, "Not released yet" = bg)),
  scale_colour_manual(values = c("Released" = released_fill, "Not released yet" = red)),
  scale_linetype_manual(values = c("Released" = "solid", "Not released yet" = "22"))
)
model_labels <- scale_x_discrete(labels = c("GPT-6 Astra", "GPT-6 Cyber",
                                            "Upcoming model\n(not released)"))
value_labels <- geom_text(aes(label = sprintf("%.1f%%", score)),
                          vjust = -0.6, family = font, fontface = "bold",
                          colour = ink, size = 4.2)

source_note <- "Source: OpenAI, \"Cyber at the Frontier\" keynote livestream, Nov 12, 2026. Scores as shown on OpenAI's slide."

# ---------- chart 1: before / after ----------

# Left: same axis range as OpenAI's slide (65% to 80%)
slide_version <- ggplot(patch, aes(model, score)) +
  bar_layer() + bar_scales + model_labels + value_labels +
  coord_cartesian(ylim = c(65, 81), expand = FALSE) +
  scale_y_continuous(breaks = seq(65, 80, 5), labels = function(x) paste0(x, "%")) +
  labs(title = "How OpenAI drew it",
       subtitle = "The y-axis starts at 65%, so an 8-point gap\nlooks like the new model more than doubled",
       x = NULL, y = "Share of bugs fixed") +
  theme_overfit()

# Right: the same numbers with the axis starting at zero
honest_version <- ggplot(patch, aes(model, score)) +
  bar_layer() + bar_scales + model_labels + value_labels +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%"), expand = c(0, 0)) +
  labs(title = "Same numbers, axis starting at 0",
       subtitle = "All three models fix most bugs. The new one\nis about 8 points ahead of GPT-6 Astra",
       x = NULL, y = "Share of bugs fixed") +
  theme_overfit()

before_after <- (slide_version | honest_version) +
  plot_annotation(
    title = "PatchBench: how often each model fixes a planted bug without breaking anything else",
    caption = source_note,
    theme = theme_overfit() + theme(plot.title = element_text(size = 17, face = "bold", colour = ink))
  )

ggsave(file.path(out_dir, "case01_before_after.png"), before_after,
       width = 12, height = 6.2, dpi = 200, bg = bg)

# ---------- chart 2: the honest chart on its own ----------

honest_alone <- honest_version +
  labs(title = "PatchBench: a real but modest gain",
       subtitle = "Share of planted bugs each model fixed without breaking anything else. Axis starts at 0.",
       caption = paste(strwrap(paste(source_note, "The upcoming model is drawn as an outline because it isn't released and its score can't be checked."), width = 120), collapse = "\n"))

ggsave(file.path(out_dir, "case01_patchbench_honest.png"), honest_alone,
       width = 8, height = 6, dpi = 200, bg = bg)

# ---------- chart 3: breaking in vs. fixing, same scale ----------

scores$benchmark <- factor(scores$benchmark,
                           levels = c("ExploitGym", "PatchBench"),
                           labels = c("ExploitGym: writing an attack for a known bug",
                                      "PatchBench: fixing a bug without breaking anything"))

both <- ggplot(scores, aes(model, score)) +
  bar_layer() + bar_scales + model_labels + value_labels +
  facet_wrap(~ benchmark) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%"), expand = c(0, 0)) +
  labs(title = "The new model jumps ahead at breaking in, and only inches ahead at fixing",
       subtitle = "Both benchmarks on the same zero-based scale",
       x = NULL, y = "Success rate",
       caption = paste(strwrap(paste(source_note,
                       "ExploitGym scores are the end points of OpenAI's lines, where models were given different amounts of thinking time."), width = 170), collapse = "\n")) +
  theme_overfit() +
  theme(strip.text = element_text(colour = ink, face = "bold", size = 12, hjust = 0),
        panel.spacing = unit(2, "lines"))

ggsave(file.path(out_dir, "case01_both_benchmarks.png"), both,
       width = 12, height = 6.2, dpi = 200, bg = bg)

cat("Saved charts to", normalizePath(out_dir), "\n")
