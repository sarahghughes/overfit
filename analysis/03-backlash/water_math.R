# Overfit, Case 03: "ChatGPT uses 39 million gallons of water a day"
#
# What this script does:
#   1. Rebuilds the viral 39 million gallons a day from the two numbers it came from
#   2. Redoes the math with newer per-prompt estimates and OpenAI's latest prompt count
#   3. Makes one chart for the case page
#
# Run it from this folder (analysis/03-backlash). The chart is saved to docs/assets/img.
# Packages: ggplot2

library(ggplot2)

out_dir <- file.path("..", "..", "docs", "assets", "img")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

ml_per_gallon <- 3785.41

water   <- read.csv("water_estimates.csv")
prompts <- read.csv("prompts.csv")

old_prompts <- prompts$prompts_per_day[prompts$label == "Old usage count behind the 39M claim"]
new_prompts <- prompts$prompts_per_day[prompts$label == "OpenAI's latest public count"]

# ---------- 1. where 39 million came from ----------

viral_ml <- water$ml_per_prompt[water$label == "Viral claim (2024 email estimate)"]
viral_gal <- viral_ml * old_prompts / ml_per_gallon
cat(sprintf("519 mL x %s responses a day = %.1f million liters = %.1f million gallons a day\n",
            format(old_prompts, big.mark = ",", scientific = FALSE), viral_ml * old_prompts / 1e9, viral_gal / 1e6))

# What per-prompt amount would 39 million gallons need at today's prompt count?
needed_ml <- 39e6 * ml_per_gallon / new_prompts
cat(sprintf("At 2.5 billion prompts a day, 39 million gallons would mean %.0f mL per prompt\n", needed_ml))

# ---------- 2. the same math with newer numbers ----------

newer <- subset(water, label != "Viral claim (2024 email estimate)")
newer$gallons_per_day <- newer$ml_per_prompt * new_prompts / ml_per_gallon
cat("\nWith OpenAI's latest count of 2.5 billion prompts a day:\n")
print(newer[, c("label", "ml_per_prompt", "counts", "gallons_per_day")], row.names = FALSE, digits = 3)

# For scale: the US uses about 322 billion gallons of water a day (USGS)
us_daily <- 322e9
cat(sprintf("\nEven the highest newer estimate is %.4f%% of US daily water use.\n",
            100 * max(newer$gallons_per_day) / us_daily))

# ---------- 3. chart ----------

bars <- rbind(
  data.frame(label = "What the TikTok said", gallons_per_day = viral_gal, kind = "viral"),
  data.frame(label = c("Researcher's revised estimate\n(cooling + power plants)",
                       "Researcher's revised estimate\n(cooling only)",
                       "OpenAI's own figure\n(cooling only, no method published)"),
             gallons_per_day = newer$gallons_per_day[match(c("Researcher's revised total",
                                                             "Researcher's revised cooling only",
                                                             "OpenAI's stated figure"), newer$label)],
             kind = "newer")
)
bars$label <- factor(bars$label, levels = rev(bars$label))
bars$text <- ifelse(bars$gallons_per_day >= 1e6,
                    sprintf("%.1f million", bars$gallons_per_day / 1e6),
                    sprintf("%s", format(round(bars$gallons_per_day, -3), big.mark = ",")))

ink <- "#1A1A1A"; muted <- "#6B6B6B"; rule <- "#D8D6D0"; bg <- "#F7F6F3"
font <- if ("Inter" %in% systemfonts::system_fonts()$family) "Inter" else "sans"

chart <- ggplot(bars, aes(gallons_per_day / 1e6, label)) +
  geom_col(aes(fill = kind), width = 0.6) +
  geom_text(aes(label = text), hjust = -0.1, family = font, fontface = "bold", colour = ink, size = 4.3) +
  scale_fill_manual(values = c(viral = "#B8473B", newer = "#4A4A4A"), guide = "none") +
  scale_x_continuous(limits = c(0, 46), breaks = seq(0, 40, 10), expand = c(0, 0),
                     labels = function(x) paste0(x, "M")) +
  labs(title = "ChatGPT's daily water use: the viral number vs. newer estimates",
       subtitle = "Gallons per day. Newer estimates use OpenAI's latest count of 2.5 billion prompts a day.",
       x = "Million gallons per day", y = NULL,
       caption = paste(strwrap(paste(
         "The viral 39 million = 519 mL per 100-word email (Washington Post and UC Riverside, 2024) x 285 million responses a day (an old usage count).",
         "Revised estimates from Shaolei Ren (UC Riverside), reported in The Atlantic, Aug 2026. OpenAI figure from Sam Altman, June 2025.",
         "Prompt count from OpenAI to Axios, July 2025. Math by Sarah Hughes."), width = 150), collapse = "\n")) +
  theme_minimal(base_family = font, base_size = 13) +
  theme(plot.background = element_rect(fill = bg, colour = NA),
        panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line(colour = rule, linewidth = 0.4),
        axis.text.y = element_text(colour = ink, size = 12, lineheight = 0.95),
        axis.text.x = element_text(colour = muted), axis.title.x = element_text(colour = muted, size = 11),
        plot.title = element_text(colour = ink, face = "bold", size = 16),
        plot.subtitle = element_text(colour = muted, size = 11.5, margin = margin(b = 12)),
        plot.caption = element_text(colour = muted, size = 9, hjust = 0, margin = margin(t = 12)),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.margin = margin(16, 20, 12, 16))

ggsave(file.path(out_dir, "case03_water_estimates.png"), chart, width = 11, height = 5.6, dpi = 200, bg = bg)
cat("\nSaved chart to", normalizePath(out_dir), "\n")
