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

old_prompts <- prompts$prompts_per_day[prompts$label == "Guessed usage behind the 39M claim"]
new_prompts <- prompts$prompts_per_day[prompts$label == "OpenAI's latest official count"]
double_prompts <- prompts$prompts_per_day[prompts$label == "If usage has doubled since then"]

viral_ml   <- water$ml_per_prompt[water$label == "Viral claim (2024 email estimate)"]
revised_ml <- water$ml_per_prompt[water$label == "Researcher's revised total"]
cooling_ml <- water$ml_per_prompt[water$label == "Researcher's revised cooling only"]

gal <- function(ml, n) ml * n / ml_per_gallon

# ---------- 1. where 39 million came from ----------
viral_gal <- gal(viral_ml, old_prompts)
cat(sprintf("519 mL x %s responses a day = %.1f million liters = %.1f million gallons a day\n",
            format(old_prompts, big.mark = ",", scientific = FALSE), viral_ml * old_prompts / 1e9, viral_gal / 1e6))

# ---------- 2. what changed, same scope (cooling + power plants) ----------
# The viral number counted power-plant water too, so the fair comparison is the
# researcher's revised TOTAL (15 mL), not his cooling-only number (5 mL).
cat(sprintf("\nWater per prompt fell %.0fx (519 mL to 15 mL). Prompts a day grew %.1fx (285M to 2.5B).\n",
            viral_ml / revised_ml, new_prompts / old_prompts))
cat(sprintf("Updated total at OpenAI's last official count: %.1f million gallons a day\n", gal(revised_ml, new_prompts) / 1e6))
cat(sprintf("Updated total if usage has doubled since:     %.1f million gallons a day\n", gal(revised_ml, double_prompts) / 1e6))
cat(sprintf("For 39 million to be right at 15 mL a prompt, ChatGPT would need %.1f billion prompts a day,\n",
            39e6 * ml_per_gallon / revised_ml / 1e9))
cat(sprintf("about %.1f times OpenAI's last official count.\n", 39e6 * ml_per_gallon / revised_ml / new_prompts))
cat(sprintf("\nOnly about a third of the 15 mL is on-site cooling (%.0f mL), so \"for cooling\" is mislabeled too.\n", cooling_ml))

# For scale: the US uses about 322 billion gallons of water a day (USGS)
us_daily <- 322e9
cat(sprintf("The doubled-usage total is %.4f%% of US daily water use.\n", 100 * gal(revised_ml, double_prompts) / us_daily))

# OpenAI's own 0.32 mL is printed for reference only. It's company-reported with no
# published method, so it isn't used in the chart.
cat(sprintf("(For reference only: OpenAI's 0.32 mL would give %.2f million gallons a day.)\n",
            gal(water$ml_per_prompt[water$label == "OpenAI's stated figure"], new_prompts) / 1e6))

# ---------- 3. chart ----------

bars <- data.frame(
  label = c("What the TikTok said",
            "Updated estimate, at OpenAI's\nlast official count (2.5B prompts a day)",
            "Updated estimate, if usage\nhas doubled since (5B prompts a day)"),
  gallons_per_day = c(viral_gal, gal(revised_ml, new_prompts), gal(revised_ml, double_prompts)),
  kind = c("viral", "reported", "whatif")
)
bars$label <- factor(bars$label, levels = rev(bars$label))
bars$text <- sprintf("%.1f million", bars$gallons_per_day / 1e6)

ink <- "#1A1A1A"; muted <- "#6B6B6B"; rule <- "#D8D6D0"; bg <- "#F7F6F3"
font <- if ("Inter" %in% systemfonts::system_fonts()$family) "Inter" else "sans"

chart <- ggplot(bars, aes(gallons_per_day / 1e6, label)) +
  geom_col(aes(fill = kind, colour = kind, linetype = kind), width = 0.6, linewidth = 0.9) +
  geom_text(aes(label = text), hjust = -0.1, family = font, fontface = "bold", colour = ink, size = 4.3) +
  scale_fill_manual(values = c(viral = "#B8473B", reported = "#4A4A4A", whatif = "#F7F6F3"), guide = "none") +
  scale_colour_manual(values = c(viral = "#B8473B", reported = "#4A4A4A", whatif = "#4A4A4A"), guide = "none") +
  scale_linetype_manual(values = c(viral = "solid", reported = "solid", whatif = "22"), guide = "none") +
  scale_x_continuous(limits = c(0, 46), breaks = seq(0, 40, 10), expand = c(0, 0),
                     labels = function(x) paste0(x, "M")) +
  labs(title = "ChatGPT's daily water use: the viral number vs. the researcher's own update",
       subtitle = "Gallons per day, counting both data center cooling and power plants, the same scope as the viral number.",
       x = "Million gallons per day", y = NULL,
       caption = paste(strwrap(paste(
         "The viral 39 million = 519 mL per 100-word email (Washington Post and UC Riverside, 2024) x 285 million responses a day (a guess from Feb 2025 weekly users, not a reported count).",
         "Updated estimate = about 15 mL per GPT-4 prompt, Shaolei Ren (UC Riverside), in his email exchange with Andy Masley (May 2026), as reported by Forbes and The Atlantic (July 2026).",
         "2.5 billion prompts a day = OpenAI to Axios, July 2025, its latest official count. The dashed bar is a what-if, not a reported number. Math by Sarah Hughes."), width = 150), collapse = "\n")) +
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

ggsave(file.path(out_dir, "case03_water_estimates.png"), chart, width = 11, height = 4.8, dpi = 200, bg = bg)
cat("\nSaved chart to", normalizePath(out_dir), "\n")
