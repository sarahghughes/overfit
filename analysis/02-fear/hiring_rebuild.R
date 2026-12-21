# Overfit, Case 02: "Entry-level hiring dried up after ChatGPT"
#
# What this script does:
#   1. (Optional) Builds a small summary file from my thesis data, the public Census QWI
#      panel matched to Felten, Raj and Seamans' AI industry exposure score (AIIE).
#      This part only runs if the thesis folder is on your computer.
#   2. Compares hiring and employment for 22-24 year olds and 35-54 year olds in the most
#      AI-exposed fifth of industries and in all other industries, indexed to 2019.
#   3. Works out a simple before-and-after gap and makes two charts for the case page.
#
# The point: if AI were making firms stop hiring young people, young hiring should fall
# more than older hiring in the exposed industries. This checks whether it did.
#
# Run it from this folder (analysis/02-fear). Charts are saved to docs/assets/img.
# Packages: ggplot2

library(ggplot2)

out_dir <- file.path("..", "..", "docs", "assets", "img")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# ---------- 1. build the summary from the thesis panel (skipped if it isn't there) ----------
# Thesis replication files: "The Early-Career Employment Drop in AI-Exposed Industries:
# How Robust Is It?" (Hughes, Bates College, 2026). The two panels below are built by the
# thesis scripts build_age3.py and build_flows_panel.py from QWI zips pulled from
# ledextract.ces.census.gov (all states minus MI, AK and PR, private, 4-digit NAICS).

thesis_dir <- Sys.getenv("THESIS_DIR", file.path("..", "..", "..", "..", "econ thesis", "data", "cleaned"))
panel_file <- file.path(thesis_dir, "analysis_age3_2015q1-2025q3.csv")
flows_file <- file.path(thesis_dir, "analysis_flows_age19-54_2015q1-2025q3.csv")

if (file.exists(panel_file) && file.exists(flows_file)) {
  cat("Building the summary from the thesis panel...\n")
  a3 <- read.csv(panel_file, colClasses = c(industry = "character"))
  fl <- read.csv(flows_file, colClasses = c(industry = "character"))

  # Top fifth = the most AI-exposed industries (by AIIE) that together hold 20% of
  # 2022 employment for ages 19-54. Same rule as the thesis.
  e22 <- aggregate(Emp ~ industry + quarter, subset(fl, year == 2022), sum)
  e22 <- aggregate(Emp ~ industry, e22, mean)
  names(e22)[2] <- "emp_2022"
  ind <- merge(unique(a3[, c("industry", "sector", "aiie")]), e22)
  ind <- ind[order(-ind$aiie), ]
  ind$share_above <- (cumsum(ind$emp_2022) - ind$emp_2022) / sum(ind$emp_2022)
  ind$top_fifth <- ind$share_above < 0.20
  write.csv(ind[ind$top_fifth, c("industry", "sector", "aiie", "emp_2022")],
            "top_fifth_industries.csv", row.names = FALSE)

  # Add up hires (all hires, QWI HirA) and employment by group, age and quarter
  d <- merge(subset(a3, age_label %in% c("22-24", "35-54")),
             ind[, c("industry", "top_fifth")])
  d$group <- ifelse(d$top_fifth, "Most AI-exposed fifth", "All other industries")
  summary_tab <- aggregate(cbind(HirA, Emp) ~ group + age_label + year + quarter, d, sum)
  summary_tab <- summary_tab[order(summary_tab$group, summary_tab$age_label,
                                   summary_tab$year, summary_tab$quarter), ]
  names(summary_tab)[names(summary_tab) == "HirA"] <- "hires"
  write.csv(summary_tab, "hires_emp_by_group.csv", row.names = FALSE)
  cat("Top fifth:", sum(ind$top_fifth), "of", nrow(ind), "industries,",
      sprintf("%.1f%%", 100 * sum(ind$emp_2022[ind$top_fifth]) / sum(ind$emp_2022)),
      "of 2022 employment (ages 19-54)\n")
} else {
  cat("Thesis panel not found, using the saved summary file instead.\n")
}

# ---------- 2. load the summary ----------

s <- read.csv("hires_emp_by_group.csv")
s$t <- s$year + (s$quarter - 1) / 4
s$age <- ifelse(s$age_label == "22-24", "Ages 22 to 24", "Ages 35 to 54")
s$group <- factor(s$group, levels = c("Most AI-exposed fifth", "All other industries"))

# QWI isn't seasonally adjusted, so each quarter is compared with the same quarter of 2019.
# 100 means the same as 2019.
base <- subset(s, year == 2019)[, c("group", "age_label", "quarter", "hires", "Emp")]
names(base)[4:5] <- c("hires_2019", "emp_2019")
s <- merge(s, base)
s$hires_index <- 100 * s$hires / s$hires_2019
s$emp_index   <- 100 * s$Emp / s$emp_2019
s <- s[order(s$group, s$age, s$t), ]

# ---------- 3. a simple before-and-after gap ----------
# Same windows as the thesis. "Before" = the year before ChatGPT (2021Q4 to 2022Q3).
# "After" = 2024Q3 to 2025Q2. Change in logs, times 100. For drops this big the
# actual percent is a little smaller (-27.8 is about a 24% drop, -25.1 is about 22%).
# This is raw (no regression controls), so it won't match the thesis estimates exactly.

yq <- s$year * 10 + s$quarter
before <- c(20214, 20221, 20222, 20223)
after  <- c(20243, 20244, 20251, 20252)

change <- function(var) {
  combos <- unique(s[, c("group", "age")])
  combos$change_pct <- mapply(function(g, a) {
    rows <- s$group == g & s$age == a
    100 * (mean(log(s[[var]][rows & yq %in% after])) - mean(log(s[[var]][rows & yq %in% before])))
  }, combos$group, combos$age)
  combos
}

gap_table <- function(var, label) {
  ch <- change(var)
  w <- reshape(ch, idvar = "group", timevar = "age", direction = "wide")
  names(w) <- c("group", "young", "older")
  w$young_minus_older <- w$young - w$older
  cat("\n", label, " (change in logs x 100, year before ChatGPT to 2024Q3-2025Q2)\n", sep = "")
  print(w, row.names = FALSE, digits = 3)
  top  <- w$young_minus_older[w$group == "Most AI-exposed fifth"]
  rest <- w$young_minus_older[w$group == "All other industries"]
  cat("Young-minus-older gap, top fifth minus everything else:", sprintf("%.1f", top - rest), "\n")
  invisible(w)
}

hires_gaps <- gap_table("hires", "HIRES")
emp_gaps   <- gap_table("Emp", "EMPLOYMENT")

# ---------- 4. charts ----------

ink <- "#1A1A1A"; muted <- "#6B6B6B"; rule <- "#D8D6D0"; bg <- "#F7F6F3"
young_col <- "#B8473B"   # young workers
older_col <- "#4A4A4A"   # older workers
font <- if ("Inter" %in% systemfonts::system_fonts()$family) "Inter" else "sans"

theme_overfit <- function() {
  theme_minimal(base_family = font, base_size = 13) +
    theme(
      plot.background  = element_rect(fill = bg, colour = NA),
      panel.background = element_rect(fill = bg, colour = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = rule, linewidth = 0.4),
      axis.text  = element_text(colour = muted),
      axis.title = element_text(colour = muted, size = 11),
      plot.title = element_text(colour = ink, face = "bold", size = 16),
      plot.subtitle = element_text(colour = muted, size = 11.5, margin = margin(b = 12)),
      plot.caption  = element_text(colour = muted, size = 9, hjust = 0, margin = margin(t = 12)),
      plot.title.position = "plot", plot.caption.position = "plot",
      strip.text = element_text(colour = ink, face = "bold", size = 12, hjust = 0),
      panel.spacing = unit(2, "lines"),
      legend.position = "top", legend.justification = "left",
      legend.title = element_blank(), legend.text = element_text(colour = ink, size = 11),
      plot.margin = margin(16, 20, 12, 16)
    )
}

source_note <- paste(strwrap(paste(
  "Source: Census Quarterly Workforce Indicators (QWI), private employers, 281 four-digit industries,",
  "all states except MI, AK and PR, 2015Q1 to 2025Q3. AI exposure from Felten, Raj and Seamans (AIIE).",
  "Most AI-exposed fifth = the 39 highest-scoring industries, holding 20% of 2022 employment.",
  "Each quarter is compared with the same quarter of 2019. Analysis by Sarah Hughes (senior thesis, Bates College, 2026)."),
  width = 165), collapse = "\n")

chatgpt <- 2022 + 10.99 / 12   # ChatGPT released November 30, 2022

index_chart <- function(var, title, subtitle, ylab) {
  ggplot(s, aes(t, .data[[var]], colour = age)) +
    geom_hline(yintercept = 100, colour = muted, linewidth = 0.4) +
    geom_vline(xintercept = chatgpt, colour = muted, linewidth = 0.5, linetype = "22") +
    annotate("text", x = chatgpt + 0.1, y = -Inf, label = "ChatGPT\nreleased", hjust = 0, vjust = -0.4,
             family = font, colour = muted, size = 3.3, lineheight = 0.9) +
    geom_line(linewidth = 1) +
    facet_wrap(~ group) +
    scale_colour_manual(values = c("Ages 22 to 24" = young_col, "Ages 35 to 54" = older_col)) +
    scale_x_continuous(breaks = seq(2015, 2025, 2)) +
    labs(title = title, subtitle = subtitle, x = NULL, y = ylab, caption = source_note) +
    theme_overfit()
}

hires_chart <- index_chart("hires_index",
  "Young hiring fell after 2022, but just as much in industries AI barely touches",
  "New hires each quarter, compared with the same quarter of 2019 (100 = same as 2019).\nThe gap between the two lines grows by about the same amount in both panels.",
  "Hires vs. 2019 (2019 = 100)")
ggsave(file.path(out_dir, "case02_hires.png"), hires_chart, width = 12, height = 6.4, dpi = 200, bg = bg)

emp_chart <- index_chart("emp_index",
  "But young workers' jobs did shrink in those industries",
  "Number of workers each quarter, compared with the same quarter of 2019 (100 = same as 2019)",
  "Workers vs. 2019 (2019 = 100)")
ggsave(file.path(out_dir, "case02_employment.png"), emp_chart, width = 12, height = 6.4, dpi = 200, bg = bg)

cat("\nSaved charts to", normalizePath(out_dir), "\n")
