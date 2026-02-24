#!/usr/bin/env Rscript
# plot_columns.R
#
# Reads an Excel file and produces a Prism-style bar graph with:
#   - Bars showing the group mean
#   - SD error bars
#   - Individual data points overlaid (jittered)
#
# USAGE (from terminal):
#   Rscript plot_columns.R your_data.xlsx
#   Rscript plot_columns.R your_data.xlsx Sheet2      # specify a sheet name/number
#
# Or just set the file path directly in the CONFIG section below and run the
# script from RStudio.
#
# REQUIREMENTS – install once if needed:
#   install.packages(c("readxl", "ggplot2", "dplyr", "tidyr"))

# ── CONFIG ────────────────────────────────────────────────────────────────────
# If running from RStudio, set your file path and sheet here.
# These are overridden if you pass command-line arguments.
EXCEL_FILE  <- "data.xlsx"   # <-- change to your file name / full path
SHEET       <- 1             # sheet name (e.g. "Sheet1") or number

OUTPUT_FILE <- "prism_plot.pdf"   # output file; change to .png/.svg if preferred
OUTPUT_W    <- 5                  # width in inches
OUTPUT_H    <- 5                  # height in inches

# Plot aesthetics (tweak to your taste)
BAR_FILL    <- "#4472C4"   # bar fill colour  (Prism-style blue)
POINT_COLOR <- "black"     # individual point colour
POINT_SIZE  <- 2.5         # point size
POINT_ALPHA <- 0.8         # point transparency (0–1)
JITTER_W    <- 0.08        # horizontal spread of points (0 = no jitter)
ERROR_WIDTH <- 0.15        # width of error bar caps

Y_LABEL     <- "Value"     # y-axis label
X_LABEL     <- ""          # x-axis label (leave blank to use column names)
PLOT_TITLE  <- ""          # main title (leave blank for none)
# ──────────────────────────────────────────────────────────────────────────────

# Parse optional command-line arguments
args <- commandArgs(trailingOnly = TRUE)
if (length(args) >= 1) EXCEL_FILE <- args[1]
if (length(args) >= 2) SHEET      <- args[2]

# ── Load packages ─────────────────────────────────────────────────────────────
required_pkgs <- c("readxl", "ggplot2", "dplyr", "tidyr")
missing_pkgs  <- required_pkgs[!sapply(required_pkgs, requireNamespace, quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  message("Installing missing packages: ", paste(missing_pkgs, collapse = ", "))
  install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages({
  library(readxl)
  library(ggplot2)
  library(dplyr)
  library(tidyr)
})

# ── Read data ─────────────────────────────────────────────────────────────────
if (!file.exists(EXCEL_FILE)) {
  stop("Cannot find file: ", EXCEL_FILE,
       "\nSet EXCEL_FILE in the CONFIG section or pass the path as an argument.")
}

raw <- read_excel(EXCEL_FILE, sheet = SHEET)

# Keep only numeric columns (skip ID / label columns automatically)
numeric_cols <- names(raw)[sapply(raw, is.numeric)]
if (length(numeric_cols) == 0) stop("No numeric columns found in the Excel sheet.")
data_wide <- raw[, numeric_cols, drop = FALSE]

# ── Reshape to long format (handles unequal column lengths via NAs) ───────────
data_long <- data_wide |>
  pivot_longer(
    cols      = everything(),
    names_to  = "Group",
    values_to = "Value"
  ) |>
  filter(!is.na(Value)) |>                         # drop NA padding
  mutate(Group = factor(Group, levels = numeric_cols))  # preserve column order

# ── Summary statistics ────────────────────────────────────────────────────────
summary_df <- data_long |>
  group_by(Group) |>
  summarise(
    Mean = mean(Value, na.rm = TRUE),
    SD   = sd(Value,   na.rm = TRUE),
    N    = n(),
    .groups = "drop"
  )

message("Summary:")
print(as.data.frame(summary_df))

# ── Build Prism-style plot ────────────────────────────────────────────────────
p <- ggplot() +
  # Bars (mean)
  geom_col(
    data    = summary_df,
    mapping = aes(x = Group, y = Mean),
    fill    = BAR_FILL,
    color   = "black",
    width   = 0.6,
    linewidth = 0.4
  ) +
  # SD error bars
  geom_errorbar(
    data    = summary_df,
    mapping = aes(x = Group, ymin = Mean - SD, ymax = Mean + SD),
    width   = ERROR_WIDTH,
    linewidth = 0.6,
    color   = "black"
  ) +
  # Individual data points
  geom_jitter(
    data    = data_long,
    mapping = aes(x = Group, y = Value),
    width   = JITTER_W,
    size    = POINT_SIZE,
    alpha   = POINT_ALPHA,
    color   = POINT_COLOR,
    shape   = 21,
    fill    = "white",
    stroke  = 0.8
  ) +
  # Labels
  labs(
    title = PLOT_TITLE,
    x     = X_LABEL,
    y     = Y_LABEL
  ) +
  # Prism-like theme
  theme_classic(base_size = 13) +
  theme(
    axis.line        = element_line(color = "black", linewidth = 0.6),
    axis.ticks       = element_line(color = "black", linewidth = 0.5),
    axis.text        = element_text(color = "black"),
    axis.title.y     = element_text(margin = margin(r = 8)),
    plot.title       = element_text(hjust = 0.5, face = "bold"),
    panel.grid       = element_blank(),
    plot.background  = element_rect(fill = "white", color = NA)
  )

# Extend y-axis to 0 if all values are positive (Prism default behaviour)
y_range <- range(data_long$Value, na.rm = TRUE)
if (y_range[1] >= 0) {
  p <- p + scale_y_continuous(expand = expansion(mult = c(0, 0.08)))
}

# ── Save output ───────────────────────────────────────────────────────────────
ggsave(OUTPUT_FILE, plot = p, width = OUTPUT_W, height = OUTPUT_H)
message("Plot saved to: ", OUTPUT_FILE)
