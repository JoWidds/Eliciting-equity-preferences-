#### Figures 1 and 2 for the corrected analysis (109 respondents) ####
## Input: equity_master.csv (from Build_Master.R), in the working directory.
## Output: Fig1.tif and Fig2.tif in the "Final results" folder (TIFF, LZW, as PLOS ONE asks).
library(ggplot2)

if (!exists("master_file")) master_file <- "equity_master.csv"
out_dir <- "Final results"
dir.create(out_dir, showWarnings = FALSE)
M <- read.csv(master_file, stringsAsFactors = FALSE)
A <- M[M$in_analysis == 1, ]                        # the 109 respondents analysed

base_theme <- theme_classic(base_size = 10, base_family = "sans") +
  theme(axis.text = element_text(size = 8, colour = "black"), axis.title = element_text(size = 10),
        legend.text = element_text(size = 9), strip.background = element_blank(),
        strip.text = element_text(size = 10, hjust = 0))

#### Figure 1: age of respondents ####
age_levels <- c("20-25", "26-30", "31-35", "36-40", "41-45", "46-50", "51-55", "56-60", "61-65",
                "66 or older", "Prefer not to say")
age_labels <- c("20–25", "26–30", "31–35", "36–40", "41–45", "46–50", "51–55",
                "56–60", "61–65", "≥66", "Not stated")
age <- as.data.frame(table(factor(A$age_group, levels = age_levels, labels = age_labels)))
names(age) <- c("age_group", "n")
fig1 <- ggplot(age, aes(age_group, n)) +
  geom_col(width = 0.75, fill = "grey75", colour = "black", linewidth = 0.3) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05)), breaks = seq(0, 25, 5), limits = c(0, 25)) +
  labs(x = "Age group (years)", y = "Number of respondents") +
  base_theme
# Methods: Fig1.tif
# 1. Respondents included in the analysis (in_analysis = 1 in equity_master.csv).
# 2. Each respondent counted once, in the age group they reported; 'Not stated' = 'Prefer not to say'.
# 3. Bars show the number of respondents in each age group.
tiff(file.path(out_dir, "Fig1.tif"), width = 6.5, height = 3.5, units = "in", res = 300, compression = "lzw")
print(fig1)
dev.off()

#### Figure 2: programme chosen at each question, by scenario ####
sort_by_switch <- TRUE      # TRUE: rows sorted by choices (switch point); FALSE: survey order
choices <- function(s) as.matrix(A[, sprintf("choice_%s%d", s, 1:7)])
pattern <- function(m) apply(ifelse(is.na(m) | m == "", "C", m), 1, paste, collapse = "")
ord <- if (sort_by_switch) order(pattern(choices("X")), pattern(choices("Y")), pattern(choices("Z"))) else seq_len(nrow(A))
long <- do.call(rbind, lapply(c("X", "Y", "Z"), function(s) {
  m <- choices(s)[ord, ]
  data.frame(scenario = s, row = rep(seq_len(nrow(m)), 7), question = rep(1:7, each = nrow(m)),
             choice = as.vector(m), stringsAsFactors = FALSE)
}))
long$choice <- factor(ifelse(is.na(long$choice) | long$choice == "", "Not answered", paste("Programme", long$choice)),
                      levels = c("Programme A", "Programme B", "Not answered"))
long$scenario <- factor(long$scenario, levels = c("X", "Y", "Z"),
                        labels = c("Scenario X: small disparity in baseline QALYs",
                                   "Scenario Y: larger disparity in baseline QALYs",
                                   "Scenario Z: largest disparity in baseline QALYs"))
fig2 <- ggplot(long, aes(factor(question), row, fill = choice)) +
  geom_tile() +
  facet_wrap(~ scenario, ncol = 1) +
  scale_fill_manual(values = c("Programme A" = "#2C7BB6", "Programme B" = "#FDAE61", "Not answered" = "#252525"),
                    drop = FALSE, name = NULL) +
  scale_y_reverse(expand = c(0, 0), breaks = NULL) +
  scale_x_discrete(expand = c(0, 0)) +
  labs(x = "Question", y = if (sort_by_switch) paste0("Respondents (n = ", nrow(A), "), sorted by Scenario X choices")
                          else paste0("Respondents (n = ", nrow(A), ")")) +
  base_theme +
  theme(legend.position = "top", legend.justification = "left", axis.line = element_blank(),
        panel.spacing = unit(10, "pt"))
# Methods: Fig2.tif
# 1. Respondents included in the analysis (in_analysis = 1 in equity_master.csv); one row per respondent.
# 2. Each column is one of the seven questions; tiles show the programme chosen, near-black where unanswered.
# 3. Rows are sorted by each respondent's sequence of choices in Scenario X (then Y, then Z),
#    and kept in the same order in all three panels.
tiff(file.path(out_dir, "Fig2.tif"), width = 5.2, height = 7, units = "in", res = 600, compression = "lzw")
print(fig2)
dev.off()
cat("Saved Fig1.tif and Fig2.tif in", out_dir, "\n")
