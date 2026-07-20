# ===============================================================
# LLM-Assisted Data Extraction — Concordance Analysis
# Descriptive statistics and visualisation
# ---------------------------------------------------------------
# Author:        Dr Arvind Yerramilli
# Contact:       arvind.yerramilli@unimelb.edu.au
# Study:         A proof-of-concept performance evaluation of six large 
#                language models for semi-automated data extraction in 
#                a systematic review on infectious diseases clinical trials
# Last updated:  20-07-2026
# R version:     4.5.0 (2025-04-11 ucrt)
#
# Description
#   Reads per-article, field-level concordance scores (0 = non-
#   concordant, 1 = concordant) for six LLMs assessed against a gold
#   standard, and produces descriptive statistics and four figures.
#
#   CONSISTENT UNIT OF ANALYSIS: every summary is article-level.
#   For any grouping (overall, by field group, by data type, by
#   structure), concordance for an article is the proportion of the
#   relevant fields scored 1; statistics are then taken across the
#   50 articles (per model) or across all article x model observations
#   (overall). All error bars show mean +/- 95% CI.
#
# Inputs
#   One CSV per model (see `files`). Each must contain id_study, id_oa,
#   id_covidence plus 49 field columns whose names begin with the field
#   number (1-49), with values 0 or 1.
#
# Outputs (written to the working directory)
#   descriptive_stats_summary.csv    per-model article-level statistics
#   paper_accuracy_per_paper.csv     article-level concordance, long form
#   group_accuracy_summary.csv       per-model x field-group, mean + 95% CI
#   type_accuracy_summary.csv        per-model x data-type, mean + 95% CI
#   overall_by_type.csv              overall mean/median by data type
#   overall_by_structure.csv         overall mean/median by structure
#   high_quality_plot1_concordance.png  article-level mean +/- 95% CI
#   high_quality_plot2_concordance.png  field-group heatmap
#   high_quality_plot3_concordance.png  field-group means +/- 95% CI
#   high_quality_plot4_concordance.png  field-type means +/- 95% CI
# ===============================================================


# ---- 1. Packages --------------------------------------------------
library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)
library(stringr)
library(purrr)


# ---- 2. User settings (EDIT THESE) --------------------------------
# Folder containing the model result CSVs; outputs are written here too.
# Collaborators/reviewers: change this path to your own location.
setwd("C:\\R\\llm")

# One CSV per model. The list names become the model labels used in
# every table and figure, so edit them here to relabel consistently.
files <- list(
  o3            = "o3_results.csv",
  gpt5_thinking = "gpt5thinking_results.csv",
  gpt5_instant  = "gpt5fast_results.csv",
  gemini_pro    = "gemini_pro_results.csv",
  gemini_flash  = "gemini_flash_results.csv",
  notebooklm    = "nlm_results.csv"
)

# Confidence level for all intervals. z is the matching normal quantile
# (~1.96 for 95%); using qnorm() keeps it correct if you change the level.
conf_level <- 0.95
z <- qnorm(1 - (1 - conf_level) / 2)


# ---- 3. Field definitions -----------------------------------------
# Field groups, defined by question (field) number ranges. This table is
# the single source of truth for both the group boundaries and their
# display order (used by cut() and the plots below).
field_groups <- tibble(
  Group = c("General Information", "Trial Characteristics",
            "Design Characteristics", "Reporting Characteristics",
            "Age Characteristics", "Trial Results"),
  Start = c(1, 5, 16, 22, 33, 43),
  End   = c(4, 15, 21, 32, 42, 49)
)

# Field data types (drives the matching rule used during scoring).
field_types <- tibble(
  Field_num = 1:49,
  Type = case_when(
    Field_num %in% c(1, 2, 6, 9)                      ~ "String/Text",
    Field_num %in% c(3, 4, 5, 7, 8, 10)               ~ "Binary/Categorical",
    Field_num %in% c(11, 12, 33, 34, 46, 47, 48, 49)  ~ "Numeric",
    Field_num %in% 13:32                              ~ "Binary/Categorical",
    Field_num %in% 35:45                              ~ "String/Text",
    TRUE                                              ~ "Other"
  )
)

# Structured vs unstructured mapping. EDIT if your definition differs.
#   Structured   = Binary/Categorical + Numeric (discrete / fixed format)
#   Unstructured = String/Text (free text)
structured_map <- c("Binary/Categorical" = "Structured",
                    "Numeric"             = "Structured",
                    "String/Text"         = "Unstructured",
                    "Other"               = "Other")


# ---- 4. Compute article-level concordance -------------------------
# For each model, article-level concordance = proportion of the 49
# fields scored as concordant (rowMeans of the 0/1 field columns).
compute_paper_accuracy <- function(file, model_name) {
  df <- read_csv(file, show_col_types = FALSE)
  data_only <- df %>% select(-id_study, -id_oa, -id_covidence)

  data_only %>%
    mutate(paper_accuracy = rowMeans(., na.rm = TRUE)) %>%
    mutate(Model = model_name,
           id_study = df$id_study)
}

# One row per article per model (retains the 49 field columns).
paper_level_all <- map2_dfr(files, names(files), compute_paper_accuracy)
write_csv(paper_level_all, "paper_accuracy_per_paper.csv")


# ---- 5. Long form: one row per article x model x field ------------
# This single object feeds every grouped summary below, guaranteeing a
# consistent article-level unit of analysis throughout the script.
cell_long <- paper_level_all %>%
  select(-paper_accuracy) %>%
  pivot_longer(cols = -c(Model, id_study),
               names_to = "Field", values_to = "score") %>%
  mutate(Field_num = as.numeric(str_extract(Field, "^[0-9]+"))) %>%
  left_join(field_types, by = "Field_num") %>%
  mutate(
    Group     = cut(Field_num,
                    breaks = c(0, field_groups$End),
                    labels = field_groups$Group, right = TRUE),
    Structure = unname(structured_map[Type])
  )


# ---- 6. Descriptive statistics (per model, across articles) -------
# Spread is described by SD and IQR; precision of the mean by SE and the
# 95% CI (mean +/- z * SE). Median/IQR are the distribution-free partners
# of the non-parametric tests used elsewhere in the analysis.
descriptive_tbl <- paper_level_all %>%
  select(Model, paper_accuracy) %>%
  group_by(Model) %>%
  summarise(
    n       = sum(!is.na(paper_accuracy)),
    Mean    = mean(paper_accuracy, na.rm = TRUE),
    SD      = sd(paper_accuracy, na.rm = TRUE),
    SE      = SD / sqrt(n),
    CI_low  = Mean - z * SE,
    CI_high = Mean + z * SE,
    Median  = median(paper_accuracy, na.rm = TRUE),
    Q1      = quantile(paper_accuracy, 0.25, na.rm = TRUE),
    Q3      = quantile(paper_accuracy, 0.75, na.rm = TRUE),
    IQR     = IQR(paper_accuracy, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(Median))   # best-to-worst by median

cat("\n--- Per-model article-level concordance ---\n")
descriptive_tbl %>%
  mutate(across(where(is.numeric), ~ round(.x, 3))) %>%
  print(n = Inf)

cat("\n--- Manuscript strings (per model) ---\n")
descriptive_tbl %>%
  transmute(
    Model,
    `Median (IQR)`  = sprintf("%.2f (%.2f-%.2f)", Median, Q1, Q3),
    `Mean (95% CI)` = sprintf("%.2f (%.2f-%.2f)", Mean, CI_low, CI_high)
  ) %>%
  print(n = Inf)

write_csv(descriptive_tbl, "descriptive_stats_summary.csv")

# NOTE: the normal-approximation CI can stray below 0 or above 1 for a
# model scoring very close to those bounds. The plots use coord_cartesian()
# (zoom without dropping data) so any such bar is not silently clipped.
# If a reported CI exceeds 1, cap at 1 and note it, or use a bootstrap CI.


# ---- 7. Plot 1: Article-level concordance (mean +/- 95% CI) -------
p1 <- ggplot(descriptive_tbl, aes(x = Model, y = Mean, fill = Model)) +
  geom_col() +
  geom_errorbar(aes(ymin = CI_low, ymax = CI_high), width = 0.2) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(title = "Article-level Concordance per LLM",
       y = "Mean Concordance \u00b1 95% CI (across 50 articles)",
       x = "LLM") +
  theme_minimal()

print(p1)
ggsave("high_quality_plot1_concordance.png", plot = p1,
       width = 8, height = 5, dpi = 300)


# ---- 8. Article-level concordance within each category ------------
# For every article x model, the proportion of that category's fields
# scored 1. These three tables are the common basis for the per-model
# summaries (sections 9-10) and the overall summaries (section 11).
group_article <- cell_long %>%
  group_by(Model, id_study, Group) %>%
  summarise(article_conc = mean(score, na.rm = TRUE), .groups = "drop")

type_article <- cell_long %>%
  group_by(Model, id_study, Type) %>%
  summarise(article_conc = mean(score, na.rm = TRUE), .groups = "drop")

struct_article <- cell_long %>%
  group_by(Model, id_study, Structure) %>%
  summarise(article_conc = mean(score, na.rm = TRUE), .groups = "drop")


# ---- 9. Per-model summaries with 95% CI (for the plots) -----------
# n here = number of articles (50), so the CI describes precision of the
# per-model mean across articles -- consistent with descriptive_tbl.
summarise_by_model <- function(article_tbl, cat_col) {
  article_tbl %>%
    group_by(Model, .data[[cat_col]]) %>%
    summarise(
      n             = sum(!is.na(article_conc)),
      Mean_Accuracy = mean(article_conc, na.rm = TRUE),
      SD_Accuracy   = sd(article_conc, na.rm = TRUE),
      SE            = SD_Accuracy / sqrt(n),
      CI_low        = Mean_Accuracy - z * SE,
      CI_high       = Mean_Accuracy + z * SE,
      .groups = "drop"
    )
}

group_summary <- summarise_by_model(group_article, "Group") %>%
  mutate(Group = factor(Group, levels = field_groups$Group))
type_summary  <- summarise_by_model(type_article, "Type")

write_csv(group_summary, "group_accuracy_summary.csv")
write_csv(type_summary,  "type_accuracy_summary.csv")


# ---- 10. Overall summaries (pooled across all models) -------------
# Each article x model pair is one observation (n_obs). Reports mean,
# SD, SE, 95% CI, median and IQR by data type and by structured/
# unstructured -- consistent with descriptive_tbl and per-model summaries.
summarise_overall <- function(article_tbl, cat_col) {
  article_tbl %>%
    group_by(.data[[cat_col]]) %>%
    summarise(
      n_obs   = sum(!is.na(article_conc)),
      Mean    = mean(article_conc, na.rm = TRUE),
      SD      = sd(article_conc, na.rm = TRUE),
      SE      = SD / sqrt(n_obs),
      CI_low  = Mean - z * SE,
      CI_high = Mean + z * SE,
      Median  = median(article_conc, na.rm = TRUE),
      Q1      = quantile(article_conc, 0.25, na.rm = TRUE),
      Q3      = quantile(article_conc, 0.75, na.rm = TRUE),
      IQR     = IQR(article_conc, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(desc(Median))
}

overall_by_type      <- summarise_overall(type_article,   "Type")
overall_by_structure <- summarise_overall(struct_article, "Structure")

cat("\n--- Overall concordance by data type ---\n")
overall_by_type %>% mutate(across(where(is.numeric), ~ round(.x, 3))) %>% print()
cat("\n--- Overall concordance by structure ---\n")
overall_by_structure %>% mutate(across(where(is.numeric), ~ round(.x, 3))) %>% print()

write_csv(overall_by_type,      "overall_by_type.csv")
write_csv(overall_by_structure, "overall_by_structure.csv")

cat("\n--- Manuscript strings (by data type) ---\n")
overall_by_type %>%
  transmute(Type,
            `Median (IQR)`  = sprintf("%.2f (%.2f-%.2f)", Median, Q1, Q3),
            `Mean (95% CI)` = sprintf("%.2f (%.2f-%.2f)", Mean, CI_low, CI_high)) %>%
  print()
cat("\n--- Manuscript strings (by structure) ---\n")
overall_by_structure %>%
  transmute(Structure,
            `Median (IQR)`  = sprintf("%.2f (%.2f-%.2f)", Median, Q1, Q3),
            `Mean (95% CI)` = sprintf("%.2f (%.2f-%.2f)", Mean, CI_low, CI_high)) %>%
  print()


# ---- 11. Plot 2: Field-group heatmap ------------------------------
p2 <- ggplot(group_summary,
             aes(x = Model, y = Group, fill = Mean_Accuracy)) +
  geom_tile(color = "white") +
  scale_fill_viridis_c(option = "plasma", direction = 1, limits = c(0, 1)) +
  geom_text(aes(label = sprintf("%.2f", Mean_Accuracy)),
            color = "black", size = 3) +
  labs(title = "Heatmap of Field-Group Concordance by LLM",
       x = "LLM", y = "Field Group", fill = "Mean Concordance") +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    axis.text.y = element_text(size = 10),
    plot.title  = element_text(face = "bold", size = 13, hjust = 0.5)
  )

print(p2)
ggsave("high_quality_plot2_concordance.png", plot = p2,
       width = 8, height = 5, dpi = 300)


# ---- 12. Plot 3: Accuracy by field group (mean +/- 95% CI) --------
p3 <- ggplot(group_summary,
             aes(x = Group, y = Mean_Accuracy, fill = Model)) +
  geom_col(position = position_dodge()) +
  geom_errorbar(aes(ymin = CI_low, ymax = CI_high),
                width = 0.2, position = position_dodge(0.9)) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(title = "Field Group Accuracy by LLM",
       x = "Field Group", y = "Mean Concordance \u00b1 95% CI") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p3)
ggsave("high_quality_plot3_concordance.png", plot = p3,
       width = 9, height = 5, dpi = 300)


# ---- 13. Plot 4: Accuracy by field type (mean +/- 95% CI) ---------
p4 <- ggplot(type_summary,
             aes(x = Type, y = Mean_Accuracy, fill = Model)) +
  geom_col(position = position_dodge()) +
  geom_errorbar(aes(ymin = CI_low, ymax = CI_high),
                width = 0.2, position = position_dodge(0.9)) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(title = "Concordance by Field Data Type and LLM",
       x = "Field Type", y = "Mean Concordance \u00b1 95% CI") +
  theme_minimal()

print(p4)
ggsave("high_quality_plot4_concordance.png", plot = p4,
       width = 8, height = 5, dpi = 300)


# ---- 14. Sanity check + reproducibility ---------------------------
# Quick count of fields per data type.
field_types %>% count(Type) %>% print()

# Record package/R versions for the methods/supplement.
sessionInfo()
