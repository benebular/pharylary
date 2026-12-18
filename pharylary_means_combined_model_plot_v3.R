## PharyLary: models, tables and plots for the consonants and the vowels (full vowels AND vowel thirds)
## author: ben lang, blang@ucsd.edu
#
#   1. Setup                 libraries, paths, font, the memory switch (free_memory), and the settings both analyses share
#   2. Data                  the consonant data are loaded and prepared (prepare_units); the vowel files are loaded in PART C
#   PART A: CONSONANTS       3. models   4. tidy table and model formulas   5. distribution plots (half violins)
#   PART B: COMPARISONS      6. functions that write the LaTeX tables and forest plots of all pairwise comparisons (used for every group)
#                            7. the consonant tables and forest plots
#   PART C: VOWELS           8. settings   9. functions (data, models, figures)   10. the loop that runs every vowel version
#                            A vowel version is one vowel data file: "full" (the mean of the whole preceding / following vowel) and
#                            "thirds" (the last third of the preceding vowel, the first third of the following one). Both go through
#                            exactly the same code. Each version gets models for the vowels before the target and for the vowels after the target
#                            (analysed separately), for the other targets (ħ ʕ h ʔ w j) and for the -ized pairs (s/sˤ, t/tˤ, d/dˤ).
#                            Only the vowel /a/ is analysed (analysis_vowel, section 8): the other vowels are filtered out when the data are loaded.
#                            The vowels next to the other targets are analysed like the consonants: the same Consonant label (w and j merged
#                            into j/w, the reference level) and the same model. For F1 and F2, w and j are left out of both (drop_consonants,
#                            section 3), so those have only ħ ʕ h ʔ (reference h); Residual H1*, CPP, SoE and F0 keep j/w.
#   11. box_and_forest       (at the end) every feature's distribution plot (left) next to its forest plot (right), for the consonants, the vowels next
#                            to the other targets and the vowels next to the -ized targets; built from the plots made above, nothing is refitted
#
#   ---- OUTPUTS: every file this script writes -------------------------------------------------------------------------------------
#   Folders: figures (.pdf) -> <base_path>/1A/figs     LaTeX tables (.tex) -> <base_path>/1A/tables
#            the six consonant .tif plots -> the working directory (getwd()), not fig_dir
#   <pos> = preceding or following.  <feat> = F1, F2, H1res, CPP, soe (f0 is in the
#   distribution figures only).  <set> = formants (F1 and F2 side by side) or other (H1res, CPP and SoE side by side).
#   Every VOWEL file is written twice: once for the whole vowel (the name as written below) and once for the vowel thirds (_thirds added
#   just before the ending: F1_preceding_thirds.pdf, other_vowel_pairs_formants_thirds_table.tex). The consonants are written once.
#   "Means" below = the token values the model used (flagged outliers removed), as plotted: the z-scored values (normalized F1 / F2 for the
#   formants), for the consonants and the vowels. The models are fit to the same values, so estimates and plots are in standard deviations.
#
#   CONSONANTS (ħ ʕ h ʔ j/w)
#     resH1.tif CPP.tif soe.tif F1.tif F2.tif f0.tif          one half violin + box plot per feature, a bar per consonant (working directory)
#     resH1_CPP_soe_grid.pdf                                  the Residual H1*, CPP and SoE plots side by side, with the consonant legend
#     F1_F2_grid.pdf                                          the F1 and F2 plots side by side, with the consonant legend
#     consonant_forest_<set>.pdf                              forest plot of every pairwise comparison (estimate and 95% Tukey interval)
#     consonant_box_and_forest_<feat>.pdf                     1) distribution plot and 2) forest plot of one feature, side by side
#     consonant_model_formulas_table.tex                      the model formulas and which consonants each model leaves out
#     model_summary_table.tex                                 one row per kind of model (consonants, vowels next to the other targets, -ized): formula, segments in it, vowel position
#     consonant_pairs_<set>_table.tex                         table of every pairwise comparison (estimate, SE, df, t, p)
#     consonant_model_<set>_table.tex                         the model output: every fixed effect (estimate, SE, df, t, p), the random-effect variances, N
#
#   VOWELS NEXT TO THE OTHER TARGETS (ħ ʕ h ʔ w j; vowel /a/ shown), one set of files for each <pos>
#     other_<feat>_<pos>.pdf  and  other_f0_<pos>.pdf         half violin + box plot of one feature, a bar per target
#     other_F1_F2_grid_<pos>.pdf                              the F1 and F2 plots side by side
#     other_resH1_CPP_soe_grid_<pos>.pdf                      the Residual H1*, CPP and SoE plots side by side
#     other_vowel_<pos>_forest_<set>.pdf                      forest plot of every pairwise comparison
#     other_vowel_<pos>_box_and_forest_<feat>.pdf             1) distribution plot and 2) forest plot of one feature, side by side
#     other_vowel_pairs_<set>_table.tex                       comparisons for preceding AND following vowels, in one table
#     other_vowel_model_<set>_table.tex                       the model output of the same models (see consonant_model_<set>)
#
#   VOWELS NEXT TO THE -IZED TARGETS (t / tˤ, d / dˤ, s / sˤ; vowel /a/), one set of files for each <pos>
#     <feat>_<pos>.pdf  and  f0_<pos>.pdf                     box plots with the tokens, one panel per pair, with the p-value bracket
#     <feat>_paired_<pos>.pdf  and  f0_paired_<pos>.pdf       one point per participant with a line between the two conditions, and the group mean line
#     ized_F1_F2_<pos>.pdf                                    the F1 box plots in the top row and the F2 box plots in the bottom row
#     ized_vowel_<pos>_forest_<set>.pdf                       forest plot of those comparisons
#     ized_vowel_<pos>_box_and_forest_<feat>.pdf              1) box plot (or paired plot, see box_forest_ized_style) and 2) forest plot, side by side
#     ized_vowel_pairs_<set>_table.tex                        comparisons for preceding AND following vowels, in one table
#     ized_vowel_model_<set>_table.tex                        the model output of the same models (one block per feature, position and pair)
#
#   File counts: 9 consonant figures + 70 per vowel version (140 for full and thirds) = 149 .pdf, plus the 6 .tif, and 22 .tex tables.
#   (forest_per_feature <- TRUE writes <unit>_forest_<feat>.pdf instead of _forest_<set>.pdf; box_forest_per_feature <- FALSE writes one
#   <unit>_box_and_forest[_thirds].pdf per group instead of one per feature.)
#   In the R session: consonant_results (feature -> model), and for the vowels ized_results and other_results (version -> data set -> feature -> model,
#   e.g. ized_results$full$t_ized_prec$F1$summary), vowel_pairs and vowel_model_terms (one table per version); vowel_runs holds all of it per version.

## ---- 1. Setup ----------------------------------------------------------------------------------------------
library(lmerTest)
library(emmeans)
library(tidyverse)     # dplyr, ggplot2, stringr, purrr, tidyr, tibble
library(gghalves)
library(gridExtra)
library(patchwork)      # arranges the box_and_forest figures (section 11)
library(grid)
library(knitr)
library(kableExtra)
emm_options(pbkrtest.limit = 40000, lmerTest.limit = 40000)

# memory switch. TRUE = intermediate objects are deleted as soon as they are no longer needed (plots after they are saved, the data
# copies and the fitted models of a vowel version after its tables and figures are written): faster and lighter.
# FALSE = nothing is deleted, so everything can be inspected afterwards (use this on a machine with plenty of memory).
free_memory <- TRUE
release <- function(...) {           # release(a, b) deletes a and b from the place it is called from, when free_memory is TRUE
  if (!free_memory) return(invisible(NULL))
  objs <- vapply(as.list(substitute(list(...)))[-1], deparse, character(1))
  rm(list = intersect(objs, ls(envir = parent.frame())), envir = parent.frame())
  invisible(gc())
}
# box_and_forest switch (section 11). TRUE = every distribution plot and every forest plot is also kept as it is made, and section 11
# arranges them side by side at the end. The kept plots are released after section 11 when free_memory is TRUE.
make_box_and_forest <- TRUE
bf_store <- list(left = list(), left_paired = list(), forest = list())
bf_keep <- function(kind, unit, version, feature, p) {         # unit = the name of a figure unit (consonant, other_vowel_preceding ...)
  if (make_box_and_forest) bf_store[[kind]][[paste(unit, version, feature, sep = "|")]] <<- p
  invisible(NULL)
}
# what free_memory = TRUE leaves in vowel_runs[[version]]: the tidy comparison tables, the model summaries and anova tables, and the
# counts. What it removes: $model, $emmeans and $data of every model (set free_memory <- FALSE to keep them).
slim_model <- function(m) {
  if (!free_memory) return(m)
  m$model <- NULL; m$emmeans <- NULL; m$data <- NULL
  m
}

# paths: whichever volume is available
sync_paths <- c('D:/cryo/dissertation',
                '/Volumes/circe/alldata/dissertation',
                '/Volumes/cassandra/alldata/dissertation')
base_path <- sync_paths[dir.exists(sync_paths)][1]
data_dir  <- file.path(base_path, "vs/output_preproc")
fig_dir   <- file.path(base_path, "1A/figs")
table_dir <- file.path(base_path, "1A/tables")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)

# font for the figures: must be installed and have the IPA symbols (falls back to the default font with a message)
plot_font <- "Charis SIL"
installed_fonts <- unique(systemfonts::system_fonts()$family)
if (!plot_font %in% installed_fonts) {
  message("Font '", plot_font, "' is not installed, so the default font is used and the IPA symbols may look wrong.\n",
          "Installed fonts that could work: ",
          paste(grep("Charis|Doulos|Gentium|DejaVu|Noto Sans$|Noto Serif$", installed_fonts, value = TRUE), collapse = ", "))
  plot_font <- ""
}

# participants in carrier group 1 (everyone else is group 2)
carrier_ids <- c(
  "Y0409", "Y0395", "Y0388", "Y0401", "Y0396",
  "SD0001", "Y0410", "SD0002", "SD0003", "SD0004", "SD0005",
  "Y0415", "A0249", "Y0208",
  "SD0006", "SD0007", "SD0008", "SD0009", "SD0010",
  "SD0011", "SD0012", "SD0013", "SD0014", "SD0015"
)

# exclusions for ALL datasets (empty = nothing is excluded)
exclude_participants <- character()                                  # e.g. c("SD0013")
exclude_phrases      <- numeric()                                    # words dropped for everyone, e.g. c(130)
exclude_trials       <- tibble(participant = character(), phrase = numeric())      # one word of one participant, e.g. tibble(participant = "SD0013", phrase = 130)

# one row per feature: the outcome column and the column that flags its outliers (every model, plot and table below uses this list).
# The outcomes are the z-scored values (z-scored within each participant in the cleaning script; F1 and F2 are the normalized formants), so
# the estimates and the plots are on the same scale: standard deviations.
model_specs <- tribble(
  ~name,   ~response,        ~flag,
  "f0",    "strF0_mean_z",   "strF0_mean_z_outlier",
  "CPP",   "CPP_mean_log_z", "CPP_mean_log_z_outlier",
  "soe",   "soe_mean_log_z", "soe_mean_log_z_outlier",
  "F1",    "F1n_mean",       "formant_outlier",
  "F2",    "F2n_mean",       "formant_outlier",
  "H1res", "H1res_mean_z",   "H1res_mean_z_outlier"
)
outcome_labels <- c(f0 = "F0", CPP = "CPP", soe = "SoE", F1 = "F1", F2 = "F2", H1res = "Residual H1*")

# the vowel data files (one per vowel version), the versions to run, and the ending each version adds to its output file names
vowel_files <- c(full   = "pharylary_vowel_context_subset_mean.csv",              # mean of the whole preceding / following vowel
                 thirds = "pharylary_vowel_context_thirds_subset_mean.csv")       # last third of the preceding, first third of the following vowel
run_vowel_versions <- c("full", "thirds")                                         # drop one to run only the other
version_suffix <- c(full = "", thirds = "_thirds")

# the vowel positions: preceding and following the target, each analysed on its own
vowel_positions <- c(prec = "preceding", fol = "following")                       # the values of the vowel_position column
position_codes  <- vowel_positions                                                 # short name in the data-set names = position of the analysis
position_levels <- unname(position_codes)                                         # order of the positions in tables and file names

## ---- 1b. TABLE TEXT: the captions and notes of every LaTeX table (edit the words here) -------------------------------------
# All the wording of the tables is in this one block, as plain text. Nothing else in the script needs to be touched to change it.
#   * Each caption / note is one line in quotes. LaTeX is allowed inside the quotes ($p$, $<$, \\textit{...}); write every backslash twice.
#   * Names: <unit> is consonant, other_vowel or ized_vowel; <set> is formants (F1 and F2) or other (Residual H1*, CPP, SoE).
#     A table's name is also its label (\ref{tab:<name>}) and the start of its .tex file name.
#   * The vowel tables are written twice: for the full vowels, and for the vowel thirds. The thirds get table_caption_thirds added to the
#     caption and table_note_thirds added to the note.

## captions of the pairwise-comparison tables (<unit>_pairs_<set>)
table_captions <- c(
  consonant_pairs_formants   = "Pairwise comparisons of Segment for F1 and F2 (Pharyngeal and Laryngeal Groups)",
  consonant_pairs_other      = "Pairwise comparisons of Segment for Residual H1*, CPP, and SoE (Pharyngeal, Laryngeal, and Approximant Groups)",
  other_vowel_pairs_formants = "Pairwise comparisons of Segment for F1 and F2 of the preceding and following vowels (Pharyngeal, Laryngeal, and Approximant Targets)",
  other_vowel_pairs_other    = "Pairwise comparisons of Segment for Residual H1*, CPP, and SoE of the preceding and following vowels (Pharyngeal, Laryngeal, and Approximant Targets)",
  ized_vowel_pairs_formants  = "Pairwise comparisons of plain and pharyngealized targets for F1 and F2 of the preceding and following vowels",
  ized_vowel_pairs_other     = "Pairwise comparisons of plain and pharyngealized targets for Residual H1*, CPP, and SoE of the preceding and following vowels"
)

## captions of the model-output tables (<unit>_model_<set>)
model_captions <- c(
  consonant_model_formants   = "Linear mixed-effects model results for F1 and F2 (Pharyngeal and Laryngeal Groups)",
  consonant_model_other      = "Linear mixed-effects model results for Residual H1*, CPP, and SoE (Pharyngeal, Laryngeal, and Approximant Groups)",
  other_vowel_model_formants = "Linear mixed-effects model results for F1 and F2 of the preceding and following vowels (Pharyngeal, Laryngeal, and Approximant Targets)",
  other_vowel_model_other    = "Linear mixed-effects model results for Residual H1*, CPP, and SoE of the preceding and following vowels (Pharyngeal, Laryngeal, and Approximant Targets)",
  ized_vowel_model_formants  = "Linear mixed-effects model results for F1 and F2 of the preceding and following vowels (plain and pharyngealized targets)",
  ized_vowel_model_other     = "Linear mixed-effects model results for Residual H1*, CPP, and SoE of the preceding and following vowels (plain and pharyngealized targets)"
)

## captions of the two overview tables
formulas_caption <- "Model formulas for the consonant analyses."                                  # consonant_model_formulas_table.tex
summary_caption  <- "Summary of the linear mixed-effects models, fit with \\texttt{lmer}."         # model_summary_table.tex

## the text added for the vowel thirds
table_caption_thirds <- " (vowel thirds next to the target)"
table_note_thirds    <- " The vowel values are means over the last third of the preceding vowel and the first third of the following vowel."

## notes under the pairwise-comparison tables (one per unit)
table_notes <- c(
  consonant   = "Estimates are the first segment minus the second. The $p$-values are Tukey-adjusted within each model.",
  other_vowel = "Estimates are the first segment minus the second (vowel /a/). The $p$-values are Tukey-adjusted within each model (one model per feature and vowel position). w and j are merged into j/w, except for F1 and F2, which leave them out.",
  ized_vowel  = "Estimates are the first segment minus the second. Each pair was tested in its own model (one per feature and vowel position, vowel /a/), so the $p$-values are not adjusted across pairs."
)

## notes under the model-output tables (one per unit). {reference} is filled in by the script with the reference levels (what the intercept
## stands for), e.g. "Segment: j/w", so it always matches the models.
model_notes <- c(
  consonant   = "Estimates are the coefficients of the model, with Satterthwaite degrees of freedom. The intercept is the estimate at the reference level of each factor ({reference}). Random effects are given as variances. One model per feature.",
  other_vowel = "Estimates are the coefficients of the model, with Satterthwaite degrees of freedom. The intercept is the estimate at the reference level of each factor ({reference}). Random effects are given as variances. One model per feature and vowel position (vowel /a/). w and j are merged into j/w, except for F1 and F2, which leave them out.",
  ized_vowel  = "Estimates are the coefficients of the model, with Satterthwaite degrees of freedom. The intercept is the estimate at the reference level of each factor ({reference}). Random effects are given as variances. One model per feature, vowel position and pair (vowel /a/)."
)

## ---- 2. Load and prepare the data: the same steps for every dataset ----------------------------------------
# The data has one row per millisecond frame. Every column that differs between the frames of one unit (a participant x word x consonant,
# or a vowel x target pairing = context_id) is dropped, leaving one row per unit: the token means, z-scores and flags. Also applies the
# exclusions above and adds the carrier group.
prepare_units <- function(d, label) {
  rows_before <- nrow(d)
  d <- d %>%
    filter(!participant %in% exclude_participants, !phrase %in% exclude_phrases) %>%
    anti_join(exclude_trials, by = c("participant", "phrase")) %>%
    mutate(carrierphrase = factor(if_else(participant %in% carrier_ids, 1, 2)))
  cat(label, ": excluded", rows_before - nrow(d), "rows\n")
  
  fallback_id <- paste(d$participant, d$phrase, d$interval, sep = "|")
  d$unit_id <- if ("context_id" %in% names(d)) coalesce(d$context_id, fallback_id) else fallback_id
  varies <- d %>%
    group_by(unit_id) %>%
    summarise(across(everything(), ~ n_distinct(.x) > 1), .groups = "drop") %>%
    summarise(across(-unit_id, any)) %>%
    unlist()
  ms_cols <- names(varies)[varies]
  d <- d %>% select(-all_of(ms_cols)) %>% distinct()
  cat(label, ":", nrow(d), "rows (one per unit); ms-level columns dropped:", paste(ms_cols, collapse = ", "), "\n")
  d
}

consonant_data <- prepare_units(read.csv(file.path(data_dir, "pharylary_subset_mean_truncated.csv")), "consonant")      # interval = the consonant

## ======================================================================================================
## PART A: CONSONANTS
## ======================================================================================================

## ---- 3. Consonant models -----------------------------------------------------------------------------------
# interval = the consonant as labelled (ħ ʕ h ʔ w j). Consonant is the label the models and plots use: the same, but with w and j merged into
# j/w (the reference level, a sonorant) for the features that keep them. For F1 and F2 w and j are left out (drop_consonants below), so their
# models only have ħ ʕ h ʔ. interval stays as it is so that w and j can be left out of a model.
consonant_data <- consonant_data %>%
  mutate(Consonant = if_else(interval %in% c("j", "w"), "j/w", interval),
         Consonant = relevel(factor(Consonant), ref = "j/w"))
print(count(consonant_data, interval, Consonant))                        # how the labels map: w and j both become j/w

# consonants left out of a model and of its plot, by feature (a feature that is not listed keeps all of them)
drop_consonants <- list(
  F1 = c("j", "w"),
  F2 = c("j", "w")
)

# the right-hand side of every consonant model (also used by the formula table in section 4)
consonant_rhs <- "Consonant + (1|participant) + (1|phrase) + (1|carrierphrase)"

consonant_results <- list()
for (i in seq_len(nrow(model_specs))) {
  spec <- model_specs[i, ]
  
  # flagged outliers removed (z-score flags are "OK" or "outlier"; formant_outlier is "outlier" or NA), and the consonants this feature leaves out
  # (and rows with no value: a consonant with no values for the feature then drops out of the model, the comparisons and the forest plot)
  dat <- consonant_data %>%
    filter(is.na(.data[[spec$flag]]) | .data[[spec$flag]] != "outlier",
           !is.na(.data[[spec$response]]),
           !interval %in% drop_consonants[[spec$name]]) %>%
    droplevels()
  
  f <- as.formula(paste(spec$response, "~", consonant_rhs))
  mod <- eval(bquote(lmer(.(f), data = dat)))                    # .(f) puts the formula itself in the call, so summary() prints it
  emms <- emmeans(mod, ~ Consonant, lmer.df = "satterthwaite", data = dat)       # all pairwise comparisons are Tukey-adjusted within the model
  
  consonant_results[[spec$name]] <- list(model = mod,
                                         summary = summary(mod, correlation = FALSE),
                                         emmeans = emms,
                                         pairs = as.data.frame(pairs(emms)),
                                         n_obs = nrow(dat),
                                         data = dat)
}
# the consonants each model was fit on (kept now: the model data is dropped from consonant_results in section 5 to free memory; used by the table in section 8b)
consonants_in_model <- map(consonant_results, ~ levels(.x$data$Consonant))
# consonant_results$F1$summary         # the model summary of one feature
# consonant_results$F1$pairs           # its pairwise comparisons

## ---- 4. Consonant tidy table and model formulas ----------------------------------------------------------
table_outcomes <- c("F1", "F2", "H1res", "CPP", "soe")          # the features in the tables, in table order (add "f0" to include it)

# all comparisons of those models in one table, in the order emmeans lists them
consonant_all_pairs <- map_dfr(consonant_results[table_outcomes], ~ .x$pairs, .id = "outcome")

# tidy table: rounded, with stars, sorted by p within each outcome
consonant_pairs_table <- consonant_all_pairs %>%
  mutate(outcome = factor(outcome, levels = table_outcomes),
         contrast = as.character(contrast),
         sig = case_when(p.value < .001 ~ "***", p.value < .01 ~ "**", p.value < .05 ~ "*", p.value < .1 ~ ".", TRUE ~ "")) %>%
  arrange(outcome, p.value) %>%
  transmute(outcome = as.character(outcome), contrast,
            estimate = round(estimate, 3), SE = round(SE, 3), df = round(df, 1),
            t.ratio = round(t.ratio, 2), p.value = signif(p.value, 3), sig) %>%
  as_tibble()
print(consonant_pairs_table, n = Inf)             # View(consonant_pairs_table) opens it in RStudio

# formulas of the consonant models (outcome ~ factor + random effects) and the consonants each model leaves out, as a small LaTeX table
readable_names <- c(                       # name in the code = name in the table (replaced in this order; \\b = whole word only)
  setNames(unname(outcome_labels[model_specs$name]), model_specs$response),
  "Consonant" = "Segment",
  "\\bparticipant\\b" = "Participant",
  "\\bphrase\\b" = "Word",
  "carrierphrase" = "Carrier phrase"
)

model_formulas <- model_specs %>%
  mutate(model = paste(response, "~", consonant_rhs),
         model = str_replace_all(model, readable_names),
         model = str_replace_all(model, fixed(" ~ "), " $\\sim$ "),           # LaTeX symbols for ~ and |
         model = str_replace_all(model, fixed("|"), " $\\mid$ "),
         left_out = map_chr(name, ~ paste(drop_consonants[[.x]], collapse = ", ")),
         left_out = if_else(left_out == "", "none", left_out))
print(select(model_formulas, name, model, left_out))

model_formulas_latex <- model_formulas %>%
  select(Model = model, `Segments left out` = left_out) %>%
  kable(format = "latex", booktabs = TRUE, escape = FALSE, align = "ll", linesep = "",
        caption = formulas_caption, label = "model_formulas") %>%
  kable_styling(latex_options = "hold_position", font_size = 9)
cat(model_formulas_latex, file = file.path(table_dir, "consonant_model_formulas_table.tex"))

## ---- 5. Consonant distribution plots (half violin + box plot) -----------------------------------------------------
# One plot per feature: half violin + box plot of the z-scored token values, one per consonant. The data are the rows the model used
# (consonant_results[[feature]]$data: same outlier flags, same consonants left out, rows with no value removed) and the same column:
# model_specs$response, the z-scored value, is both what the model is fit to and what the plot shows.

interval_colors <- c(
  "ħ"   = "#e7298a",
  "ʕ"   = "#7570b3",
  "h"   = "#1b9e77",
  "ʔ"   = "#66a61e",
  "j/w" = "#d95f02"
)

# the order of the consonants in each plot
interval_orders <- list(
  H1res = c("h", "j/w", "ʕ", "ħ", "ʔ"),
  CPP   = c("h", "j/w", "ʕ", "ħ", "ʔ"),
  soe   = c("h", "j/w", "ʕ", "ħ", "ʔ"),
  F1    = c("ʕ", "ħ", "h", "ʔ"),
  F2    = c("ʕ", "ħ", "h", "ʔ"),
  f0    = c("h", "j/w", "ʕ", "ħ", "ʔ")
)

# One row per plot: its labels, the legend position, text sizes and the file name
# (the plotted column and the outlier flag come from model_specs and the left-out consonants from drop_consonants, so a plot always matches its model)
plot_specs <- tribble(
  ~name,   ~y_label,                  ~title,                        ~legend, ~title_size, ~xlab_size, ~file,
  "H1res", "Normalized Residual H1*", "Residual H1*",                "none",  34,          20,         "resH1.tif",
  "CPP",   "Normalized CPP",          "CPP",                         "none",  34,          20,         "CPP.tif",
  "soe",   "Normalized SoE",          "SoE",                         "none",  34,          20,         "soe.tif",
  "F1",    "Normalized F1",           "F1",                          "none",  34,          20,         "F1.tif",
  "F2",    "Normalized F2",           "F2",                          "none",  34,          20,         "F2.tif",
  "f0",    "Normalized f0",           "Fundamental Frequency (f0)",  "left",  34,          20,         "f0.tif"
) %>%
  left_join(select(model_specs, name, response, flag), by = "name")

consonant_plots <- list()
for (i in seq_len(nrow(plot_specs))) {
  spec <- plot_specs[i, ]
  plot_order <- interval_orders[[spec$name]]
  
  # `interval_plot` is the consonant (in plot order) and `value` the plotted column
  plot_data <- consonant_results[[spec$name]]$data %>%
    transmute(interval_plot = factor(Consonant, levels = plot_order),
              value = .data[[spec$response]])
  legend_data <- tibble(interval_plot = factor(plot_order, levels = plot_order))      # for the legend squares
  
  p <- ggplot(plot_data, aes(x = interval_plot, y = value, fill = interval_plot)) +
    # half violin
    geom_half_violin(
      side = "r", alpha = 0.7, trim = TRUE, width = 1, show.legend = FALSE
    ) +
    # boxplot
    geom_boxplot(
      width = 0.3, alpha = 0.7, outlier.shape = NA,
      position = position_nudge(x = -0.2), show.legend = FALSE
    ) +
    # invisible points for solid legend squares
    geom_point(
      data = legend_data,
      aes(x = interval_plot, y = NA_real_, fill = interval_plot),      # NA_real_ (not NA) so every ggplot2 version accepts it
      shape = 22, size = 8, alpha = 0, inherit.aes = FALSE, show.legend = TRUE
    ) +
    coord_flip(clip = "off") +
    labs(x = NULL, y = spec$y_label, title = spec$title) +
    scale_fill_manual(values = interval_colors, name = "Segment") +
    guides(
      fill = guide_legend(
        reverse = TRUE,
        override.aes = list(shape = 22, size = 8, colour = "black", alpha = 1)
      )
    ) +
    theme_minimal(base_size = 18) +
    theme(
      panel.grid.major.y = element_blank(),
      legend.position = spec$legend,
      legend.direction = "vertical",
      legend.background = element_rect(fill = "white", color = "white"),
      legend.key.size = unit(1.2, "cm"),                    # makes legend squares larger
      legend.title = element_text(size = 22),
      legend.text  = element_text(size = 20),
      axis.text.y  = element_blank(),
      axis.ticks.y = element_blank(),
      axis.text.x  = element_text(size = 20),
      axis.title.x = element_text(size = spec$xlab_size, margin = margin(t = 10)),
      plot.margin  = margin(20, 20, 20, 20),
      plot.title = element_text(hjust = 0.5, size = spec$title_size)
    )
  
  ggsave(
    filename = spec$file,
    plot = p,
    width = 8,
    height = 8,
    dpi = 600,          # High resolution for printing
    compression = "lzw" # Keeps file size manageable without losing quality
  )
  consonant_plots[[spec$name]] <- p
  bf_keep("left", "consonant", "full", spec$name, p)
}

grid.arrange(
  consonant_plots$H1res, consonant_plots$CPP, consonant_plots$soe, consonant_plots$F1,
  ncol = 2, nrow = 2,
  top = grid::textGrob("Acoustic Feature Means for Laryngeal and Pharyngeal Consonants", gp = grid::gpar(fontsize = 20))
)

# the legend of the f0 plot (the plot that has one), moved to the right and drawn as a fourth item in the same row
legend_grob <- gtable::gtable_filter(ggplotGrob(consonant_plots$f0 + theme(legend.position = "right")), "guide-box")

featuregrid <- grid.arrange(
  consonant_plots$H1res, consonant_plots$CPP, consonant_plots$soe, legend_grob,
  ncol = 4, nrow = 1,
  widths = grid::unit.c(unit(c(1, 1, 1), "null"), sum(legend_grob$widths))     # three equal plots, then a column exactly as wide as the legend
)

ggsave(
  filename = file.path(fig_dir, "resH1_CPP_soe_grid.pdf"),
  plot = featuregrid,
  width = 16,
  height = 8,
  dpi = 600,          # High resolution for printing
  # compression = "lzw", # Keeps file size manageable without losing quality
  device = cairo_pdf
)

# the legend of the F1 plot (F1 and F2 have the same four consonants), moved to the right as a third item in the same row
legend_grob <- gtable::gtable_filter(ggplotGrob(consonant_plots$F1 + theme(legend.position = "right")), "guide-box")

featuregrid <- grid.arrange(
  consonant_plots$F1, consonant_plots$F2, legend_grob,
  ncol = 3, nrow = 1,
  widths = grid::unit.c(unit(c(1, 1), "null"), sum(legend_grob$widths))     # two equal plots, then a column exactly as wide as the legend
)

ggsave(
  filename = file.path(fig_dir, "F1_F2_grid.pdf"),
  plot = featuregrid,
  width = 12,
  height = 8,
  device = cairo_pdf
)

# the plots are saved; the fitted consonant models are not needed again (the tidy pairs table is kept)
consonant_results <- map(consonant_results, slim_model)
release(consonant_plots, featuregrid, legend_grob, plot_data, legend_data, dat, mod, emms)

## ======================================================================================================
## PART B: PAIRWISE COMPARISONS (LaTeX tables and forest plots), for every group
## ======================================================================================================
# The same two outputs for every group, so the groups can be read side by side. Nothing is refitted: every number comes from the $pairs of
# the models, so the tables and tiles always agree with the models. These are functions; section 7 runs them for the consonants and
# section 10 for each vowel version.
#   a "comparison table" has one row per pair: group, position, -ized pair (set), feature (outcome), contrast, estimate, SE, df, t, p

## ---- 6. Functions: tables and forest plots ------------------------------------------------------------------------
formant_outcomes <- c("F1", "F2")
feature_sets <- list(formants = formant_outcomes,                               # the features of each table and figure; the name ends the file name
                     other    = setdiff(table_outcomes, formant_outcomes))      # (table_outcomes is set in section 4)
pair_cols <- c("group", "position", "set", "outcome", "contrast", "estimate", "SE", "df", "t.ratio", "p.value")

# how each position is named in the vowel tables and figures, by vowel version
position_labels_by_version <- list(
  full   = c(preceding = "Preceding Vowels", following = "Following Vowels"),
  thirds = c(preceding = "Preceding Vowels (last third)", following = "Following Vowels (first third)")
)

## the LaTeX tables ------------------------------------------------------------------------------------------------
# a table unit = one .tex file per feature set: which group of the comparison table, and which positions go in it
table_units <- list(
  consonant         = list(group = "consonant",   positions = NA_character_),
  other_vowel       = list(group = "other_vowel", positions = c("preceding", "following")),
  ized_vowel        = list(group = "ized_vowel",  positions = c("preceding", "following"))
)

# writes the .tex tables of the units in `units` from a comparison table; returns their LaTeX text
write_pair_tables <- function(pairs_df, units, version = "full") {
  suffix <- version_suffix[[version]]
  pos_labels <- position_labels_by_version[[version]]
  
  # LaTeX text of every cell: LaTeX math for the minus sign and "<", p-value stars as superscripts
  latex_rows <- pairs_df %>%
    mutate(outcome_label = unname(outcome_labels[outcome]),
           block = if_else(is.na(position), outcome_label, paste0(outcome_label, ", ", str_to_lower(pos_labels[position]))),   # e.g. "F1, preceding vowels"
           contrast = str_remove_all(contrast, "[()]"),                            # emmeans writes (j/w) - h; the brackets are dropped
           contrast = str_replace_all(contrast, " - ", " $-$ "),
           estimate = str_replace(sprintf("%.3f", round(estimate, 3) + 0), "^-", "$-$"),   # + 0 turns -0.000 into 0.000
           SE = sprintf("%.3f", SE),
           df = sprintf("%.1f", df),
           t = str_replace(sprintf("%.2f", round(t.ratio, 2) + 0), "^-", "$-$"),
           p = case_when(is.na(p.value) ~ "--", p.value < .001 ~ "$<$.001", TRUE ~ sub("^0", "", sprintf("%.3f", p.value))),   # .034 (no leading zero)
           stars = case_when(is.na(p.value) ~ "", p.value < .001 ~ "***", p.value < .01 ~ "**", p.value < .05 ~ "*", p.value < .1 ~ ".", TRUE ~ ""),
           p = ifelse(stars == "", p, paste0(p, "\\textsuperscript{", stars, "}"))) %>%
    # blocks in the order feature, vowel position, -ized pair; the comparisons inside a block stay in emmeans order
    arrange(factor(outcome, levels = table_outcomes), factor(position, levels = position_levels), factor(set, levels = unique(na.omit(set))))
  
  tables <- list()
  for (unit_name in names(units)) {
    unit <- units[[unit_name]]
    for (set_label in names(feature_sets)) {
      table_key  <- paste0(unit_name, "_pairs_", set_label)
      table_name <- paste0(table_key, suffix)
      table_rows <- latex_rows %>%
        filter(group == unit$group, position %in% unit$positions, outcome %in% feature_sets[[set_label]])
      if (nrow(table_rows) == 0) next
      
      # the number of rows in each block, in the order the blocks are in (for pack_rows)
      block_counts <- table(factor(table_rows$block, levels = unique(table_rows$block)))
      block_index <- setNames(as.integer(block_counts), names(block_counts))
      
      latex <- table_rows %>%
        select(Contrast = contrast, Estimate = estimate, SE, df, `$t$` = t, `$p$` = p) %>%
        kable(format = "latex", booktabs = TRUE, longtable = TRUE, escape = FALSE, align = "lrrrrr", linesep = "",
              caption = paste0(table_captions[[table_key]], if (version == "thirds") table_caption_thirds else ""),
              label = table_name) %>%
        kable_styling(latex_options = "repeat_header", font_size = 9) %>%
        pack_rows(index = block_index, latex_gap_space = "0.5em")
      # the note is a normal wrapping paragraph under the table (kableExtra's footnote() would stretch a longtable past the page)
      note <- paste0(table_notes[[unit_name]], if (version == "thirds" && unit$group != "consonant") table_note_thirds else "")
      latex <- structure(paste0(latex, "\n\\par\\smallskip\n{\\footnotesize\\raggedright\\textit{Note.} ", note, "}\n"),
                         format = "latex", class = "knitr_kable")
      
      tables[[table_name]] <- latex
      cat(latex, file = file.path(table_dir, paste0(table_name, "_table.tex")))
    }
  }
  tables
}

## the model-output tables ---------------------------------------------------------------------------------------------
# One table per feature set and unit, like the pairwise tables, but with the output of the models themselves: every fixed effect (estimate,
# SE, df, t, p) and the variance of each random intercept, then the number of observations. One block per model: the feature, the vowel
# position and (-ized) the pair. File names: <unit>_model_<set>[_thirds]_table.tex, next to <unit>_pairs_<set>[_thirds]_table.tex.
model_table_random_effects <- TRUE        # FALSE = only the fixed effects and the number of observations

# the note under the model tables of a unit: model_notes (section 1b) with {reference} filled in. The reference level of a factor is its first
# level (lmer's default): for the consonants the first consonant in the data of each model, for the other targets other_targets[1], for the vowel a.
model_note <- function(unit_name) {                 # a function, so that other_targets (section 8) is only needed when a vowel table is written
  reference <- switch(unit_name,
                      consonant   = {                                                   # h instead of j/w for the models that leave j/w out
                        refs <- map_chr(table_outcomes, ~ consonants_in_model[[.x]][1])
                        paste0("Segment: ", paste(map_chr(unique(refs), ~ paste0(.x, " for ", paste(outcome_labels[table_outcomes[refs == .x]], collapse = ", "))), collapse = "; "))
                      },
                      other_vowel = {                                                   # the reference of each feature, as for the consonants
                        refs <- map_chr(table_outcomes, ~ other_levels_for(.x)[1])
                        paste0("Segment: ", paste(map_chr(unique(refs), ~ paste0(.x, " for ", paste(outcome_labels[table_outcomes[refs == .x]], collapse = ", "))), collapse = "; "))
                      },
                      ized_vowel  = "Segment: the plain target of each pair"
  )
  str_replace(model_notes[[unit_name]], fixed("{reference}"), reference)
}

# writes the .tex tables of the units in `units` from a table of model terms (see collect_model_terms); returns their LaTeX text
write_model_tables <- function(terms_df, units, version = "full") {
  suffix <- version_suffix[[version]]
  pos_labels <- position_labels_by_version[[version]]
  
  term_rows <- terms_df %>%
    mutate(outcome_label = unname(outcome_labels[outcome]),
           pair_label = map_chr(set, ~ if (is.na(.x)) "" else paste0(", ", paste(ized_targets[[.x]], collapse = " vs. "))),     # e.g. ", t vs. tˤ"
           block = paste0(outcome_label, if_else(is.na(position), "", paste0(", ", str_to_lower(pos_labels[position]))), pair_label),   # e.g. "F1, preceding vowels, t vs. tˤ"
           estimate_text = case_when(kind == "n" ~ sprintf("%d", as.integer(estimate)),
                                     kind == "random" ~ formatC(estimate, digits = 3, format = "fg"),          # 3 significant digits: 0.00542, 0.953
                                     TRUE ~ str_replace(sprintf("%.3f", round(estimate, 3) + 0), "^-", "$-$")),
           SE = if_else(is.na(SE), "", sprintf("%.3f", SE)),
           df = if_else(is.na(df), "", sprintf("%.1f", df)),
           t = if_else(is.na(t), "", str_replace(sprintf("%.2f", round(t, 2) + 0), "^-", "$-$")),
           stars = case_when(is.na(p) ~ "", p < .001 ~ "***", p < .01 ~ "**", p < .05 ~ "*", p < .1 ~ ".", TRUE ~ ""),
           p_text = case_when(is.na(p) ~ "", p < .001 ~ "$<$.001", TRUE ~ sub("^0", "", sprintf("%.3f", p))),
           p_text = if_else(stars == "", p_text, paste0(p_text, "\\textsuperscript{", stars, "}"))) %>%
    arrange(factor(outcome, levels = table_outcomes), factor(position, levels = position_levels), factor(set, levels = unique(na.omit(set))), row_order)
  
  tables <- list()
  for (unit_name in names(units)) {
    unit <- units[[unit_name]]
    for (set_label in names(feature_sets)) {
      table_key  <- paste0(unit_name, "_model_", set_label)
      table_name <- paste0(table_key, suffix)
      table_rows <- term_rows %>%
        filter(group == unit$group, position %in% unit$positions, outcome %in% feature_sets[[set_label]],
               model_table_random_effects | kind != "random")
      if (nrow(table_rows) == 0) next
      
      block_counts <- table(factor(table_rows$block, levels = unique(table_rows$block)))
      block_index <- setNames(as.integer(block_counts), names(block_counts))
      
      latex <- table_rows %>%
        select(Term = term_label, Estimate = estimate_text, SE, df, `$t$` = t, `$p$` = p_text) %>%
        kable(format = "latex", booktabs = TRUE, longtable = TRUE, escape = FALSE, align = "lrrrrr", linesep = "",
              caption = paste0(model_captions[[table_key]], if (version == "thirds") table_caption_thirds else ""),
              label = table_name) %>%
        kable_styling(latex_options = "repeat_header", font_size = 9) %>%
        pack_rows(index = block_index, latex_gap_space = "0.5em")
      note <- paste0(model_note(unit_name), if (version == "thirds" && unit$group != "consonant") table_note_thirds else "")
      latex <- structure(paste0(latex, "\n\\par\\smallskip\n{\\footnotesize\\raggedright\\textit{Note.} ", note, "}\n"),
                         format = "latex", class = "knitr_kable")
      
      tables[[table_name]] <- latex
      cat(latex, file = file.path(table_dir, paste0(table_name, "_table.tex")))
    }
  }
  tables
}

# the terms of ONE fitted model as rows: the fixed effects, the variance of each random intercept, the number of observations.
# `summary` is kept when the models are slimmed (free_memory), so this works after the fitted models are gone.
model_terms_of <- function(res) {
  if (is.null(res$summary)) return(NULL)                                       # a model that failed has no summary
  co <- as.data.frame(res$summary$coefficients)
  fixed <- tibble(kind = "fixed", term = rownames(co), estimate = co$Estimate, SE = co$`Std. Error`, df = co$df, t = co$`t value`, p = co$`Pr(>|t|)`)
  vc <- as.data.frame(res$summary$varcor)
  random <- tibble(kind = "random", term = vc$grp, estimate = vc$vcov, SE = NA_real_, df = NA_real_, t = NA_real_, p = NA_real_)
  bind_rows(fixed, random, tibble(kind = "n", term = "n", estimate = res$n_obs, SE = NA_real_, df = NA_real_, t = NA_real_, p = NA_real_)) %>%
    arrange(factor(kind, levels = c("fixed", "random", "n")), match(term, c("participant", "phrase", "carrierphrase", "Residual"))) %>%   # participant, word, carrier phrase, residual
    mutate(row_order = row_number(),
           term_label = case_when(                                              # the names of the coefficients, as they are in the text
             term == "(Intercept)" ~ "Intercept",
             kind == "fixed" & str_detect(term, "^(Consonant|Segment)") ~ paste0("Segment: ", str_remove(term, "^(Consonant|Segment)")),
             kind == "fixed" & str_detect(term, "^interval") ~ paste0("Vowel: ", str_remove(term, "^interval")),
             term == "participant" ~ "Participant (variance)",
             term == "phrase" ~ "Word (variance)",
             term == "carrierphrase" ~ "Carrier phrase (variance)",
             term == "Residual" ~ "Residual (variance)",
             term == "n" ~ "Observations",
             TRUE ~ term))
}

# a figure unit = one group of the comparison table and ONE position (NA for the consonants): the forest plots and box_and_forest figures are made per unit.
figure_units <- bind_rows(
  tibble(name = "consonant", group = "consonant", position = NA_character_),
  expand_grid(group = c("other_vowel", "ized_vowel"), position = position_levels) %>% mutate(name = paste(group, position, sep = "_"))
)

## the forest plots ----------------------------------------------------------------------------------------------------
# One row per pairwise comparison: the estimated difference with its 95% interval, sorted by the size of the difference (lowest at the
# bottom), except for the groups in forest_fixed_order_groups, whose rows keep the order of segment_orders (the first pair at the top). A filled dot and a solid bar = significant (Tukey-adjusted p < .05, as in the tables); an open dot and a faded bar =
# not significant. The interval is Tukey-adjusted too (the same adjustment as the p-values), so a bar that crosses the dashed zero line is
# not significant. Each pair is written "earlier - later" in the segment order of its group (see segment_orders).
forest_fixed_order_groups <- "ized_vowel"    # groups whose rows are NOT sorted by the estimate: t - tˤ on top, then d - dˤ, then s - sˤ (segment_orders)
forest_colors <- c("Not Significant" = "#d01c8b", "Significant" = "#4dac26")          # colours of the dot and the bar
forest_shapes <- c("Not Significant" = 1, "Significant" = 16)                          # 16 = filled dot, 1 = open dot
forest_faded_alpha <- 0.4                                                              # opacity of the not significant bars and dots (1 = fully opaque)
forest_legend_title <- "p < .05"
# The line of text above each panel (under the feature name) and the axis label: every row is "A − B", A being the segment written first
# in the row label. Left of the dashed line B is higher, right of it A is higher.
forest_first_label  <- "A"                    # what the first segment of a pair is called in the header
forest_second_label <- "B"
forest_arrow        <- "↑"               # the arrow after A and B (an up arrow)
forest_header_size  <- 6.5                    # size of the header text (before forest_text_scale)
forest_x_label <- paste0("Estimated Difference (", forest_first_label, " − ", forest_second_label, ")")
forest_point_size <- 6
# Every text size, the dots and the legend keys of the forest plots are multiplied by this. The sizes before the scale are those of the
# distribution plots of section 5 (axis text 20, legend text 20); the forest figures are wider, so they need larger text to look the same on a page.
# The left plot of the box_and_forest figures is scaled by it too, so the two plots match. 1 = the sizes of the distribution plots.
forest_text_scale <- 1.3
forest_per_feature <- FALSE                  # FALSE = the features of feature_sets side by side in one figure (like the tables);
# TRUE = one figure for each feature
show_forests <- TRUE                         # TRUE = each forest plot is also drawn in the plot window
forest_group_titles <- c(consonant   = "Consonants",
                         other_vowel = "Vowels Next to the Other Targets",
                         ized_vowel  = "Vowels Next to Plain and Pharyngealized Targets")

# the drawing of one forest figure (the features in plot_data side by side). title = NULL leaves the title out.
forest_plot <- function(plot_data, header_data, title = NULL) {
  s <- forest_text_scale
  ggplot(plot_data, aes(x = estimate, y = y)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
    geom_errorbar(aes(xmin = low, xmax = high, color = sig, alpha = sig), orientation = "y", width = 0.5, linewidth = 0.9 * s) +
    geom_point(aes(color = sig, shape = sig, alpha = sig), size = forest_point_size * s, stroke = 1.4) +
    scale_color_manual(values = forest_colors, name = forest_legend_title, drop = FALSE) +
    scale_shape_manual(values = forest_shapes, name = forest_legend_title, drop = FALSE) +
    scale_alpha_manual(values = c("Significant" = 1, "Not Significant" = forest_faded_alpha), name = forest_legend_title, drop = FALSE) +
    # header line: "A - B" above the row labels, "B ↑" left of the zero line, "A ↑" right of it
    geom_blank(data = header_data, aes(x = x_low), inherit.aes = FALSE) +
    geom_blank(data = header_data, aes(x = x_high), inherit.aes = FALSE) +
    geom_text(data = header_data, aes(x = -Inf, y = n + 1, label = paste(forest_first_label, "−", forest_second_label)),
              hjust = 1.08, size = forest_header_size * s, fontface = "bold", family = plot_font, inherit.aes = FALSE) +
    geom_text(data = header_data, aes(x = -gap, y = n + 1, label = paste(forest_second_label, forest_arrow)),
              hjust = 1, size = forest_header_size * s, family = plot_font, inherit.aes = FALSE) +
    geom_text(data = header_data, aes(x = gap, y = n + 1, label = paste(forest_first_label, forest_arrow)),
              hjust = 0, size = forest_header_size * s, family = plot_font, inherit.aes = FALSE) +
    scale_y_discrete(labels = function(x) sub("^.*\\|", "", x), expand = expansion(add = c(0.6, 1.6))) +
    scale_x_continuous(n.breaks = 4) +
    coord_cartesian(clip = "off") +                                              # lets "A - B" sit outside the panel, above the row labels
    facet_wrap(~ outcome, scales = "free", nrow = 1, labeller = labeller(outcome = outcome_labels)) +
    labs(title = title, x = forest_x_label, y = NULL) +
    theme_minimal(base_family = plot_font) +
    theme(panel.grid.minor = element_blank(),
          legend.position = "bottom",
          legend.title = element_text(size = 20 * s),
          legend.text  = element_text(size = 20 * s),
          legend.key.width = unit(2.5 * s, "cm"),
          legend.key.size  = unit(1.5 * s, "cm"),
          strip.text   = element_text(size = 20 * s, face = "bold"),
          axis.title.x = element_text(size = 20 * s, margin = margin(t = 20)),
          axis.text.x  = element_text(size = 20 * s),
          axis.text.y  = element_text(size = 20 * s),
          plot.title   = element_text(size = 24 * s, face = "bold", hjust = 0.5)) +
    guides(color = guide_legend(override.aes = list(size = forest_point_size * s, linewidth = 1.2 * s)))      # the colour, shape and opacity keys are one merged legend
}

write_forests <- function(pairs_df, units, orders, version = "full") {
  suffix <- version_suffix[[version]]
  pos_labels <- position_labels_by_version[[version]]
  forest_sets <- if (forest_per_feature) setNames(as.list(table_outcomes), table_outcomes) else feature_sets
  kept <- list()
  n_checked <- 0; n_disagree <- 0
  
  for (k in seq_len(nrow(units))) {
    unit <- units[k, ]
    forest_order <- orders[[unit$group]]
    
    # the pairs of this unit, written "earlier - later" in forest_order (the estimate changes sign when a pair is swapped), with the
    # Tukey-adjusted interval: the multiplier depends on the number of segments compared in that model (k)
    pair_summary <- pairs_df %>%
      filter(group == unit$group, position %in% unit$position) %>%
      mutate(contrast = str_remove_all(contrast, "[()]")) %>%
      separate(contrast, into = c("first", "second"), sep = " - ") %>%
      mutate(flip = match(first, forest_order) > match(second, forest_order),
             a = if_else(flip, second, first),
             b = if_else(flip, first, second),
             estimate = if_else(flip, -estimate, estimate)) %>%
      group_by(outcome, set) %>%
      mutate(n_segments = n_distinct(c(a, b)),
             crit = qtukey(0.95, n_segments, df) / sqrt(2),
             low = estimate - crit * SE,
             high = estimate + crit * SE) %>%
      ungroup() %>%
      mutate(sig = factor(if_else(coalesce(p.value < .05, FALSE), "Significant", "Not Significant"),
                          levels = c("Significant", "Not Significant")),         # Significant first in the legend
             contrast_label = paste(a, "−", b))
    
    n_checked <- n_checked + nrow(pair_summary)
    n_disagree <- n_disagree + sum((pair_summary$low > 0 | pair_summary$high < 0) != (pair_summary$sig == "Significant"), na.rm = TRUE)
    
    for (set_label in names(forest_sets)) {
      outcomes <- forest_sets[[set_label]]
      figure_name <- paste0(unit$name, "_forest_", set_label, suffix)
      
      # rows sorted by the estimate within each feature (y is "feature|contrast" so that every panel has its own order)
      plot_data <- pair_summary %>%
        filter(outcome %in% outcomes) %>%
        mutate(outcome = factor(outcome, levels = outcomes)) %>%
        {if (unit$group %in% forest_fixed_order_groups) arrange(., outcome, desc(match(a, forest_order)), desc(match(b, forest_order)))   # the first pair at the top
          else arrange(., outcome, estimate)} %>%
        mutate(y = factor(paste(outcome, contrast_label, sep = "|"), levels = unique(paste(outcome, contrast_label, sep = "|"))))
      if (nrow(plot_data) == 0) next
      n_rows <- max(count(plot_data, outcome)$n)
      
      # the header line of each panel: sits one row above the top row. The invisible points keep room on both sides of the dashed zero
      # line (at least 18% of the data range), so "B ↑" and "A ↑" always fit beside it.
      header_data <- plot_data %>%
        group_by(outcome) %>%
        summarise(n = n_distinct(y),
                  span = max(high, 0) - min(low, 0),
                  x_low = min(min(low), -0.18 * span),
                  x_high = max(max(high), 0.18 * span),
                  gap = 0.03 * (x_high - x_low), .groups = "drop")      # the distance of "B ↑" and "A ↑" from the zero line
      
      title <- paste0("Pairwise Contrasts: ", forest_group_titles[[unit$group]],
                      if (is.na(unit$position)) "" else paste0(" (", pos_labels[[unit$position]], ")"))
      
      p <- forest_plot(plot_data, header_data, title)
      
      ggsave(filename = file.path(fig_dir, paste0(figure_name, ".pdf")), plot = p,
             width = 7 * length(outcomes) + 1, height = 3.5 + 0.45 * forest_text_scale * (n_rows + 2),    # 7 inches per feature; 0.45 inch per row (more with larger text), plus two rows for the header
             device = cairo_pdf)
      if (show_forests) print(p)
      if (!free_memory) kept[[figure_name]] <- p
      if (make_box_and_forest) {                                  # one forest per feature, for the box_and_forest figures (section 11)
        for (f in outcomes) {
          bf_keep("forest", unit$name, version, f,
                  forest_plot(filter(plot_data, outcome == f), filter(header_data, outcome == f), title = NULL))
        }
      }
    }
  }
  cat("Forest plots: intervals that disagree with the p-value:", n_disagree, "of", n_checked, "comparisons\n")
  kept
}

## ---- 7. Consonant tables and forest plots -------------------------------------------------------------------------
consonant_pairs_long <- consonant_all_pairs %>%
  mutate(group = "consonant", position = NA_character_, set = NA_character_, contrast = as.character(contrast)) %>%
  select(all_of(pair_cols)) %>%
  as_tibble()
consonant_latex <- write_pair_tables(consonant_pairs_long, table_units["consonant"])
consonant_terms <- map_dfr(table_outcomes, ~ model_terms_of(consonant_results[[.x]]) %>% mutate(outcome = .x)) %>%
  mutate(group = "consonant", position = NA_character_, set = NA_character_)
consonant_model_latex <- write_model_tables(consonant_terms, table_units["consonant"])
forests <- write_forests(consonant_pairs_long, filter(figure_units, group == "consonant"),
                         orders = list(consonant = interval_orders$f0))

## ======================================================================================================
## PART C: VOWELS (full vowels and vowel thirds)
## ======================================================================================================

## ---- 8. Vowel settings -------------------------------------------------------------------------------------------
# vowel labels reduced to a / i / u (length marks ignored); any other vowel (the diphthongs aɪ and aʊ, e ...) is dropped. Only analysis_vowel is analysed.
vowel_key <- c("ɑ" = "a", "a" = "a", "æ" = "a", "i" = "i", "ɪ" = "i", "u" = "u", "ʊ" = "u")

# the -ized pairs and the other targets
ized_targets <- list(
  t_ized = c("t", "tˤ"),
  d_ized = c("d", "dˤ"),
  s_ized = c("s", "sˤ")
)
other_targets <- c("ħ", "ʕ", "h", "ʔ", "w", "j")        # as labelled in the data; the models use Consonant, which merges w and j into j/w (as for the consonants)
# the levels of Consonant in the other-target models of a feature, the reference level first: the labels left after drop_consonants, with w and j
# merged into j/w, and j/w as the reference (as in section 3); without j/w the reference is the first level in the alphabet (h)
other_levels_for <- function(feature) {
  labels <- setdiff(other_targets, drop_consonants[[feature]])
  f <- factor(if_else(labels %in% c("j", "w"), "j/w", labels))
  if ("j/w" %in% levels(f)) f <- relevel(f, ref = "j/w")
  levels(f)
}
# The vowel of every vowel analysis (-ized and other targets): models and plots use only this vowel. Any other vowel is filtered out when the
# vowel data are loaded (load_vowel_data), so the models have no vowel term. One vowel only.
analysis_vowel <- "a"

# the right-hand side of the models (the preceding and the following vowels are always fit in separate models)
random_terms <- "(1|participant) + (1|phrase) + (1|carrierphrase)"
ized_rhs  <- paste("Segment", random_terms, sep = " + ")
other_rhs <- consonant_rhs                                        # the other targets are the consonants of section 3: the same model (Consonant = Segment with w and j merged)

# colours of the -ized categories
segment_colors <- c("t" = "#fdb462", "tˤ" = "#d95f02",
                    "d" = "#bebada", "dˤ" = "#7570b3",
                    "s" = "#8dd3c7", "sˤ" = "#1b9e77")
# What the vowel plots show: the column the models are fit to (model_specs$response, the z-scored values; F1 and F2 are normalized already)
# with the axis labels of the consonant plots (plot_specs, section 5).
plot_columns <- setNames(model_specs$response, model_specs$name)    # e.g. CPP = "CPP_mean_log_z"
y_labels     <- setNames(plot_specs$y_label, plot_specs$name)       # e.g. CPP = "Normalized CPP"
# titles by feature
feature_titles <- c(f0 = "f0", CPP = "Cepstral Peak Prominence", soe = "Strength of Excitation",
                    F1 = "F1", F2 = "F2", H1res = "Residual H1*")
panel_titles <- sapply(ized_targets, function(x) paste(paste0("/", x, "/"), collapse = " vs. "))     # "/t/ vs. /tˤ/", "/d/ vs. /dˤ/", "/s/ vs. /sˤ/"

# paired-line figure (-ized): lines between the two conditions of each participant, and the line through the group means
paired_line_colour <- "grey55"
group_mean_colour  <- "black"

# other-target distribution plots
other_plot_style <- "half_violin"                          # "half_violin" = half violin + box plot, as for the consonants (section 5);
# "box" = box-and-whisker plot with the individual values
other_plot_flip  <- TRUE                                   # TRUE = categories run up the vertical axis (flipped, as the consonant plots in section 5);
# FALSE = categories along the bottom. Only used when other_plot_style is "half_violin"
# (the consonants of the other-target plots, their order and their colours are those of the consonant plots: interval_orders, interval_colors)

# the order of the segments of the vowel groups; a pair is always written "earlier - later" in this order
segment_orders <- list(
  other_vowel = interval_orders$CPP,                                            # the consonant order of the plots: h j/w ʕ ħ ʔ
  ized_vowel  = unlist(ized_targets, use.names = FALSE)                         # t tˤ d dˤ s sˤ: each plain segment next to its pharyngealized partner
)

# the layers that draw the distributions (the two styles; every other part of the plot is shared)
distribution_layers <- if (other_plot_style == "half_violin") {
  list(geom_half_violin(side = "r", alpha = 0.7, trim = TRUE, width = 1, show.legend = FALSE),
       geom_boxplot(width = 0.3, alpha = 0.7, outlier.shape = NA, position = position_nudge(x = -0.2), show.legend = FALSE))
} else {
  list(geom_boxplot(width = 0.55, outlier.shape = NA, alpha = 0.85),
       geom_jitter(width = 0.15, size = 1, alpha = 0.3))
}
vowel_note <- paste0("Vowel: /", analysis_vowel, "/")
flip_plot <- other_plot_style == "half_violin" && other_plot_flip

## ---- 8b. Summary table of the models (a plain list of the models that are run) ----------------------------------------
# Like the consonant formula table (section 4), but for every group: one row per kind of model, with the dependent variable written as
# "Acoustic Feature" (every feature has the same model). The rows are split as the analyses are: the segments that are fit, and for the
# vowels the position. The formulas come from the objects that fit the models (consonant_rhs, ized_rhs, other_rhs) and the consonants from
# the data each consonant model was fit on, so the table follows the models if they change. The models are the same for the full vowels and
# the vowel thirds. The wording of the caption is in section 1b (summary_caption).
model_summary_widths <- c("8.2cm", "4.2cm", "2.6cm")       # widths of the Model, Segments and Vowel Position columns (the text wraps inside them)
formula_names <- c("\\bConsonant\\b" = "Segment", "\\binterval\\b" = "Vowel", "\\bparticipant\\b" = "Participant",
                   "\\bphrase\\b" = "Word", "\\bcarrierphrase\\b" = "Carrier phrase")        # name in the code = name in the table
formula_text <- function(rhs) {
  rhs <- str_replace_all(rhs, formula_names)
  rhs <- str_replace_all(rhs, fixed("|"), " $\\mid$ ")                                          # LaTeX symbols for ~ and |
  paste0("Acoustic Feature $\\sim$ ", rhs)
}
sets_text <- function(x) paste(x, collapse = ", ")

# the features of the tables (table_outcomes: f0 is not in the summary), formants first
summary_features <- unname(outcome_labels[table_outcomes])

# the consonants in each consonant model (from its data); features fit to the same consonants share a row. A row that holds only some of
# the features says which ones after the segments.
consonant_rows <- tibble(feature = summary_features,
                         segments = map_chr(table_outcomes, ~ sets_text(intersect(c("ħ", "ʕ", "h", "ʔ", "j/w"), consonants_in_model[[.x]])))) %>%
  group_by(segments) %>%
  summarise(feature = sets_text(feature), .groups = "drop") %>%
  arrange(desc(str_detect(feature, "F1"))) %>%                       # the row with the formants on top
  transmute(Group = "Pharyngeal, Laryngeal, and Approximant Groups",
            Model = formula_text(consonant_rhs),
            Segments = if_else(feature == sets_text(summary_features), segments, paste0(segments, " (", feature, " only)")),
            Position = "--")

# the preceding and the following vowels each get their own model (no position factor, no interaction)
vowel_position_text <- sets_text(str_to_title(unname(vowel_positions)))        # "Preceding, Following"
# the segments of the other-target vowel models (the same as the consonants: other_levels_for); features with the same segments share a row
other_vowel_rows <- tibble(feature = summary_features,
                           segments = map_chr(table_outcomes, ~ sets_text(intersect(c("ħ", "ʕ", "h", "ʔ", "j/w"), other_levels_for(.x))))) %>%
  group_by(segments) %>%
  summarise(feature = sets_text(feature), .groups = "drop") %>%
  arrange(desc(str_detect(feature, "F1"))) %>%
  transmute(Group = "Vowels Adjacent to Pharyngeal, Laryngeal, and Approximant Groups",
            Model = formula_text(other_rhs),
            Segments = if_else(feature == sets_text(summary_features), segments, paste0(segments, " (", feature, " only)")),
            Position = vowel_position_text)

vowel_rows <- bind_rows(
  other_vowel_rows,
  map_dfr(names(ized_targets), function(set_name) {
    tibble(Group = "Vowels Adjacent to Plain and Pharyngealized Groups",
           Model = formula_text(ized_rhs), Segments = sets_text(ized_targets[[set_name]]), Position = vowel_position_text)
  })
)

model_summary <- bind_rows(consonant_rows, vowel_rows)
print(model_summary, n = Inf, width = Inf)

model_summary_latex <- model_summary %>%
  select(Model, Segments, `Vowel Position` = Position) %>%
  kable(format = "latex", booktabs = TRUE, escape = FALSE, align = "lll", linesep = "",
        caption = summary_caption, label = "models_summary") %>%
  column_spec(1, width = model_summary_widths[1]) %>%                          # long cells wrap inside these widths
  column_spec(2, width = model_summary_widths[2]) %>%
  column_spec(3, width = model_summary_widths[3]) %>%
  pack_rows(index = table(factor(model_summary$Group, levels = unique(model_summary$Group))), bold = TRUE) %>%
  kable_styling(latex_options = "hold_position", font_size = 9)
cat(model_summary_latex, file = file.path(table_dir, "model_summary_table.tex"))

## ---- 9. Vowel functions --------------------------------------------------------------------------------------------
## data -----------------------------------------------------------------------------------------------------------------
# loads one vowel file, prepares it like the consonants, reduces the vowel labels to a / i / u and keeps only analysis_vowel
load_vowel_data <- function(version) {
  d <- prepare_units(read.csv(file.path(data_dir, vowel_files[[version]])), paste("vowel", version))      # interval = the vowel, Segment = the target next to it
  vowel_category <- unname(vowel_key[str_remove_all(d$interval, "[ːˑ:]")])        # NA = not in the key
  
  cat("\n--- Vowel labels dropped (not in the key) ---\n")
  print(d %>% as_tibble() %>% filter(is.na(vowel_category)) %>% count(interval, sort = TRUE), n = Inf)
  
  d <- d %>%
    mutate(interval_detail = interval,                                              # the original label
           interval = factor(vowel_category, levels = c("a", "i", "u"))) %>%
    filter(!is.na(interval))
  cat("\n--- Vowel tokens kept, by original label ---\n")
  print(d %>% as_tibble() %>% count(interval, interval_detail), n = Inf)
  
  cat("\n--- Vowels left out of the analyses (only /", analysis_vowel, "/ is analysed) ---\n", sep = "")
  print(d %>% as_tibble() %>% filter(interval != analysis_vowel) %>% count(interval, interval_detail), n = Inf)
  d %>% filter(interval == analysis_vowel) %>% mutate(interval = droplevels(interval))
}

# the data sets of the models: for each position (prec, fol) three -ized sets (t_ized_prec, ..., s_ized_fol) and one other-target set
# (other_prec, other_fol)
build_vowel_sets <- function(vowel_data) {
  ized <- list()
  other <- list()
  for (pos in names(position_codes)) {
    for (set_name in names(ized_targets)) {
      ized[[paste0(set_name, "_", pos)]] <- vowel_data %>%
        filter(Segment %in% ized_targets[[set_name]], vowel_position == position_codes[[pos]])
    }
    other[[paste0("other_", pos)]] <- vowel_data %>%
      filter(Segment %in% other_targets, vowel_position == position_codes[[pos]]) %>%
      mutate(Segment = factor(Segment, levels = other_targets),                                              # as labelled (used to leave w and j out)
             Consonant = relevel(factor(if_else(Segment %in% c("j", "w"), "j/w", as.character(Segment))), ref = "j/w"))     # as for the consonants
  }
  list(ized = ized, other = other)
}

## models ---------------------------------------------------------------------------------------------------------------
# one model per feature for one data set; a model that fails is recorded as $error and the loop carries on. drop_segments = the segments a
# feature leaves out (a list by feature, like drop_consonants: F1 and F2 leave out w and j).
# $pairs = the comparisons sorted by p; $pairs_emm = the same in the order emmeans lists them (the tables use this one)
fit_feature_models <- function(data, rhs, with_anova = FALSE, drop_segments = list(), term = "Segment") {      # term = the factor compared
  out <- list()
  for (i in seq_len(nrow(model_specs))) {
    spec <- model_specs[i, ]
    dat <- data %>%                                                   # flagged outliers, rows with no value and the segments this feature leaves out are removed
      filter(is.na(.data[[spec$flag]]) | .data[[spec$flag]] != "outlier",
             !is.na(.data[[spec$response]]),
             !Segment %in% drop_segments[[spec$name]]) %>%
      droplevels()                                                    # a segment with no values drops out of the model and the comparisons
    out[[spec$name]] <- tryCatch({
      f    <- as.formula(paste(spec$response, "~", rhs), env = globalenv())      # no link to this function's memory
      mod  <- eval(bquote(lmer(.(f), data = dat)))
      emms <- emmeans(mod, as.formula(paste("~", term)), lmer.df = "satterthwaite", data = dat)
      pairs_emm <- as.data.frame(pairs(emms))
      res <- list(model = mod,
                  summary = summary(mod, correlation = FALSE),                  # no correlation block: printing it warns about non-ASCII Segment labels
                  emmeans = emms,
                  pairs = arrange(pairs_emm, p.value),
                  pairs_emm = pairs_emm,
                  n_obs = nrow(dat), segments = levels(dat[[term]]), data = dat)      # segments = the levels in the model, reference first
      if (with_anova) res$anova <- anova(mod)                                   # Type III F-tests: the overall test of Segment
      res
    }, error = function(e) list(error = conditionMessage(e), n_obs = nrow(dat), data = dat))     # data kept so a failure can be inspected
  }
  out
}

fit_ized_models  <- function(sets) map(sets, ~ fit_feature_models(.x, ized_rhs))
fit_other_models <- function(sets) map(sets, ~ fit_feature_models(.x, other_rhs, with_anova = TRUE, drop_segments = drop_consonants, term = "Consonant"))     # F1 and F2: no w, j

# the comparisons of every model in one table, and the same tidied for reading (Tukey-adjusted within each model, not across models)
all_pairs_of <- function(results) map_dfr(results, function(s) map_dfr(s, ~ .x$pairs, .id = "model"), .id = "set")

tidy_pairs_table <- function(results) {
  all_pairs_of(results) %>%
    mutate(sig = case_when(p.value < .001 ~ "***", p.value < .01 ~ "**", p.value < .05 ~ "*", p.value < .1 ~ ".", TRUE ~ ""),
           set = factor(set, levels = names(results)),
           model = factor(model, levels = model_specs$name)) %>%
    arrange(set, model) %>%
    transmute(set = as.character(set), outcome = as.character(model), contrast,
              estimate = round(estimate, 3), SE = round(SE, 3), df = round(df, 1),
              t.ratio = round(t.ratio, 2), p.value = signif(p.value, 3), sig) %>%
    as_tibble()
}

# models that failed, if any (empty = every model ran)
failed_models_of <- function(results) {
  map_dfr(results, function(s) {
    map_dfr(s, function(m) if (!is.null(m$error)) tibble(n_obs = m$n_obs, error = m$error), .id = "model")
  }, .id = "set")
}

# the overall tests of every other-target model: one row per data set x feature (the term Segment)
other_effects_of <- function(results) {
  map_dfr(results, function(s) {
    map_dfr(s, function(m) {
      if (is.null(m$anova)) return(NULL)                 # a model that failed has no anova
      as.data.frame(m$anova) %>% rownames_to_column("term")
    }, .id = "model")
  }, .id = "set") %>%
    rename(p.value = `Pr(>F)`) %>%
    as_tibble()
}

# all comparisons of one vowel version in the comparison-table layout of Part B (feature set to table_outcomes; no f0)
collect_vowel_pairs <- function(ized_results, other_results) {
  bind_rows(
    map_dfr(names(position_codes), function(pos) {
      map_dfr(table_outcomes, function(outcome) {
        res <- other_results[[paste0("other_", pos)]][[outcome]]
        if (is.null(res$pairs_emm)) return(NULL)                                    # a model that failed has no comparisons
        res$pairs_emm %>%
          mutate(group = "other_vowel", position = position_codes[[pos]], set = NA_character_, outcome = outcome, contrast = as.character(contrast))
      })
    }),
    map_dfr(names(ized_targets), function(set_name) {
      map_dfr(names(position_codes), function(pos) {
        map_dfr(table_outcomes, function(outcome) {
          res <- ized_results[[paste0(set_name, "_", pos)]][[outcome]]
          if (is.null(res$pairs)) return(NULL)
          res$pairs %>%
            mutate(group = "ized_vowel", position = position_codes[[pos]], set = set_name, outcome = outcome, contrast = as.character(contrast))
        })
      })
    })
  ) %>%
    select(all_of(pair_cols)) %>%
    as_tibble()
}

# the terms of every vowel model in one table (as collect_vowel_pairs does for the comparisons)
collect_vowel_terms <- function(ized_results, other_results) {
  bind_rows(
    map_dfr(names(position_codes), function(pos) {
      map_dfr(table_outcomes, function(outcome) {
        model_terms_of(other_results[[paste0("other_", pos)]][[outcome]]) %>%
          mutate(group = "other_vowel", position = position_codes[[pos]], set = NA_character_, outcome = outcome)
      })
    }),
    map_dfr(names(ized_targets), function(set_name) {
      map_dfr(names(position_codes), function(pos) {
        map_dfr(table_outcomes, function(outcome) {
          model_terms_of(ized_results[[paste0(set_name, "_", pos)]][[outcome]]) %>%
            mutate(group = "ized_vowel", position = position_codes[[pos]], set = set_name, outcome = outcome)
        })
      })
    })
  ) %>% as_tibble()
}

## figures: -ized -------------------------------------------------------------------------------------------------------
# (the plotted values are the column each model was fit to, from the data it used)
# the values behind the -ized figures of one feature and one position (prec / fol / all): the token values of each model, the participant
# means (one per participant and Segment), and the p-value of each panel = each model. A model that failed has no panel.
ized_figure_data <- function(ized_results, feature, pos) {
  response <- plot_columns[[feature]]                                                # the z-scored column (see plot_columns, section 8)
  tokens <- list(); means <- list(); ps <- list()
  for (set_name in names(ized_targets)) {
    key <- paste0(set_name, "_", pos)
    res <- ized_results[[key]][[feature]]
    if (is.null(res$model)) next
    set_f <- factor(set_name, levels = names(ized_targets))                          # the panel (column): t, d, s
    seg_levels <- ized_targets[[set_name]]
    tokens[[key]] <- res$data %>%
      transmute(set = set_f, Segment = factor(Segment, levels = seg_levels), value = .data[[response]])
    means[[key]] <- res$data %>%
      group_by(participant, Segment) %>%
      summarise(value = mean(.data[[response]], na.rm = TRUE), .groups = "drop") %>%
      mutate(set = set_f, Segment = factor(Segment, levels = seg_levels))
    ps[[key]] <- tibble(key = key, set = set_f, p = res$pairs$p.value[1])
  }
  if (length(tokens) == 0) return(NULL)
  list(tokens = bind_rows(tokens), means = bind_rows(means), p = bind_rows(ps))
}

# bracket height and label of each panel; the label comes from the p-value in that model's $pairs: *** < .001, ** < .01, * < .05, otherwise "n.s."
bracket_data <- function(values, ps) {
  y_span <- diff(range(values$value, na.rm = TRUE))
  ps %>%
    left_join(values %>% group_by(set) %>% summarise(top = max(value, na.rm = TRUE), .groups = "drop"), by = "set") %>%
    mutate(label = case_when(is.na(p) ~ "NA", p < .001 ~ "***", p < .01 ~ "**", p < .05 ~ "*", TRUE ~ "n.s."),
           y = top + 0.06 * y_span,
           tick = 0.02 * y_span)
}
bracket_layers <- function(ann_df) {
  list(geom_segment(data = ann_df, aes(x = 1, xend = 2, y = y, yend = y), inherit.aes = FALSE),
       geom_segment(data = ann_df, aes(x = 1, xend = 1, y = y, yend = y - tick), inherit.aes = FALSE),
       geom_segment(data = ann_df, aes(x = 2, xend = 2, y = y, yend = y - tick), inherit.aes = FALSE),
       geom_text(data = ann_df, aes(x = 1.5, y = y, label = label), vjust = -0.5, size = 6, inherit.aes = FALSE))
}
ized_theme <- function(facet = facet_grid(. ~ set, scales = "free_x", labeller = labeller(set = panel_titles))) {
  list(facet,
       scale_fill_manual(values = segment_colors, guide = "none"),
       scale_x_discrete(labels = function(x) paste0("/", x, "/")),
       scale_y_continuous(expand = expansion(mult = c(0.03, 0.12))),
       theme_minimal(base_size = 18, base_family = plot_font),
       theme(panel.spacing.x = unit(1.2, "cm"),
             panel.grid.major.x = element_blank(),
             strip.text = element_text(size = 18),
             plot.title = element_text(hjust = 0.5, size = 24),
             plot.subtitle = element_text(hjust = 0.5, size = 18),
             plot.margin = margin(15, 15, 15, 15)))
}

# box plots of the token values (as before), one figure per feature and position
plot_ized_boxes <- function(fig, ann_df, feature, subtitle) {
  ggplot(fig$tokens, aes(x = Segment, y = value, fill = Segment)) +
    geom_boxplot(width = 0.55, outlier.shape = NA, alpha = 0.85) +
    geom_jitter(width = 0.15, size = 1, alpha = 0.3) +
    bracket_layers(ann_df) +
    ized_theme() +
    labs(x = NULL, y = y_labels[[feature]], title = feature_titles[[feature]], subtitle = subtitle)
}

# NEW: one point per participant and condition (the participant's mean over their tokens), a line joining the two points of the same
# participant (a participant with only one of the two conditions has a point and no line), and the line through the group means
plot_ized_paired <- function(fig, ann_df, feature, subtitle) {
  ggplot(fig$means, aes(x = Segment, y = value)) +
    geom_line(aes(group = participant), colour = paired_line_colour, alpha = 0.6, linewidth = 0.4) +
    geom_point(aes(fill = Segment), shape = 21, size = 2.5, colour = "black", alpha = 0.85) +
    stat_summary(aes(group = 1), fun = mean, geom = "line", colour = group_mean_colour, linewidth = 1.6) +
    stat_summary(aes(fill = Segment), fun = mean, geom = "point", shape = 23, size = 5, colour = group_mean_colour) +
    bracket_layers(ann_df) +
    ized_theme() +
    labs(x = NULL, y = paste("Participant mean:", y_labels[[feature]]), title = feature_titles[[feature]], subtitle = subtitle)
}

# F1 and F2 box plots in one figure: one row per feature (F1 on top, F2 below), one column per pair (t, d, s), for ONE position
ized_f1f2_features  <- c("F1", "F2")                       # the rows, top to bottom
ized_f1f2_positions <- c("prec", "fol")                    # one figure for each: preceding and following
plot_ized_f1f2 <- function(tokens, ann_df, subtitle) {
  ggplot(tokens, aes(x = Segment, y = value, fill = Segment)) +
    geom_boxplot(width = 0.55, outlier.shape = NA, alpha = 0.85) +
    geom_jitter(width = 0.15, size = 1, alpha = 0.3) +
    bracket_layers(ann_df) +
    ized_theme(facet_grid(feature ~ set, scales = "free", switch = "y",              # the feature name (the row) on the left, the pair on top
                          labeller = labeller(set = panel_titles, feature = y_labels))) +
    theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 90)) +
    labs(x = NULL, y = NULL, title = paste(ized_f1f2_features, collapse = " and "), subtitle = subtitle)
}

# saves the box plot and the paired-line plot of every feature and every position; returns the p-value / label drawn in every panel
write_ized_figures <- function(ized_results, version) {
  suffix <- version_suffix[[version]]
  pos_labels <- position_labels_by_version[[version]]
  audit <- list()
  for (pos in names(vowel_positions)) {
    subtitle <- pos_labels[[position_codes[[pos]]]]
    for (feature in model_specs$name) {
      fig <- ized_figure_data(ized_results, feature, pos)
      if (is.null(fig)) next
      ann_box    <- bracket_data(fig$tokens, fig$p)
      ann_paired <- bracket_data(fig$means,  fig$p)
      
      # cairo_pdf so that installed fonts and the IPA symbols work in the PDF
      ggsave(filename = file.path(fig_dir, paste0(feature, "_", position_codes[[pos]], suffix, ".pdf")),
             plot = plot_ized_boxes(fig, ann_box, feature, subtitle), width = 12, height = 5.5, device = cairo_pdf)
      ggsave(filename = file.path(fig_dir, paste0(feature, "_paired_", position_codes[[pos]], suffix, ".pdf")),
             plot = plot_ized_paired(fig, ann_paired, feature, subtitle), width = 12, height = 5.5, device = cairo_pdf)
      audit[[paste(pos, feature)]] <- ann_box %>% mutate(feature = feature)
      if (make_box_and_forest) {
        bf_keep("left",        paste0("ized_vowel_", position_codes[[pos]]), version, feature, plot_ized_boxes(fig, ann_box, feature, subtitle))
        bf_keep("left_paired", paste0("ized_vowel_", position_codes[[pos]]), version, feature, plot_ized_paired(fig, ann_paired, feature, subtitle))
      }
    }
    
    # F1 and F2 in one figure for this position: F1 in the top row, F2 in the bottom row
    if (pos %in% ized_f1f2_positions) {
      figs <- setNames(lapply(ized_f1f2_features, function(f) ized_figure_data(ized_results, f, pos)), ized_f1f2_features)
      figs <- figs[!vapply(figs, is.null, logical(1))]
      if (length(figs) > 0) {
        tokens <- bind_rows(imap(figs, ~ mutate(.x$tokens, feature = .y))) %>% mutate(feature = factor(feature, levels = ized_f1f2_features))
        ann <- bind_rows(imap(figs, ~ mutate(bracket_data(.x$tokens, .x$p), feature = .y))) %>% mutate(feature = factor(feature, levels = ized_f1f2_features))
        ggsave(filename = file.path(fig_dir, paste0("ized_F1_F2_", position_codes[[pos]], suffix, ".pdf")),
               plot = plot_ized_f1f2(tokens, ann, subtitle), width = 12, height = 9, device = cairo_pdf)
      }
    }
  }
  bind_rows(audit)
}

# check: the p-value and label drawn in every box-plot panel against the p in the models' $pairs
check_ized_panels <- function(audit, ized_results) {
  panel_labels <- audit %>%
    left_join(all_pairs_of(ized_results) %>% select(key = set, feature = model, p_in_pairs = p.value), by = c("key", "feature")) %>%
    mutate(label_from_pairs = case_when(is.na(p_in_pairs) ~ "NA", p_in_pairs < .001 ~ "***", p_in_pairs < .01 ~ "**",
                                        p_in_pairs < .05 ~ "*", TRUE ~ "n.s."),
           agrees = label == label_from_pairs & isTRUE(all.equal(p, p_in_pairs))) %>%
    transmute(feature, panel = key, p_drawn = signif(p, 3), p_in_pairs = signif(p_in_pairs, 3), label_drawn = label, agrees) %>%
    as_tibble()
  cat("Panels whose label disagrees with the p in $pairs:", sum(!panel_labels$agrees), "of", nrow(panel_labels), "\n")
  panel_labels
}

## figures: other targets -------------------------------------------------------------------------------------------------
# one distribution plot per feature and position, from the data each model used (outliers removed; vowel /a/ only; F1 and F2 without w and j),
# showing the z-scored column as the consonant plots do
plot_other_distribution <- function(other_results, feature, pos, subtitle) {
  response <- plot_columns[[feature]]                                                # the z-scored column (see plot_columns, section 8)
  plot_df <- other_results[[paste0("other_", pos)]][[feature]]$data %>%
    transmute(Segment = factor(Consonant, levels = interval_orders[[feature]]), value = .data[[response]])
  
  ggplot(plot_df, aes(x = Segment, y = value, fill = Segment)) +
    distribution_layers +
    scale_fill_manual(values = interval_colors, guide = "none") +
    scale_x_discrete(labels = function(x) paste0("/", x, "/")) +
    scale_y_continuous(expand = expansion(mult = c(0.03, 0.05))) +
    {if (flip_plot) coord_flip(clip = "off")} +                  # first category at the bottom, as in the consonant plots
    labs(x = NULL, y = y_labels[[feature]], title = feature_titles[[feature]], subtitle = subtitle) +
    theme_minimal(base_size = 18, base_family = plot_font) +
    theme(panel.grid.major.x = element_blank(), panel.grid.major.y = if (flip_plot) element_blank() else element_line(),
          plot.title = element_text(hjust = 0.5, size = 24),
          plot.subtitle = element_text(hjust = 0.5, size = 18),
          plot.margin = margin(15, 15, 15, 15))
}

# saves every feature's plot for every position, and the features side by side in one figure per position as for the consonants in
# section 5: F1 and F2, then Residual H1*, CPP and SoE (the vowel note goes above the whole row)
other_grids <- list(other_F1_F2_grid         = c("F1", "F2"),
                    other_resH1_CPP_soe_grid = c("H1res", "CPP", "soe"))
write_other_figures <- function(other_results, version) {
  suffix <- version_suffix[[version]]
  pos_labels <- position_labels_by_version[[version]]
  for (pos in names(vowel_positions)) {
    pos_name <- position_codes[[pos]]
    subtitle <- paste(pos_labels[[pos_name]], vowel_note, sep = " | ")
    plots <- list()
    for (feature in model_specs$name) {
      plots[[feature]] <- plot_other_distribution(other_results, feature, pos, subtitle)
      bf_keep("left", paste0("other_vowel_", pos_name), version, feature, plots[[feature]])
      ggsave(filename = file.path(fig_dir, paste0("other_", feature, "_", pos_name, suffix, ".pdf")), plot = plots[[feature]],
             width = 8, height = 6, device = cairo_pdf)
    }
    for (grid_name in names(other_grids)) {
      grid_features <- other_grids[[grid_name]]
      featuregrid <- grid.arrange(
        grobs = lapply(plots[grid_features], function(p) p + labs(subtitle = NULL)),
        nrow = 1,
        top = grid::textGrob(subtitle, gp = grid::gpar(fontsize = 20, fontfamily = plot_font))
      )
      ggsave(filename = file.path(fig_dir, paste0(grid_name, "_", pos_name, suffix, ".pdf")), plot = featuregrid,
             width = 7 * length(grid_features), height = 6, device = cairo_pdf)       # 7 inches per plot
    }
    release(plots, featuregrid)
  }
  invisible(NULL)
}

## ---- 10. Run every vowel version ----------------------------------------------------------------------------------
# One pass per version in run_vowel_versions: load -> data sets -> models -> figures -> tables and forest plots. The finished version is kept in
# vowel_runs[[version]] (e.g. vowel_runs$thirds$ized_results$s_ized_prec$CPP$summary). With free_memory = TRUE the data and the fitted models
# of a finished version are released first (see slim_model above).
vowel_runs <- list()
for (version in run_vowel_versions) {
  cat("\n\n==================== Vowel version:", version, "====================\n")
  run <- list()
  
  # data sets (the full data are not needed once the sets are built)
  vowel_data <- load_vowel_data(version)
  sets <- build_vowel_sets(vowel_data)
  release(vowel_data)
  run$data_check <- map_dfr(c(sets$ized, sets$other), function(d) {            # what each data set holds (a Segment or vowel with no tokens drops out of its model)
    tibble(rows = nrow(d),
           tokens_per_segment = paste0(names(table(d$Segment)), " ", as.integer(table(d$Segment)), collapse = " | "),
           participants = n_distinct(d$participant), phrases = n_distinct(d$phrase))
  }, .id = "set")
  print(run$data_check, n = Inf)
  
  # tokens in each box of the other-target plots, before outliers are removed (a row per position; w and j merged into j/w; F1 and F2 then leave them out)
  print(bind_rows(sets$other, .id = "set") %>%
          count(set, Consonant) %>%
          pivot_wider(names_from = Consonant, values_from = n) %>%
          select(set, any_of(interval_orders$CPP)) %>%
          arrange(match(set, paste0("other_", names(position_codes)))))
  
  # models
  run$ized_results  <- fit_ized_models(sets$ized)
  run$other_results <- fit_other_models(sets$other)
  release(sets)
  
  # tidy tables of the models
  run$ized_pairs_table <- tidy_pairs_table(run$ized_results)
  print(run$ized_pairs_table, n = Inf)
  run$ized_failed <- failed_models_of(run$ized_results)
  print(run$ized_failed)
  
  run$other_effects_table <- other_effects_of(run$other_results)
  print(run$other_effects_table %>% transmute(set, outcome = model, term, NumDF, DenDF = round(DenDF, 1),
                                              F.value = round(`F value`, 2), p.value = signif(p.value, 3)), n = Inf)
  run$other_pairs_table <- tidy_pairs_table(run$other_results)
  cat("\nSignificant pairwise comparisons (p < .05); run$other_pairs_table has all of them:\n")
  print(run$other_pairs_table %>% filter(sig %in% c("*", "**", "***")), n = Inf)
  run$other_failed <- failed_models_of(run$other_results)
  print(run$other_failed)
  
  # figures
  run$ized_audit <- write_ized_figures(run$ized_results, version)
  run$panel_check <- check_ized_panels(run$ized_audit, run$ized_results)
  print(run$panel_check, n = Inf)
  write_other_figures(run$other_results, version)
  
  # LaTeX tables and forest plots of all pairwise comparisons
  run$comparison_pairs <- collect_vowel_pairs(run$ized_results, run$other_results)
  print(count(run$comparison_pairs, group, position, outcome), n = Inf)            # a check: how many comparisons each block holds (15, 10, 1 ...)
  run$latex <- write_pair_tables(run$comparison_pairs, table_units[names(table_units) != "consonant"], version)
  run$model_terms <- collect_vowel_terms(run$ized_results, run$other_results)                # the output of every model, for the model tables
  run$model_latex <- write_model_tables(run$model_terms, table_units[names(table_units) != "consonant"], version)
  run$forests <- write_forests(run$comparison_pairs, filter(figure_units, group != "consonant"), segment_orders, version)
  
  # keep the version; the fitted models and data copies go when free_memory is TRUE
  run$ized_results  <- map(run$ized_results,  ~ map(.x, slim_model))
  run$other_results <- map(run$other_results, ~ map(.x, slim_model))
  vowel_runs[[version]] <- run
  release(run, audit)
}

# The vowel models, to look at the same way as consonant_results (consonant_results$F1$summary): one list per vowel version, then the data
# set (the position, and for the -ized targets the pair), then the feature. Each model holds $summary (the lmer summary), $pairs (its
# pairwise comparisons, sorted by p), $pairs_emm (the same in emmeans order), $n_obs and, for the other targets, $anova (the overall tests).
# A model that failed holds $error instead. $model, $emmeans and $data are only there when free_memory is FALSE (section 1).
ized_results  <- map(vowel_runs, "ized_results")     # ized_results$full$t_ized_prec$F1$summary     (sets: t_ized / d_ized / s_ized + _prec / _fol)
other_results <- map(vowel_runs, "other_results")    # other_results$thirds$other_fol$CPP$summary   (sets: other_prec / other_fol)
vowel_pairs       <- map(vowel_runs, "comparison_pairs")   # every pairwise comparison of a version in one table: vowel_pairs$full
vowel_model_terms <- map(vowel_runs, "model_terms")        # the coefficients, random-effect variances and N of every model: vowel_model_terms$full
# ized_results$full$t_ized_prec$F1$summary                 # the model summary of one model
# other_results$full$other_prec$CPP$pairs                  # its 15 pairwise comparisons
# other_results$full$other_prec$CPP$anova                  # the overall tests of Segment and Vowel
# vowel_runs$full$other_results$other_prec$CPP$pairs       # the 15 comparisons of one model
# vowel_runs$thirds$comparison_pairs                       # every comparison of a version in one table
## ---- 11. box_and_forest: the distributions (left) next to the forest plot (right), feature by feature ----------------------------
# Nothing is redrawn: the half-violin / box plots of sections 5 and 9 and the forest plots of section 6 were kept as they were made
# (make_box_and_forest, at the top), and this section only arranges them. For every feature the distribution plot of the means is on the
# left and the forest plot of the estimated differences on the right. One figure per group: the consonants, the vowels next to the other
# targets (ħ ʕ h ʔ w j), and the vowels next to the -ized targets (t tˤ d dˤ s sˤ); each of the vowel groups for the preceding, the
# following vowels, in every vowel version run above (the thirds files end in _thirds).
# File names: <unit>_box_and_forest_<feature>[_thirds].pdf, e.g. consonant_box_and_forest_F1.pdf, ized_vowel_following_box_and_forest_CPP_thirds.pdf
box_forest_features        <- table_outcomes      # the features drawn, top to bottom (the forest plots have no f0 unless table_outcomes has it)
box_forest_per_feature     <- TRUE                # TRUE = one figure per feature (violin + forest); FALSE = one figure per group with every feature in it
box_forest_pairs_per_row   <- 2                   # how many violin + forest pairs sit next to each other in a row (1 = one feature per row)
box_forest_widths          <- c(1, 1.25)          # width of the violin plot : width of the forest plot within a pair
box_forest_pair_width      <- 16                  # inches for one pair (violin + forest)
box_forest_ized_style      <- "boxes"             # the left plot of the -ized groups: "boxes" = box plots of the tokens, "paired" = the lines between participants
box_forest_number_plots    <- TRUE                # TRUE = each plot is numbered "1)", "2)" (left to right) so the caption can refer to them
box_forest_show_title      <- FALSE               # TRUE = also a title above each figure (the group, and the position of the vowels)
box_forest_show            <- FALSE               # TRUE = each figure is also drawn in the plot window
# CAPTION: text under each figure. box_forest_caption is used for every figure; box_forest_captions overrides it for single figures, named by
# the file name without .pdf, e.g. box_forest_captions <- list(consonant_box_and_forest_F1 = "Figure 3. ...").  NULL / no entry = no caption.
box_forest_caption         <- NULL
box_forest_captions        <- list()
box_forest_caption_width   <- 160                 # characters per line before the caption wraps
box_forest_caption_size    <- 16                  # text size of the caption

# the left plot, adjusted so that it sits next to a forest plot: no legend (the categories are written on the axis), no feature title
tidy_left_plot <- function(p, group, feature) {
  p <- p + theme(legend.position = "none") +
    labs(title = unname(outcome_labels[feature]), subtitle = NULL) +       # the feature name above the distributions, as above the forest plot
    theme(plot.title = element_text(size = 20 * forest_text_scale, face = "bold", hjust = 0.5, family = plot_font),
          axis.text = element_text(size = 20 * forest_text_scale), axis.title = element_text(size = 20 * forest_text_scale),
          axis.text.x = element_text(size = 20 * forest_text_scale), axis.title.x = element_text(size = 20 * forest_text_scale, margin = margin(t = 10)),
          strip.text = element_text(size = 18 * forest_text_scale))
  if (group == "consonant") {          # the consonant plots (section 5) have no category labels (their legend names the consonants): write them on the axis
    p <- p + theme(axis.text.y = element_text(size = 20 * forest_text_scale, family = plot_font), axis.ticks.y = element_blank())
  }
  p
}

# the forest plot, adjusted the same way: the feature name is a real plot title (not the facet strip), with the same text style as the title
# of the left plot, so the two titles sit on one line
tidy_forest_plot <- function(p, feature) {
  p + labs(title = unname(outcome_labels[feature])) +
    theme(strip.text = element_blank(), strip.background = element_blank(),
          plot.title = element_text(size = 20 * forest_text_scale, face = "bold", hjust = 0.5, family = plot_font),
          legend.key.width = unit(1.5 * forest_text_scale, "cm"),          # shorter legend keys, so the legend fits under the narrower plot
          plot.margin = margin(10, 35, 10, 10))                  # some room before the next pair
}

# one figure from a list of features: violin | forest, violin | forest, ...
compose_box_forest <- function(pair_list, title, caption) {
  n_across <- min(box_forest_pairs_per_row, length(pair_list))
  cells <- list(); n_comparisons <- c()
  for (pr in pair_list) {
    cells <- c(cells, list(pr$left, pr$forest))
    n_comparisons <- c(n_comparisons, nrow(pr$forest$data))
  }
  while (length(cells) %% (2 * n_across) != 0) cells <- c(cells, list(patchwork::plot_spacer()))     # fills the last row
  
  # row heights (inches): the forest plots need about 0.4 inch per comparison (plus two rows for the header line)
  row_of_pair <- ceiling(seq_along(pair_list) / n_across)
  row_heights <- tapply(n_comparisons, row_of_pair, function(n) 2.8 + 0.4 * forest_text_scale * (max(n) + 2))
  
  fig <- patchwork::wrap_plots(cells, ncol = 2 * n_across, widths = rep(box_forest_widths, n_across), heights = as.numeric(row_heights)) +
    patchwork::plot_annotation(
      title = title,
      tag_levels = if (box_forest_number_plots) list(paste0(seq_len(2 * length(pair_list)), ")")),      # 1) 2) ... in reading order
      caption = if (!is.null(caption)) stringr::str_wrap(caption, box_forest_caption_width),
      theme = theme(plot.title = element_text(size = 26, face = "bold", hjust = 0.5, family = plot_font),
                    plot.caption = element_text(size = box_forest_caption_size, hjust = 0, family = plot_font, lineheight = 1.1,
                                                margin = margin(t = 14)))) &
    theme(plot.tag = element_text(size = 24, face = "bold", family = plot_font))      # the plot numbers (set on every plot)
  caption_lines <- if (is.null(caption)) 0 else length(strsplit(stringr::str_wrap(caption, box_forest_caption_width), "\n")[[1]])
  height <- sum(row_heights) + 1.6 + (if (is.null(title)) 0 else 0.9) + 0.35 * caption_lines
  list(plot = fig, width = box_forest_pair_width * n_across, height = height)
}

write_box_and_forest <- function(units, version = "full") {
  suffix <- version_suffix[[version]]
  pos_labels <- position_labels_by_version[[version]]
  for (k in seq_len(nrow(units))) {
    unit <- units[k, ]
    left_kind <- if (unit$group == "ized_vowel" && box_forest_ized_style == "paired") "left_paired" else "left"
    
    # the pairs that exist (a model that failed leaves its feature out)
    pairs <- list()
    for (f in box_forest_features) {
      key <- paste(unit$name, version, f, sep = "|")
      left <- bf_store[[left_kind]][[key]]; forest <- bf_store$forest[[key]]
      if (is.null(left) || is.null(forest)) next
      pairs[[f]] <- list(left = tidy_left_plot(left, unit$group, f), forest = tidy_forest_plot(forest, f))
    }
    if (length(pairs) == 0) next
    
    title <- if (!box_forest_show_title) NULL else
      paste0(forest_group_titles[[unit$group]], if (is.na(unit$position)) "" else paste0(" (", pos_labels[[unit$position]], ")"))
    figures <- if (box_forest_per_feature) lapply(pairs, list) else list(all = unname(pairs))      # a list of figures, each a list of pairs
    
    for (fig_label in names(figures)) {
      figure_name <- paste0(unit$name, "_box_and_forest", if (box_forest_per_feature) paste0("_", fig_label) else "", suffix)
      caption <- box_forest_captions[[figure_name]] %||% box_forest_caption
      composed <- compose_box_forest(figures[[fig_label]], title, caption)
      ggsave(filename = file.path(fig_dir, paste0(figure_name, ".pdf")), plot = composed$plot,
             width = composed$width, height = composed$height, device = cairo_pdf)
      if (box_forest_show) print(composed$plot)
    }
  }
  invisible(NULL)
}

if (make_box_and_forest) {
  write_box_and_forest(filter(figure_units, group == "consonant"), "full")                 # the consonants (one version)
  for (version in run_vowel_versions) {                                                     # the vowel groups, once per vowel version
    write_box_and_forest(filter(figure_units, group != "consonant"), version)
  }
  release(bf_store)
}