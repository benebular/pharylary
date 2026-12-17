# Data Cleaning for PharyLary
# Author: ben lang, blang@ucsd.edu
# ================================
#
# Layout
#   1. Libraries
#   2. Load the data
#   3. Clean the data ONCE   <- every relabelling and exclusion happens here; all later sections use this `data`
#                               (ends with a LaTeX table of the phrases per participant left after cleaning)
#   4. Select the target segments
#   5. Consonant targets: means, formant outliers, Delta-F, logs, z-scores, H1res   -> subset_mean
#   6. Vowel context: the vowels before / after each target, same measures          -> vowel_context_df
#   6b. Vowel thirds: the LAST third of each preceding vowel and the FIRST third of each following vowel,
#                    same measures                                                  -> vowel_third_df
#   7. Fricatives
#   8. Output
#   (free_memory, set after the libraries, controls whether big objects are removed once they are no longer needed)
#
# OUTPUTS: every file this script writes (<base_path> is the first volume in sync_paths that exists)
#   data files (.csv) in <base_path>/vs/output_preproc
#     pharylary_subset_mean_truncated.csv              the consonant targets (ħ ʕ h ʔ w j): one row per frame, with the token means, Delta-F normalised
#                                                      formants, logs, z-scores, outlier flags and H1res (read by the models script)
#     pharylary_vowel_context_subset_mean.csv          the vowels before and after each target (whole vowels): same measures, one block of rows per
#                                                      vowel interval x target pairing (context_id) (read by the models script, version "full")
#     pharylary_vowel_context_thirds_subset_mean.csv   the same vowels, but only the last third of each preceding vowel and the first third of each
#                                                      following vowel (read by the models script, version "thirds")
#     pharylary_vsequence_for_gamm.csv                 the V-sequence tier (CV, VCV and VC sequences), frame by frame, for the time-series GAMM
#     pharylary_vowel_ipa_check.csv                    check of the vowel labels: TextGrid label vs the vowel expected from the IPA, per phrase and position
#     pharylary_vowel_swap_key_from_ipa.csv            the IPA relabellings written as a swap key (phrase, from, to), with a conflict flag
#     pharylary_vowel_group_counts.csv                 per participant x vowel label: tokens, rows, distinct F1/F2 points, and whether the Mahalanobis
#                                                      outlier distance could be computed
#   LaTeX tables (.tex) in <base_path>/1A/tables
#     phrases_per_participant_table.tex                target words left per participant after cleaning, out of the group's intended total, with a percent
#     trials_per_segment_table.tex                     trials (participant x phrase) per target consonant and per vowel label
#     vowels_per_label_table.tex                       the vowels relabelled to /a i u/: unique phrases with each before (Preceding) and after (Following) a target
#     vowels_by_target_table.tex                       pivot: the targets down the side, /a/ /i/ /u/ across, each split into Preceding and Following (unique phrases)
#     vowel_trials_table.tex                           trials (participant x phrase) with each of /a i u/ next to a target
#     target_trials_table.tex                          trials (participant x phrase) for each target segment
#   figures (.pdf) in <base_path>/1A/figs
#     formant_outliers.pdf                             F1 by F2 scatter for each consonant, with the Mahalanobis outliers marked
#     formant_outliers_removed.pdf                     the same scatter after the outliers are removed

# ---------------------------------------------------------------------------
# 1. LIBRARY LOADING
# ---------------------------------------------------------------------------

# Core libraries
library(dplyr)          # (plyr is not loaded: it masks count(), mutate(), summarise() ... of dplyr and breaks this script)
library(purrr)
library(tidyr)
library(lme4)
library(lmerTest)
library(stringr)
library(tidyverse)
library(knitr)          # for the LaTeX table of phrases per participant (end of section 3)
library(kableExtra)

# Memory: large objects are removed as soon as nothing below needs them any more (release(...) calls through the script).
# Set to FALSE to keep every object, e.g. to inspect them on another computer; the outputs are the same either way.
# Never released: data, subset_int, subset_mean, vowel_links, target_tokens, ipa_table, phon_seq, ipa_key_consensus, vowel_context_df,
# vowel_third_df, vseq_data (and base_path) - the objects the checking scripts and later sections use.
free_memory <- TRUE
release <- function(...) {                       # release(a, b) removes a and b (if they exist) and gives the memory back
  if (!free_memory) return(invisible(NULL))
  objs <- vapply(as.list(substitute(list(...)))[-1], deparse, character(1))
  rm(list = intersect(objs, ls(envir = parent.frame())), envir = parent.frame())
  invisible(gc())
}

# ---------------------------------------------------------------------------
# 2. DATA LOADING AND PATHS
# ---------------------------------------------------------------------------

# Define data paths - check which volume is available
sync_paths <- c('D:/cryo/dissertation',
                '/Volumes/circe/alldata/dissertation',
                '/Volumes/cassandra/alldata/dissertation')

base_path <- sync_paths[dir.exists(sync_paths)][1]

# Path to preprocessed data (matches from VS analysis)
data_path <- file.path(base_path, 'vs/output_preproc/preproc_matchesformeans_v2.csv')
data <- as_tibble(read.csv(data_path))        # a tibble, so print(x, n = ...) works everywhere below
all_participants <- sort(unique(data$participant))    # everyone in the file, before any cleaning (the phrases-per-participant table lists all of them)
data$interval_raw <- data$interval       # the label exactly as it came in; kept for reference

# ---------------------------------------------------------------------------
# 3. CLEAN THE DATA ONCE
# ---------------------------------------------------------------------------
# Everything that relabels or removes rows happens in this section, in this order:
#   1 whitespace -> 2 manual label swaps -> 3 collapse length marks -> 4 excluded trials -> 5 "ignore" comments
# Every later section works from the `data` that comes out of here.

## 0. Target segments (used by the checks below and by the sections after this one)
consonant_targets <- c('ħ', 'ʕ', 'h', 'ʔ', 'w', 'j')                  # the consonant analysis (subset_int / subset_mean)
targets <- c(consonant_targets, 't', 'd', 's', 'tˤ', 'dˤ', 'sˤ')       # + the extra targets used for the vowel context

## 1. Stray whitespace in the label columns -------------------------------------------------------------
# A label like " h" (leading space) is a different string from "h", so it would be treated as a
# different segment. Leading/trailing spaces, tabs and non-breaking spaces are removed from `interval`
# and `Segment`. (The TextGrid itself is unchanged; this only cleans the data read into R.)
ws_labels <- data %>%
  filter(interval != str_trim(interval) | Segment != str_trim(Segment)) %>%
  distinct(participant, phrase, interval, Segment) %>%
  mutate(interval = paste0("[", interval, "]"), Segment = paste0("[", Segment, "]"))

data <- data %>% mutate(across(c(interval, Segment), str_trim))

cat("\n--- Labels cleaned ---\n")
cat("Trials with leading/trailing whitespace in interval or Segment:", nrow(ws_labels), "\n")
if (nrow(ws_labels) > 0) print(head(ws_labels, 30))

## 2. Label swaps: fix weird characters and mismarked labels -------------------------------------------
# One row per swap: every `interval` label equal to `from` becomes `to`, but only where the other columns
# match. Leave participant, phrase or tier as NA to mean "any".
#   participant : e.g. "SD0030"                 NA = every participant
#   phrase      : e.g. 72                        NA = every phrase
#   tier        : "phonetic", "word", ...        NA = every tier   (use "phonetic" for segment labels)
# Rows are applied top to bottom, so a later row sees the result of the earlier ones.
# Labels are compared after Unicode normalisation (NFC) and trimming, so a decomposed é matches é.
# Fill the table below, or point label_swap_key_path at a CSV with the same columns (save it as UTF-8;
# empty cells count as NA).
label_swap_key_path <- NULL      # e.g. file.path(base_path, 'vs/label_swap_key.csv')
label_swap_key <- tribble(
  ~participant, ~phrase, ~tier,      ~from, ~to,
  # NA,           NA,      "phonetic", "ʔ̞",   "ʔ",     # a weird variant of a symbol, wherever it occurs
  # "SD0035",     72,      "phonetic", " h",   "h",     # one participant's mismarked label in one phrase
)

if (!is.null(label_swap_key_path)) {
  label_swap_key <- read.csv(label_swap_key_path, fileEncoding = "UTF-8", na.strings = c("", "NA"),
                             stringsAsFactors = FALSE)
}
label_swap_key <- label_swap_key %>%
  transmute(participant = as.character(participant),
            phrase = as.integer(phrase),
            tier = as.character(tier),
            from = stringi::stri_trans_nfc(str_trim(as.character(from))),
            to   = stringi::stri_trans_nfc(str_trim(as.character(to))))
if (any(is.na(label_swap_key$from) | is.na(label_swap_key$to))) {
  stop("every row of label_swap_key needs both a from and a to label")
}

interval_nfc <- stringi::stri_trans_nfc(data$interval)       # computed once, compared against `from`
swap_log <- vector("list", nrow(label_swap_key))
for (i in seq_len(nrow(label_swap_key))) {
  k <- label_swap_key[i, ]
  hit <- interval_nfc == k$from &
    (is.na(k$participant) | data$participant == k$participant) &
    (is.na(k$phrase)      | data$phrase == k$phrase) &
    (is.na(k$tier)        | data$tier == k$tier)
  hit[is.na(hit)] <- FALSE
  data$interval[hit] <- k$to
  interval_nfc[hit] <- k$to
  swap_log[[i]] <- tibble(key_row = i, participant = k$participant, phrase = k$phrase, tier = k$tier,
                          from = k$from, to = k$to,
                          rows_changed = sum(hit), tokens_changed = n_distinct(data$token_id[hit]))
}

cat("\n--- Label swaps ---\n")
if (length(swap_log) == 0) {
  cat("No swaps listed.\n")
} else {
  swap_report <- bind_rows(swap_log)
  print(swap_report, n = Inf)
  if (any(swap_report$rows_changed == 0)) {
    cat("Swap rows that matched NOTHING (check from / participant / phrase / tier):",
        paste(swap_report$key_row[swap_report$rows_changed == 0], collapse = ", "), "\n")
  }
}

## 3. Collapse length marks and dental diacritics in the phonetic tier ---------------------------------
# So that hː, hˑ -> h    t̪ː -> t    sˤˑ -> sˤ    iː -> i ... and every later filter that compares labels
# (interval %in% targets, interval == Segment, the vowel context ...) catches all the variants.
# Only the PHONETIC tier is changed (word labels keep their marks). interval_raw still has the original label.
# To collapse more marks, add them inside the brackets (a combining mark must be written as \\uXXXX,
# e.g. \\u032A is the dental diacritic).
strip_marks <- "[ːˑ:\\u032A]"

is_phonetic <- !is.na(data$tier) & data$tier == "phonetic"
labels_u <- unique(data$interval[is_phonetic])
collapsed_u <- stringi::stri_trans_nfc(str_remove_all(labels_u, strip_marks))
collapsed_u[is.na(collapsed_u) | collapsed_u == ""] <- labels_u[is.na(collapsed_u) | collapsed_u == ""]  # never leave a label empty

before_collapse <- data$interval
data$interval[is_phonetic] <- collapsed_u[match(data$interval[is_phonetic], labels_u)]

cat("\n--- Label variants collapsed (phonetic tier) ---\n")
changed_labels <- tibble(before = before_collapse, after = data$interval) %>%
  filter(before != after) %>%
  count(before, after, sort = TRUE)
cat("Distinct labels changed:", nrow(changed_labels), "| rows affected:", sum(changed_labels$n), "\n")
print(head(changed_labels, 40))

# Labels that START like a target but are still not that target after collapsing: look here for other
# variants that should be merged too (add their mark to strip_marks, or use a swap row in step 2).
leftover_labels <- data %>%
  filter(tier == "phonetic") %>%
  count(interval_raw, interval) %>%
  filter(!interval %in% targets,
         str_detect(interval, paste0("^(", paste(targets, collapse = "|"), ")")))
cat("\nLabels that start with a target but are not one (check whether they should be merged):\n")
print(head(arrange(leftover_labels, desc(n)), 40))

## 4. Excluded trials: TextGrid labels need fixing -----------------------------------------------------
# Each row removes ONE participant's trial of ONE phrase (all tiers, all frames, every repetition of it).
# Add rows as you go through the report; `reason` is only a note for you.
# (Source: phonetic_intervals_by_phrase_segment_participant from the Python script.)

exclude_trials <- tribble(
  ~participant, ~phrase, ~reason,
  "SD0013",     130,     "interval ???, Segment t",
  "SD0018",     74,      "weird doubled character aːʔ",
  
)

# Broader exclusions, if you ever need them (leave empty otherwise):
exclude_participants <- character(0)   # e.g. c("SD0009")  -> ALL trials of that participant
exclude_phrases      <- numeric(0)     # e.g. c(130)       -> that phrase for EVERY participant

n_rows_before <- nrow(data)
trials_present <- distinct(data, participant, phrase)

# rows in exclude_trials that match nothing in the data (typo in the participant or phrase?)
exclude_unmatched <- exclude_trials %>% anti_join(trials_present, by = c("participant", "phrase"))

data <- data %>%
  anti_join(exclude_trials, by = c("participant", "phrase")) %>%
  filter(!participant %in% exclude_participants, !phrase %in% exclude_phrases)

cat("\n--- Excluded trials ---\n")
cat("Rows removed:", n_rows_before - nrow(data), "of", n_rows_before, "\n")
cat("Trials listed:", nrow(exclude_trials), "| found in the data:", nrow(exclude_trials) - nrow(exclude_unmatched), "\n")
if (nrow(exclude_unmatched) > 0) {
  cat("Listed but NOT found in the data (check participant / phrase):\n")
  print(exclude_unmatched)
}

## 5. Trials marked "ignore" in the comments ----------------------------------------------------------
# The comment belongs to the whole trial, so the whole trial is dropped here (it used to be dropped only from
# subset_int; now the vowel context and the fricatives work without it too).
ignore_rows <- grepl("ignore", data$comments, ignore.case = TRUE)
ignored_trials <- data %>% filter(ignore_rows) %>% distinct(participant, phrase, comments)
data <- data %>% filter(!ignore_rows)

cat("\n--- Trials marked 'ignore' ---\n")
cat("Rows removed:", sum(ignore_rows), "| trials:", nrow(ignored_trials), "\n")
print(ignored_trials, n = 50)

## 6. Check the cleaned data ---------------------------------------------------------------------------
n_distinct(data$participant)
table(data$participant)

cat("\n--- Phonetic-tier labels after cleaning (tokens per label) ---\n")
print(data %>% filter(tier == "phonetic") %>% distinct(token_id, interval) %>% count(interval, sort = TRUE), n = Inf)

# ---------------------------------------------------------------------------
# PHRASES PER PARTICIPANT AFTER CLEANING: the base count for every analysis
# ---------------------------------------------------------------------------
# One row per participant in the file (all_participants, so a participant with nothing left is still listed, with 0): how many different
# phrases (unique phrase numbers) they have left in `data` as it comes out of section 3 (whitespace, label swaps, length marks,
# excluded trials, "ignore" comments), out of the total for their group, e.g. 155/157.
# It counts every target in `data`, not only the ones analysed below. The groups are the sets of participants who were asked for the
# same number of phrases. Fill in who is in each group and each group's total. A participant who is in no group shows the count alone.
participant_groups <- list(
  group1 = c("Y0409", "Y0395", "Y0388", "Y0401", "Y0396", "SD0001"),
  group2 = c("SD0003", "SD0005", "SD0006", "SD0007", "SD0008", "SD0009", "SD0010", "SD0011", "SD0012", "SD0013", "SD0014", "SD0015"),
  group3 = c("SD0016", "SD0017", "SD0018", "SD0023", "SD0024", "SD0025", "SD0026", "SD0027", "SD0028", "SD0029", "SD0030", "SD0031",
             "SD0033", "SD0034", "SD0035", "SD0036", "SD0037", "SD0038", "SD0039")
)
group_totals <- c(group1 = 157, group2 = 162, group3 = 172)      # the total number of phrases of each group

in_groups <- unlist(participant_groups)
if (anyDuplicated(in_groups) > 0) stop("in more than one group: ", paste(unique(in_groups[duplicated(in_groups)]), collapse = ", "))

# The percentage is out of the group's INTENDED total (group_totals, set above from the design of the experiment), never out of anything counted
# in the data, so exclusions and one participant's own count do not change the denominator. 89/100 shows 89%. Only a participant with ALL of
# their phrases shows 100% (99.6% is shown as 99%, not rounded up to look complete). A participant in no group has no total and shows "--".
percent_digits <- 0                                                  # decimals shown in the percentage (0 = whole numbers)
format_percent <- function(phrases, total) {
  pct <- 100 * phrases / total
  scale <- 10^percent_digits
  shown <- if_else(phrases >= total, 100, floor(pct * scale + 0.5) / scale)                 # round half up
  shown <- if_else(phrases < total & shown >= 100, 100 - 1 / scale, shown)                  # never 100% unless complete
  if_else(is.na(total), "--", paste0(formatC(shown, format = "f", digits = percent_digits), "%"))
}

phrase_counts <- tibble(participant = all_participants) %>%
  left_join(data %>% group_by(participant) %>% summarise(phrases = n_distinct(phrase), .groups = "drop"), by = "participant") %>%
  mutate(phrases = coalesce(phrases, 0L)) %>%                                  # nothing left in `data` = 0 phrases
  left_join(tibble(group = names(participant_groups), participant = unname(participant_groups)) %>% unnest(participant),
            by = "participant") %>%
  mutate(total = unname(group_totals[group]),
         Phrases = if_else(is.na(total), as.character(phrases), paste0(phrases, "/", total)),
         Percent = format_percent(phrases, total))

# checks on the groups
cat("\n--- Phrases per participant (cleaned data) ---\n")
cat("Participants:", nrow(phrase_counts), "\n")
none_left <- phrase_counts$participant[phrase_counts$phrases == 0]
if (length(none_left) > 0) cat("No phrases left after cleaning (listed with 0):", paste(none_left, collapse = ", "), "\n")
unassigned <- phrase_counts$participant[is.na(phrase_counts$group)]
if (length(unassigned) > 0) cat("Not in any group (shown without a total):", paste(unassigned, collapse = ", "), "\n")
not_in_data <- setdiff(in_groups, phrase_counts$participant)
if (length(not_in_data) > 0) cat("Listed in participant_groups but not in the file (check the ids):", paste(not_in_data, collapse = ", "), "\n")
no_total <- unique(phrase_counts$group[!is.na(phrase_counts$group) & is.na(phrase_counts$total)])
if (length(no_total) > 0) cat("Groups with no total in group_totals:", paste(no_total, collapse = ", "), "\n")
too_many <- phrase_counts %>% filter(!is.na(total), phrases > total)
if (nrow(too_many) > 0) {
  cat("More phrases than their group total (check the group):\n")
  print(select(too_many, participant, group, phrases, total))
}
print(select(phrase_counts, participant, group, Phrases, Percent), n = Inf)

# the LaTeX table: Participant | Phrases | Percent triples side by side (n_blocks of them), filled down each block in alphabetical order,
# so that it fits on one page (with 3 blocks the table has 9 columns: use n_blocks <- 2 if that is too wide)
n_blocks <- 3
phrase_table_path <- file.path(base_path, '1A/tables/phrases_per_participant_table.tex')
dir.create(dirname(phrase_table_path), recursive = TRUE, showWarnings = FALSE)

sorted_counts <- arrange(phrase_counts, participant)
rows_per_block <- ceiling(nrow(sorted_counts) / n_blocks)
padding <- rep("", rows_per_block * n_blocks - nrow(sorted_counts))              # blank cells in the last block
participant_matrix <- matrix(c(sorted_counts$participant, padding), nrow = rows_per_block)    # one column per block, filled down
phrases_matrix     <- matrix(c(sorted_counts$Phrases, padding),     nrow = rows_per_block)
percent_matrix     <- matrix(c(sorted_counts$Percent, padding),     nrow = rows_per_block)
# interleave the columns: Participant 1, Phrases 1, Percent 1, Participant 2, Phrases 2, Percent 2, ...
phrase_matrix <- cbind(participant_matrix, phrases_matrix, percent_matrix)[, c(rbind(seq_len(n_blocks), n_blocks + seq_len(n_blocks), 2 * n_blocks + seq_len(n_blocks)))]

phrase_table_latex <- kable(phrase_matrix, format = "latex", booktabs = TRUE, linesep = "",
                            col.names = rep(c("Participant", "Target", "Percent"), n_blocks), align = rep("c", 3 * n_blocks),
                            caption = "Number of target words per participant after initial data transformation. Increases in total target words reflect additional target words added for later groups of participants as the experiment progressed and the carrier phrase was updated. Refer to Experiment 1: Stimuli for details.", label = "phrases_per_participant") %>%
  kable_styling(latex_options = "hold_position", font_size = 9)
cat(phrase_table_latex, file = phrase_table_path)
# phrase_table_latex          # type the name to print the LaTeX code

# ---------------------------------------------------------------------------
# 4. SELECT THE TARGET SEGMENTS
# ---------------------------------------------------------------------------
# Phonetic tier only: the glottis tier repeats some labels, so using it too would duplicate rows.
# A token is a target only where its interval label equals the stimulus Segment for that phrase;
# mismatches are reported below and left out.

target_rows <- data %>%
  filter(tier == "phonetic", interval %in% targets)

mismatched_data <- target_rows %>% filter(interval != Segment)
subset_vowel_targets <- target_rows %>% filter(interval == Segment)             # all targets (vowel context)
subset_int <- subset_vowel_targets %>% filter(interval %in% consonant_targets)  # consonant analysis

## Report summary of mismatches
cat("\n--- Mismatch Filter Summary ---\n")

if (nrow(mismatched_data) > 0) {
  # A. Unique interval units removed per participant
  interval_removal_summary <- mismatched_data %>%
    distinct(participant, phrase, interval) %>%
    group_by(participant, interval) %>%
    summarise(unique_intervals_removed = n(), .groups = "drop")
  
  cat("\n--- Unique Interval Units REMOVED per Participant ---\n")
  print(interval_removal_summary)
  
  # B. Unique intervals remaining
  interval_remaining_summary <- subset_vowel_targets %>%
    distinct(participant, phrase, interval) %>%
    group_by(participant, interval) %>%
    summarise(unique_intervals_remaining = n(), .groups = "drop")
  
  cat("\n--- Unique Interval Units REMAINING after filtering ---\n")
  cat("(Count of unique participant-phrase trials after filtering)\n")
  print(interval_remaining_summary)
  
  # C. Detailed mismatch breakdown
  mismatch_summary <- mismatched_data %>%
    distinct(participant, phrase, interval, Segment) %>%
    arrange(participant, phrase)
  
  cat("\n--- Detailed Breakdown: Mismatched Trial Units ---\n")
  print(mismatch_summary)
} else {
  cat("No mismatches found.\n")
}
release(target_rows, mismatched_data)             # nothing below uses them (subset_vowel_targets and subset_int stay)

# ---------------------------------------------------------------------------
# COMMENT ANALYSIS: VOWEL CONTEXT FLAGS
# ---------------------------------------------------------------------------
# Examine remaining comments for potential issues
# Flag comments containing "vowel" - these may indicate missing/added vowels

comment_summary <- unique(subset_int[, c("comments", "participant", "phrase")])
comment_summary$has_vowel <- grepl("vowel", comment_summary$comments, ignore.case = TRUE)

## Global summary
total_vowel <- sum(comment_summary$has_vowel)
total_no_vowel <- sum(!comment_summary$has_vowel)
total_rows <- nrow(comment_summary)
total_percent <- (total_vowel / total_rows) * 100

cat("--- Global Summary ---\n")
cat("Contains 'vowel':", total_vowel, "\n")
cat("Does not contain 'vowel':", total_no_vowel, "\n")
cat("Percentage containing 'vowel':", round(total_percent, 2), "%\n\n")

## Participant-level summary
participant_stats <- comment_summary %>%
  group_by(participant) %>%
  summarise(
    Vowel_Comments = sum(has_vowel),
    Total_Comments = n(),
    Percentage = round((sum(has_vowel) / n()) * 100, 2),
    .groups = "drop"
  )

cat("--- Participant Breakdown ---\n")
print(participant_stats)

# ---------------------------------------------------------------------------
# 5. CONSONANT TARGETS
# ---------------------------------------------------------------------------
# FEATURE MEANS CALCULATION
# ---------------------------------------------------------------------------
# Calculate mean values across multiple acoustic features
# List can be edited as needed

features <- c(
  "strF0",      # Fundamental frequency (F0)
  "H1H2c",      # Harmonicity-to-noise ratio, spectral slope
  "H1c",        # Harmonicity-to-noise ratio, absolute value
  "HNR05",      # Harmonic-to-noise ratio at 0.5 ms
  "CPP",        # Cepstral peak prominence (voice quality)
  "soe",        # Spectral occupancy index
  "Energy",     # Signal energy
  "sF1",        # Formant 1 (snack values)
  "sF2",        # Formant 2 (snack values)
  "sF3"         # Formant 3 (snack values)
)

subset_mean <- subset_int %>%
  group_by(participant, phrase, interval) %>%
  mutate(
    across(all_of(features), ~ mean(.x, na.rm = TRUE), .names = "{.col}_mean")
  ) %>%
  ungroup()

# ---------------------------------------------------------------------------
# FORMANT OUTLIER DETECTION (Mahalanobis Distance)
# ---------------------------------------------------------------------------
# Use Mahalanobis distance to identify formant outliers
# Larger distances indicate more unusual formant combinations
# Cutoff = 4 (smaller values = more outliers; paper uses 4)

### flagging formant outliers
### Calculate Mahalanobis distance for formants
# (This one function is used for the consonant targets here and again for the vowels in section 6.)
# Groups under 25 rows get NA. Rows with missing F1/F2 get NA instead of making the group fail, and a group
# whose F1/F2 covariance cannot be inverted (fewer than 3 distinct F1/F2 points, or all on one line) is
# skipped with a message. Every other group gets the same numbers as the plain calculation.

vmahalanobis = function (dat) {
  dat$zF1F2 <- NA_real_
  ok <- is.finite(dat$sF1_mean) & is.finite(dat$sF2_mean)
  if (sum(ok) < 25) return(dat)
  m <- cbind(dat$sF1_mean[ok], dat$sF2_mean[ok])
  S <- cov(m)
  if (qr(S)$rank < 2 || rcond(S) < 1e-12) {
    message("Mahalanobis skipped (singular covariance): ", dat$participant[1], " / ", dat$interval[1],
            " (", nrow(unique(m)), " distinct F1/F2 points)")
    return(dat)
  }
  dat$zF1F2[ok] <- mahalanobis(m, center = colMeans(m), cov = S)
  dat
}

# Distance larger than 6 is considered as outlier    #MG: smaller numbers = more outliers. The paper I linked to uses 4.
distance_cutoff = 6

# Perform Mahalanobis on dataset
subset_mean =  subset_mean %>%                 #MG: this was cut from a dataset called "tot_fin"
  group_by(participant,interval) %>%
  do(vmahalanobis(.)) %>%
  ungroup() %>%
  mutate(formant_outlier = NA)

# Visualize the formants with flagged values
# subset_mean %>%
#   filter(is.na(formant_outlier)) %>%
#   ggplot(aes(x = sF2_mean, y = sF1_mean, color = zF1F2 > distance_cutoff)) +       #MG: sF2 and sF1 = Snack values from VS
#   geom_point(size = 0.6) +
#   facet_wrap(.~interval)+
#   scale_y_reverse(limits = c(2000,0),position = "right") +
#   scale_x_reverse(limits = c(3500,0),position = "top")+
#   theme_bw()

# ---- Shared settings (edit once, used by both plots) ----
x_label       <- "F2 (Hz)"
y_label       <- "F1 (Hz)"
facet_size    <- 18          # facet title font size
axis_title_sz <- 18
axis_text_sz  <- 18
legend_title_sz <- 18
legend_text_sz  <- 18
point_size    <- 1.2

# ---- Plot 1: formants with flagged values ----
formant_outliers <- subset_mean %>%
  filter(is.na(formant_outlier)) %>%
  ggplot(aes(x = sF2_mean, y = sF1_mean, color = zF1F2 > distance_cutoff, shape = zF1F2 > distance_cutoff)) +
  geom_point(size = point_size) +
  facet_wrap(. ~ interval) +
  scale_y_reverse(limits = c(2000, 0), position = "right") +
  scale_x_reverse(limits = c(3500, 0), position = "top") +
  scale_color_manual(
    name   = "Flag",                          # <<< CHANGE legend title
    values = c("FALSE" = "#92c5de",                  # <<< CHANGE dot colors
               "TRUE"  = "#ca0020"),
    labels = c("FALSE" = "Retained",            # <<< CHANGE variable names
               "TRUE"  = "Outlier")
  ) +
  scale_shape_manual(
    name     = "Flag",                                    # same title and labels as the colour scale, so they share one legend
    values   = c("FALSE" = 16, "TRUE" = 4),               # <<< CHANGE shapes: 16 = filled circle, 4 = X
    labels   = c("FALSE" = "Retained", "TRUE" = "Outlier"),
    na.value = 16                                         # points with no distance stay circles
  ) +
  labs(x = x_label, y = y_label) +
  guides(color = guide_legend(override.aes = list(size = 3))) +  # bigger dots in legend
  theme_bw() +
  theme(
    strip.text      = element_text(size = facet_size, face = "bold"),  # facet titles
    axis.title      = element_text(size = axis_title_sz),
    axis.text       = element_text(size = axis_text_sz),
    legend.title    = element_text(size = legend_title_sz),
    legend.text     = element_text(size = legend_text_sz)
  )

ggsave(filename = file.path(base_path, '1A/figs/', paste0('formant_outliers', ".pdf")), plot = formant_outliers, width = 16, height = 11,
       device = cairo_pdf)
release(formant_outliers)                         # saved above; the plot holds a copy of subset_mean

# Tag flagged values
subset_mean <- subset_mean %>%
  mutate(formant_outlier = if_else(!is.na(zF1F2) & zF1F2 > distance_cutoff, "outlier", NA_character_))

# how many tokens the Mahalanobis step removed: per facet (interval) and overall
by_interval <- subset_mean %>%
  group_by(participant, phrase, interval = as.character(interval)) %>%
  summarise(evaluated = any(!is.na(zF1F2)), removed = any(formant_outlier %in% "outlier"), .groups = "drop") %>%
  group_by(interval) %>%
  summarise(tokens = n(), evaluated = sum(evaluated), removed = sum(removed), .groups = "drop")
outlier_summary <- bind_rows(by_interval, summarise(by_interval, interval = "ALL", across(c(tokens, evaluated, removed), sum))) %>%
  mutate(not_evaluated = tokens - evaluated,
         pct_removed = round(100 * removed / tokens, 1),
         pct_of_evaluated = round(100 * removed / evaluated, 1)) %>%
  select(interval, tokens, evaluated, not_evaluated, removed, pct_removed, pct_of_evaluated)
print(outlier_summary, n = Inf)

# Visualize the vowel formant after exclusion
# subset_mean %>%
#   filter(is.na(formant_outlier)) %>%
#   ggplot(aes(x = sF2_mean, y = sF1_mean)) +
#   geom_point(size = 0.6) +
#   #geom_text()+
#   facet_wrap(.~interval)+
#   #geom_density_2d() +
#   #  scale_color_manual(values=c('#a6611a','#dfc27d','#018571'))+
#   scale_y_reverse(limits = c(2000,0),position = "right") +
#   scale_x_reverse(limits = c(3500,0),position = "top")+
#   theme_bw()

# ---- Plot 2: vowel formants after exclusion ----
formant_outliers_removed <- subset_mean %>%
  filter(is.na(formant_outlier)) %>%
  ggplot(aes(x = sF2_mean, y = sF1_mean, color = interval)) +   # <<< color by a variable (see note below)
  geom_point(size = point_size, color='#92c5de') +
  facet_wrap(. ~ interval) +
  scale_y_reverse(limits = c(2000, 0), position = "right") +
  scale_x_reverse(limits = c(3500, 0), position = "top") +
  # scale_color_manual(
  #   name   = "Interval",                             # <<< CHANGE legend title
  #   values = c('#4dac26')      # <<< CHANGE dot colors (one per level)
  #   # labels = c("old_name1" = "New name 1",         # <<< optional: rename levels
  #   #            "old_name2" = "New name 2")
  # ) +
  labs(x = x_label, y = y_label) +
  guides(color = guide_legend(override.aes = list(size = 3))) +
  theme_bw() +
  theme(
    strip.text      = element_text(size = facet_size, face = "bold"),
    axis.title      = element_text(size = axis_title_sz),
    axis.text       = element_text(size = axis_text_sz),
    legend.title    = element_text(size = legend_title_sz),
    legend.text     = element_text(size = legend_text_sz)
  )

ggsave(filename = file.path(base_path, '1A/figs/', paste0('formant_outliers_removed', ".pdf")), plot = formant_outliers_removed, width = 16, height = 11,
       device = cairo_pdf)
release(formant_outliers_removed)


# ---------------------------------------------------------------------------
# FORMANT NORMALIZATION (Delta-F Method)
# ---------------------------------------------------------------------------
# Normalize formants using the Delta-F method (Johnson 2020)
# Divides each formant by a participant-specific average scaled by its F0 frequency
# (vectorised: the same numbers as the per-row mean() it replaces, without rowwise())

subset_mean <- subset_mean %>%
  mutate(
    # Compute scaling factor: weighted mean of normalized formants
    DF = (sF1_mean/0.5 + sF2_mean/1.5 + sF3_mean/2.5) / 3,
    # Normalize each formant by DF
    F1n_mean = sF1_mean/DF,
    F2n_mean = sF2_mean/DF,
    F3n_mean = sF3_mean/DF
  )

# ---------------------------------------------------------------------------
# DISTRIBUTION CHECKS
# ---------------------------------------------------------------------------
# Plot histograms for key acoustic features to check distribution
features_to_plot <- c(
  "H1c_mean", "H1H2c_mean", "HNR05_mean", 
  "strF0_mean", "CPP_mean", "Energy_mean", "soe_mean"
)

plots <- map(features_to_plot, function(feat) {
  ggplot(subset_mean %>% filter(is.finite(.data[[feat]])),
         aes(x = .data[[feat]])) +
    geom_histogram(aes(y = after_stat(density)),
                   bins = 30, colour = "black", fill = "white") +
    geom_density(alpha = 0.2, fill = "#FF6666") +
    labs(
      title = paste("Histogram of", feat),
      x = feat,
      y = "Density"
    ) +
    theme_minimal()
})

names(plots) <- features_to_plot
walk(plots, print)
release(plots)                                    # each plot holds a copy of subset_mean; they are only displayed, not saved

# ---------------------------------------------------------------------------
# LOG TRANSFORMATION
# ---------------------------------------------------------------------------
# Log transform positively-skewed features (soe, Energy, CPP)
# Only apply to positive, finite values

cols_to_log <- c("soe_mean", "Energy_mean", "CPP_mean")
feats <- intersect(cols_to_log, names(subset_mean))

subset_mean <- subset_mean %>%
  group_by(participant) %>%
  mutate(
    across(
      all_of(feats),
      ~ {
        v <- suppressWarnings(as.numeric(.x))
        # Log only positive, finite values
        out <- ifelse(is.finite(v) & v > 0, log(v), NA_real_)
        out
      },
      .names = "{.col}_log"
    )
  )

# Plot log-transformed distributions
plot_features_log <- c("CPP_mean_log", "Energy_mean_log", "soe_mean_log")
plots_log <- map(plot_features_log, function(feat) {
  ggplot(subset_mean %>% filter(is.finite(.data[[feat]])),
         aes(x = .data[[feat]])) +
    geom_histogram(aes(y = after_stat(density)),
                   bins = 30, colour = "black", fill = "white") +
    geom_density(alpha = 0.2, fill = "#FF6666") +
    labs(
      title = paste("Histogram of", feat),
      x = feat,
      y = "Density"
    ) +
    theme_minimal()
})

names(plots_log) <- plot_features_log
walk(plots_log, print)
release(plots_log)

# ---------------------------------------------------------------------------
# Z-SCORING
# ---------------------------------------------------------------------------
# Z-score normalizes features per participant
# Flag outliers beyond ±3 standard deviations

cols_to_z <- c("strF0_mean", "H1H2c_mean", "CPP_mean_log", 
               "Energy_mean_log", "soe_mean_log")
thresh <- 3

subset_mean <- subset_mean %>%
  group_by(participant) %>%
  mutate(
    across(all_of(cols_to_z), ~{
      m <- mean(.x, na.rm = TRUE)
      s <- sd(.x, na.rm = TRUE)
      # Z-score with safety check for sd = 0 or NA
      if (is.finite(s) && s > 0) (.x - m) / s else NA_real_
    }, .names = "{.col}_z")
  ) %>%
  ungroup() %>%
  mutate(
    across(
      ends_with("z"),
      ~ if_else(is.finite(.x) & abs(.x) > thresh, "outlier", "OK"),
      .names = "{.col}_outlier"
    )
  )

# ---------------------------------------------------------------------------
# DATA QUALITY DIAGNOSIS
# ---------------------------------------------------------------------------
cat("--- Non-finite Value Diagnosis ---\n")
cat("H1c_mean non-finite:", sum(!is.finite(subset_mean$H1c_mean)), "\n")
cat("Energy_mean_log NA:", sum(is.na(subset_mean$Energy_mean_log_z)), "\n")
cat("Energy_mean_log non-finite:", sum(!is.finite(subset_mean$Energy_mean_log_z)), "\n")
cat("Energy_mean_log <= 0:", sum(subset_mean$Energy_mean_log_z <= 0, na.rm = TRUE), "\n")

# ---------------------------------------------------------------------------
# MODEL FITTING: H1res CALCULATION
# ---------------------------------------------------------------------------
# Calculate residualized H1c (H1res) to control for Energy and strF0 effects
# Model: H1c ~ Energy + strF0, with random effects for Energy by participant

## Prepare model frame (exclude non-finite and outlier values)
H1c_mod_dat <- subset_mean %>%
  filter(
    is.finite(H1c_mean),
    is.finite(Energy_mean_log),
    !is.na(strF0_mean_z_outlier),
    formant_outlier != "outlier" | is.na(formant_outlier)
  )

## Fit mixed-effects model
mod <- lmer(H1c_mean ~ Energy_mean_log + strF0_mean + 
              (Energy_mean_log | participant), 
            data = H1c_mod_dat)

## Extract coefficient for Energy_mean_log
sm <- summary(mod)
H1res_estimate <- coef(sm)["Energy_mean_log", "Estimate"]

cat("\nH1res regression coefficient (Energy_mean_log):", H1res_estimate, "\n")
release(H1c_mod_dat)                              # a filtered copy of subset_mean; the model (mod) and the coefficient stay

## Calculate H1res per observation
subset_mean <- subset_mean %>%
  mutate(
    H1res_mean = if_else(
      is.finite(H1c_mean) & is.finite(Energy_mean_log),
      H1c_mean - H1res_estimate * Energy_mean_log,
      NA_real_
    )
  )

# Check non-finite values
cat("\nNon-finite H1res_mean:", sum(!is.finite(subset_mean$H1res_mean)), "\n")

# Z-score H1res (same procedure as other features)
cols_to_z_h1res <- c("H1res_mean")
thresh <- 3

subset_mean <- subset_mean %>%
  group_by(participant) %>%
  mutate(
    across(all_of(cols_to_z_h1res), ~{
      m <- mean(.x, na.rm = TRUE)
      s <- sd(.x, na.rm = TRUE)
      if (is.finite(s) && s > 0) (.x - m) / s else NA_real_
    }, .names = "{.col}_z")
  ) %>%
  ungroup() %>%
  mutate(
    across(
      ends_with("z"),
      ~ if_else(is.finite(.x) & abs(.x) > thresh, "outlier", "OK"),
      .names = "{.col}_outlier"
    )
  )

# ---------------------------------------------------------------------------
# 6. VOWEL CONTEXT: THE VOWELS BEFORE AND AFTER EACH TARGET SEGMENT
# ---------------------------------------------------------------------------
# Builds vowel_context_df: one row per frame of each vowel interval next to a target token, with the same
# measures as subset_mean (means, Mahalanobis, Delta-F, logs, z-scores, H1res). All of them are computed from
# the vowel rows themselves; nothing is taken from the consonant measurements (not even the H1res coefficient).
# vowel_position says whether the vowel PRECEDES or FOLLOWS the target token in the target_* columns.
# (This replaces the older sequence-based "vowel context extraction", which only labelled the target rows.)

## 0. Settings ---------------------------------------------------------------
# TRUE : the vowel must be the IMMEDIATELY neighbouring phonetic interval; a pause (empty interval)
#        between target and vowel means that vowel is not used.
# FALSE: use the nearest labelled vowel even across a pause.
require_adjacent <- TRUE

# IPA-based labels: the expected vowel next to each target is read from the stimulus transcription (the IPA
# column) and becomes the vowel's label, whatever it was labelled in the TextGrid.
# Priority: manual swap key below > IPA > the label in the TextGrid.  FALSE turns the IPA option off.
use_ipa_vowel_key <- TRUE

vowel_chars <- "aeiouyæɑɔəɛɪʊʌɤɯɜɒ"                             # vowel symbols (vowel test and IPA lookup)
vowel_pattern <- paste0("^[", vowel_chars, "\\sː:]+$")           # a label made only of vowel symbols
vowel_strip <- "[ːˑ:\\u035C\\u0361]"                             # removed from vowel labels: length marks and tie bars
# (iː -> i, a͡ʊ -> aʊ)

# Swap key: relabel vowel tokens in particular phrases so they fall into the same bins.
# One row per swap: in phrase `phrase`, every vowel labelled `from` is relabelled `to`.
# Labels may be written with or without length marks / tie bars. Applied to preceding and following vowels alike.
# Fill the table below, or point vowel_swap_key_path at a CSV with the columns phrase, from, to.
vowel_swap_key_path <- NULL      # e.g. file.path(base_path, 'vs/vowel_swap_key.csv')
vowel_swap_key <- tribble(
  ~phrase, ~from, ~to,
  82,      "ə",   "a",
  121,    "e",   "a",
  122,     "e",   "a",
  123,     "e",   "a",
)

if (!is.null(vowel_swap_key_path)) {
  vowel_swap_key <- read.csv(vowel_swap_key_path, fileEncoding = "UTF-8", stringsAsFactors = FALSE)
}
vowel_swap_key <- vowel_swap_key %>%
  transmute(phrase = as.integer(phrase),
            from = str_remove_all(stringi::stri_trans_nfc(str_trim(as.character(from))), vowel_strip),
            to   = str_remove_all(stringi::stri_trans_nfc(str_trim(as.character(to))), vowel_strip))
dup_keys <- vowel_swap_key %>% count(phrase, from) %>% filter(n > 1)
if (nrow(dup_keys) > 0) {
  print(dup_keys)
  stop("vowel_swap_key has more than one row for the same phrase + from label")
}

## 1. Target tokens: one row per token (an interval in one file) ------------------------------------
# subset_vowel_targets (section 4) already holds the full target set, cleaned the same way as subset_int.
target_tokens <- subset_vowel_targets %>%
  distinct(participant, phrase, stem, token_id, interval, interval_idx)

cat("\n--- Target tokens (full target set) ---\n")
print(count(target_tokens, interval, sort = TRUE), n = Inf)
cat("Tokens in subset_int that are missing from the full set (should be 0):",
    length(setdiff(unique(subset_int$token_id), target_tokens$token_id)), "\n")
release(subset_vowel_targets)                     # target_tokens has what is needed from it

## 2. Order of the labelled intervals in each file's phonetic tier -------------------------------------
# interval_idx is the interval's position in its tier, so a jump of more than 1 means an empty
# interval (pause) sits in between.
phon_seq <- data %>%
  filter(tier == "phonetic") %>%
  distinct(stem, interval_idx, token_id, interval) %>%
  arrange(stem, interval_idx) %>%
  group_by(stem) %>%
  mutate(prev_token_id = lag(token_id), prev_label = lag(interval), prev_idx = lag(interval_idx),
         next_token_id = lead(token_id), next_label = lead(interval), next_idx = lead(interval_idx)) %>%
  # which occurrence of its label each token is within its file (1st h, 2nd h, ...) and how many there are
  group_by(stem, interval) %>%
  mutate(label_occ = row_number(), n_same = n()) %>%
  ungroup()

## 2b. Expected neighbouring vowels from the IPA transcription -----------------------------------------
# For every phrase: find each occurrence of the target Segment in the IPA string and read the vowel
# directly before it and directly after it (skipping consonant modifiers such as ː ˤ after the consonant).
# A vowel unit = a vowel symbol, optionally a tie-bar diphthong (a͡ɪ), plus length marks / diacritics.
# (The \\u escapes are written with a double backslash on purpose, so the regex engine reads them.)
ipa_V <- paste0("[", vowel_chars, "]")
ipa_marks <- "[ːˑ:\\u0300-\\u0360\\u0362-\\u036F]*"
ipa_vowel_unit <- paste0(ipa_V, "(?:\\u0361", ipa_V, ")?", ipa_marks)
ipa_cons_mods <- "[ːˑ:ˤʰʷʲˠ\\u0300-\\u0360\\u0362-\\u036F]*"

ipa_table <- data %>%
  distinct(phrase, IPA, Segment) %>%
  mutate(IPA = stringi::stri_trans_nfc(as.character(IPA)),
         Segment = stringi::stri_trans_nfc(as.character(Segment)))
if (anyDuplicated(ipa_table$phrase) > 0) stop("more than one IPA / Segment per phrase in data")

# one row per phrase x occurrence of the target in IPA x position, with the vowel found there (NA = no vowel)
ipa_key_long <- ipa_table %>%
  filter(!is.na(IPA), !is.na(Segment), IPA != "", Segment != "") %>%
  mutate(loc = stringi::stri_locate_all_fixed(IPA, Segment),
         start = map(loc, ~ .x[, "start"]),
         end = map(loc, ~ .x[, "end"])) %>%
  select(-loc) %>%
  unnest(c(start, end)) %>%
  filter(!is.na(start)) %>%
  # s, t, d are different symbols from sˤ, tˤ, dˤ: unless the target itself ends in ˤ, skip the places where
  # it is followed by ˤ (otherwise the s in sˤ would be counted as an s)
  filter(str_detect(Segment, "ˤ$") | str_sub(IPA, end + 1, end + 1) != "ˤ") %>%
  group_by(phrase) %>%
  mutate(occurrence = row_number()) %>%
  ungroup() %>%
  mutate(preceding = str_match(str_sub(IPA, 1, start - 1), paste0("(", ipa_vowel_unit, ")$"))[, 2],
         following = str_match(str_sub(IPA, end + 1), paste0("^", ipa_cons_mods, "(", ipa_vowel_unit, ")"))[, 2]) %>%
  pivot_longer(c(preceding, following), names_to = "vowel_position", values_to = "ipa_label") %>%
  mutate(ipa_label = str_remove_all(ipa_label, vowel_strip))

# per phrase x position: how many occurrences in IPA, and the vowel if ALL occurrences agree
ipa_key_consensus <- ipa_key_long %>%
  group_by(phrase, vowel_position) %>%
  summarise(n_ipa_occ = n_distinct(occurrence),
            ipa_label_consensus = if (n_distinct(ipa_label) == 1) first(ipa_label) else NA_character_,
            .groups = "drop")

## 3. Neighbours of each target token (long format: one row per target x position) ----------------------
nb_all <- target_tokens %>%
  left_join(phon_seq %>% select(token_id, prev_token_id, prev_label, prev_idx,
                                next_token_id, next_label, next_idx, label_occ, n_same),
            by = "token_id")

nb_long <- bind_rows(
  nb_all %>% transmute(phrase, target_token_id = token_id, target_interval = interval,
                       target_interval_idx = interval_idx,
                       target_label_occ = label_occ, target_n_same = n_same,
                       vowel_position = "preceding",
                       vowel_token_id = prev_token_id, vowel_label = prev_label, vowel_idx = prev_idx),
  nb_all %>% transmute(phrase, target_token_id = token_id, target_interval = interval,
                       target_interval_idx = interval_idx,
                       target_label_occ = label_occ, target_n_same = n_same,
                       vowel_position = "following",
                       vowel_token_id = next_token_id, vowel_label = next_label, vowel_idx = next_idx)
) %>%
  mutate(
    vowel_label_clean = str_trim(str_remove_all(vowel_label, "[\t\n\r]")),
    is_vowel = !is.na(vowel_label_clean) & str_detect(vowel_label_clean, vowel_pattern),
    adjacent = !is.na(vowel_idx) & abs(vowel_idx - target_interval_idx) == 1,
    # label with length marks / tie bars removed
    vowel_label_collapsed = str_remove_all(stringi::stri_trans_nfc(vowel_label_clean), vowel_strip)
  ) %>%
  # the manual swap key (matched on phrase + the label above)
  left_join(vowel_swap_key, by = c("phrase", "vowel_label_collapsed" = "from")) %>%
  rename(manual_to = to) %>%
  # expected vowel from IPA: the k-th occurrence of the target in IPA when the TextGrid and IPA have the
  # same number of occurrences; otherwise only if every IPA occurrence gives the same vowel
  left_join(ipa_key_long %>% select(phrase, occurrence, vowel_position, ipa_label_k = ipa_label),
            by = c("phrase", "target_label_occ" = "occurrence", "vowel_position")) %>%
  left_join(ipa_key_consensus, by = c("phrase", "vowel_position")) %>%
  mutate(
    ipa_status = case_when(
      is.na(n_ipa_occ) ~ "target not found in IPA",
      target_n_same == n_ipa_occ & !is.na(ipa_label_k) ~ "k-th occurrence",
      target_n_same == n_ipa_occ ~ "no vowel there in IPA",
      !is.na(ipa_label_consensus) ~ "counts differ, IPA occurrences agree",
      TRUE ~ "ambiguous (counts differ, IPA occurrences disagree)"),
    ipa_label = case_when(
      ipa_status == "k-th occurrence" ~ ipa_label_k,
      ipa_status == "counts differ, IPA occurrences agree" ~ ipa_label_consensus,
      TRUE ~ NA_character_),
    vowel_label_source = case_when(
      !is.na(manual_to) ~ "manual swap key",
      use_ipa_vowel_key & !is.na(ipa_label) ~ "IPA",
      TRUE ~ "TextGrid label"),
    vowel_label_final = str_remove_all(
      case_when(!is.na(manual_to) ~ manual_to,
                use_ipa_vowel_key & !is.na(ipa_label) ~ ipa_label,
                TRUE ~ vowel_label_collapsed),
      vowel_strip)                                      # no tie bars / length marks in the final label
  ) %>%
  select(-manual_to, -ipa_label_k, -ipa_label_consensus, -n_ipa_occ)
release(nb_all, ipa_key_long)                     # nb_long (and ipa_key_consensus) are built from them

## 4. Keep the vowels ---------------------------------------------------------------------------------
vowel_links <- nb_long %>%
  filter(is_vowel, nchar(vowel_label_final) > 0, adjacent | !require_adjacent)

## 4b. Extra vowels to drop (NOT RUN: kept so you can go back to it) ----------------------------------
# The vowels in this block are currently RELABELLED instead, by vowel_swap_key (section 6, "0. Settings"; phrases 82, 121, 122, 123).
# To drop them instead: comment out those swap rows, then remove the leading "# " from every line of this block.
# # Vowels that are in the TextGrid but that the IPA does not account for, and that you want left out of the
# # vowel analysis. One row per drop: a vowel next to a target whose TextGrid label is `from` is removed.
# # Leave participant or phrase as NA for "any". Only vowels the IPA gives no label (vowel_label_source ==
# # "TextGrid label") are dropped: a vowel that the IPA or a swap row relabelled is kept.
# vowel_drop_key <- tribble(
#   ~participant, ~phrase, ~from,
#   "SD0036",           82,      "ə",       # extra vowels in the TextGrid, not in the IPA
#   "SD0015",           121,      "ə",
#   "SD0005",           122,      "ə",
#   "SD0005",           123,      "e",
#   "SD0038",           123,      "e",
#   "Y0395",            116,      "u",
# )

# vowel_drop_key <- vowel_drop_key %>%
#   mutate(participant = as.character(participant),
#          phrase = as.integer(phrase),
#          from = str_remove_all(stringi::stri_trans_nfc(str_trim(as.character(from))), vowel_strip))

# link_participant <- target_tokens$participant[match(vowel_links$target_token_id, target_tokens$token_id)]
# drop_link <- rep(FALSE, nrow(vowel_links))
# drop_hits <- integer(nrow(vowel_drop_key))
# for (i in seq_len(nrow(vowel_drop_key))) {
#   k <- vowel_drop_key[i, ]
#   hit <- vowel_links$vowel_label_source == "TextGrid label" &
#     vowel_links$vowel_label_collapsed == k$from &
#     (is.na(k$participant) | link_participant == k$participant) &
#     (is.na(k$phrase) | vowel_links$phrase == k$phrase)
#   drop_hits[i] <- sum(hit)
#   drop_link <- drop_link | hit
# }
# dropped_vowel_links <- vowel_links[drop_link, ]     # kept so you can look at what was removed
# vowel_links <- vowel_links[!drop_link, ]

# cat("\n--- Extra vowels dropped ---\n")
# cat("Vowel links dropped:", nrow(dropped_vowel_links), "| unique vowel tokens:", n_distinct(dropped_vowel_links$vowel_token_id), "\n")
# print(vowel_drop_key %>% mutate(links_dropped = drop_hits), n = Inf)     # 0 = that row matched nothing

cat("\n--- Vowel context: neighbour check ---\n")
cat("Target tokens:", nrow(target_tokens), "\n")
cat("Neighbours that exist (label present):", sum(!is.na(nb_long$vowel_label_clean)), "\n")
cat("Neighbours that are vowels:", sum(nb_long$is_vowel), "\n")
cat("Vowels dropped because a pause sits between them and the target:",
    if (require_adjacent) sum(nb_long$is_vowel & !nb_long$adjacent) else 0, "\n")
cat("Kept vowel links:\n")
print(table(vowel_links$vowel_position))
cat("Vowel tokens used (a vowel between two targets is used twice, once per role):",
    n_distinct(vowel_links$vowel_token_id), "unique,", nrow(vowel_links), "links\n")

# Label standardisation: what was swapped or taken from IPA
cat("\n--- Vowel label standardisation (kept links) ---\n")
cat("Relabelled by the manual swap key:",
    sum(vowel_links$vowel_label_source == "manual swap key" & vowel_links$vowel_label_final != vowel_links$vowel_label_collapsed), "\n")
cat("Relabelled by the IPA transcription:",
    sum(vowel_links$vowel_label_source == "IPA" & vowel_links$vowel_label_final != vowel_links$vowel_label_collapsed), "\n")
cat("\nHow the IPA lookup went for the kept links:\n")
print(vowel_links %>% count(ipa_status, sort = TRUE), n = Inf)
cat("\nLabel changes (TextGrid label -> final label):\n")
print(vowel_links %>%
        filter(vowel_label_final != vowel_label_collapsed) %>%
        count(vowel_label_clean, vowel_label_final, vowel_label_source, sort = TRUE), n = 40)
unused_key <- vowel_swap_key %>%
  anti_join(nb_long %>% filter(is_vowel) %>% distinct(phrase, vowel_label_collapsed),
            by = c("phrase", "from" = "vowel_label_collapsed"))
if (nrow(unused_key) > 0) {
  cat("Swap-key rows that matched NO neighbouring vowel (check the phrase number and label):\n")
  print(unused_key, n = Inf)
}

# Files to double-check the IPA option against:
#  1) the full comparison, one row per phrase x position x TextGrid label x IPA label
ipa_check <- vowel_links %>%
  left_join(ipa_table %>% select(phrase, IPA, Segment), by = "phrase") %>%
  count(phrase, IPA, Segment, vowel_position, vowel_label_collapsed, ipa_label, ipa_status,
        vowel_label_source, vowel_label_final, name = "n_pairings") %>%
  arrange(ipa_status, phrase)
write.csv(ipa_check, file.path(base_path, 'vs/output_preproc/pharylary_vowel_ipa_check.csv'),
          row.names = FALSE)
#  2) the same relabelling written as a swap key (phrase, from, to) that vowel_swap_key_path can read.
#     conflict = TRUE where the same TextGrid label would need two different 'to' values in one phrase
#     (a key cannot express that; resolve those by hand).
ipa_swap_key <- vowel_links %>%
  filter(vowel_label_source == "IPA", vowel_label_final != vowel_label_collapsed) %>%
  count(phrase, from = vowel_label_collapsed, to = vowel_label_final, name = "n_pairings") %>%
  group_by(phrase, from) %>%
  mutate(conflict = n_distinct(to) > 1) %>%
  ungroup() %>%
  arrange(phrase, from)
write.csv(ipa_swap_key, file.path(base_path, 'vs/output_preproc/pharylary_vowel_swap_key_from_ipa.csv'),
          row.names = FALSE)
cat("IPA-derived relabellings:", nrow(ipa_swap_key), "phrase x label rows, of which",
    sum(ipa_swap_key$conflict), "conflicting. Written to pharylary_vowel_ipa_check.csv and pharylary_vowel_swap_key_from_ipa.csv\n")

# Neighbouring labels rejected as 'not a vowel': look here for vowel symbols missing from vowel_chars
# (diphthongs with a tie bar, other IPA vowels, diacritics ...)
cat("\nMost common neighbour labels REJECTED as non-vowels (check for missing vowel symbols):\n")
print(head(nb_long %>%
             filter(!is.na(vowel_label_clean), !is_vowel) %>%
             count(vowel_label_clean, sort = TRUE), 30))
release(nb_long)                                  # last check above; vowel_links, target_tokens, ipa_table, phon_seq stay

## 5. The vowel rows for each (target interval, position) ---------------------------------------------
# One block of rows per vowel interval x the target it precedes/follows. context_id names that
# pairing. Everything below is measured across each block's own rows.
vowel_frames <- data %>%
  filter(token_id %in% vowel_links$vowel_token_id)

# interval = the STANDARDISED vowel label (length marks / tie bars removed, swap key and IPA applied); every
# grouping below uses it. interval_original keeps the label exactly as it came in (before any cleaning).
vowel_context_df <- vowel_links %>%
  select(token_id = vowel_token_id, vowel_position, vowel_label_final, vowel_label_source,
         ipa_label, ipa_status, target_token_id, target_interval, target_interval_idx) %>%
  inner_join(vowel_frames, by = "token_id", relationship = "many-to-many") %>%
  mutate(context_id = paste(target_token_id, vowel_position, sep = "|"),
         interval_original = interval_raw,
         interval = vowel_label_final) %>%
  select(-vowel_label_final) %>%
  relocate(interval_original, vowel_label_source, ipa_label, ipa_status, vowel_position, target_interval,
           target_interval_idx, target_token_id, context_id, .after = interval)
release(vowel_frames)                             # copied into vowel_context_df

## 6. Same processing as the consonant targets (mirrors section 5) -----------------------------------------
# The steps below are ONE function, so that the whole vowels (here) and the vowel thirds (section 6b) go through exactly the same
# processing. `frames` = one row per frame of each vowel interval x target pairing (context_id). The function returns
#   $data = the rows with every measure added, $h1res_data / $model / $estimate = the data, model and coefficient of the H1res step.
transform_vowel_frames <- function(frames, label = "Vowel") {
  
  ## 6a. Feature means, across the rows of each vowel interval (context_id)
  d <- frames %>%
    group_by(context_id) %>%
    mutate(across(all_of(features), ~ mean(.x, na.rm = TRUE), .names = "{.col}_mean")) %>%
    ungroup()
  
  ## 6b. Formant outliers (Mahalanobis, same function and cutoff), grouped by participant and vowel label.
  # Each vowel interval repeats ONE mean on every frame, so a participant with fewer than 3 intervals of a
  # vowel has too few distinct F1/F2 points: those groups are skipped (zF1F2 = NA) and reported.
  d <- d %>%
    group_by(participant, interval) %>%
    do(vmahalanobis(.)) %>%
    ungroup() %>%
    mutate(formant_outlier = if_else(!is.na(zF1F2) & zF1F2 > distance_cutoff, "outlier", NA_character_))
  
  ## 6c. Delta-F normalisation
  d <- d %>%
    mutate(
      DF = (sF1_mean/0.5 + sF2_mean/1.5 + sF3_mean/2.5) / 3,
      F1n_mean = sF1_mean/DF,
      F2n_mean = sF2_mean/DF,
      F3n_mean = sF3_mean/DF
    )
  
  ## 6d. Log transformation (same columns as the consonants: `feats`)
  d <- d %>%
    mutate(
      across(
        all_of(feats),
        ~ {
          v <- suppressWarnings(as.numeric(.x))
          ifelse(is.finite(v) & v > 0, log(v), NA_real_)
        },
        .names = "{.col}_log"
      )
    )
  
  ## 6e. Z-scoring per participant (across that participant's vowel rows) and outlier flags
  d <- d %>%
    group_by(participant) %>%
    mutate(
      across(all_of(cols_to_z), ~{
        m <- mean(.x, na.rm = TRUE)
        s <- sd(.x, na.rm = TRUE)
        if (is.finite(s) && s > 0) (.x - m) / s else NA_real_
      }, .names = "{.col}_z")
    ) %>%
    ungroup() %>%
    mutate(
      across(
        ends_with("z"),
        ~ if_else(is.finite(.x) & abs(.x) > thresh, "outlier", "OK"),
        .names = "{.col}_outlier"
      )
    )
  
  ## 6f. H1res: the same model as for the consonant targets, but FITTED ON THESE VOWEL ROWS
  h1res_data <- d %>%
    filter(
      is.finite(H1c_mean),
      is.finite(Energy_mean_log),
      !is.na(strF0_mean_z_outlier),
      formant_outlier != "outlier" | is.na(formant_outlier)
    )
  
  h1res_model <- lmer(H1c_mean ~ Energy_mean_log + strF0_mean +
                        (Energy_mean_log | participant),
                      data = h1res_data)
  
  h1res_estimate <- coef(summary(h1res_model))["Energy_mean_log", "Estimate"]
  cat("\n", label, " H1res regression coefficient (Energy_mean_log): ", h1res_estimate, "\n", sep = "")
  
  d <- d %>%
    mutate(
      H1res_mean = if_else(
        is.finite(H1c_mean) & is.finite(Energy_mean_log),
        H1c_mean - h1res_estimate * Energy_mean_log,
        NA_real_
      )
    ) %>%
    group_by(participant) %>%
    mutate(
      across(all_of(cols_to_z_h1res), ~{
        m <- mean(.x, na.rm = TRUE)
        s <- sd(.x, na.rm = TRUE)
        if (is.finite(s) && s > 0) (.x - m) / s else NA_real_
      }, .names = "{.col}_z")
    ) %>%
    ungroup() %>%
    mutate(
      across(
        ends_with("z"),
        ~ if_else(is.finite(.x) & abs(.x) > thresh, "outlier", "OK"),
        .names = "{.col}_outlier"
      )
    )
  
  list(data = d, h1res_data = h1res_data, model = h1res_model, estimate = h1res_estimate)
}

vowel_frames_raw <- vowel_context_df                       # the frames as they are before any measure is added (section 6b uses them too)
vowel_result <- transform_vowel_frames(vowel_frames_raw, "Vowel")
vowel_context_df     <- vowel_result$data
H1c_mod_dat_vowel    <- vowel_result$h1res_data            # (the names these objects had before the steps became a function)
mod_vowel            <- vowel_result$model
H1res_estimate_vowel <- vowel_result$estimate
release(H1c_mod_dat_vowel, vowel_result)          # the H1res model data (a copy of the vowel rows); mod_vowel and the coefficient stay

## 7. Summary: how many vowels were preserved, and what the Mahalanobis step had to work with --------------
cat("\n--- Vowel context dataframe ---\n")
cat("Rows (frames):", nrow(vowel_context_df), "\n")
cat("Vowel intervals x target pairings (context_id):", n_distinct(vowel_context_df$context_id), "\n")
cat("Rows by position:\n")
print(table(vowel_context_df$vowel_position))
# A vowel between two targets forms two pairings with identical rows. Its means are the same in both,
# but it counts twice in the per-participant z-scores, the Mahalanobis fit and the H1res model.
shared <- vowel_context_df %>% distinct(token_id, context_id) %>% count(token_id) %>% filter(n > 1)
cat("Vowel tokens that appear in more than one pairing:", nrow(shared), "\n")

# unique vowel tokens per vowel label
vowel_token_counts <- vowel_context_df %>%
  group_by(interval) %>%
  summarise(unique_vowel_tokens = n_distinct(token_id),   # a vowel interval in one file
            pairings = n_distinct(context_id),             # vowel interval x target it precedes/follows
            participants = n_distinct(participant),
            frames = n(), .groups = "drop") %>%
  arrange(desc(unique_vowel_tokens))
cat("\n--- Unique vowel tokens preserved, by vowel label ---\n")
print(vowel_token_counts, n = Inf)
cat("Total unique vowel tokens:", n_distinct(vowel_context_df$token_id),
    "| total pairings:", n_distinct(vowel_context_df$context_id), "\n")

# Mahalanobis groups (participant x label), vowels vs the consonant targets.
# distinct_f1f2 = number of different (F1, F2) points in the group. Every frame of an interval carries the
# same mean, so this is the number of intervals that actually inform the covariance (at least 3, and not on
# one line, for the distance to be computable).
mahal_groups <- bind_rows(
  vowels  = select(vowel_context_df, participant, interval, token_id, sF1_mean, sF2_mean, zF1F2),
  targets = select(subset_mean,      participant, interval, token_id, sF1_mean, sF2_mean, zF1F2),
  .id = "set") %>%
  group_by(set, participant, interval) %>%
  summarise(tokens = n_distinct(token_id),
            rows = n(),
            distinct_f1f2 = { ok <- is.finite(sF1_mean) & is.finite(sF2_mean)
            nrow(unique(cbind(sF1_mean[ok], sF2_mean[ok]))) },
            computed = any(!is.na(zF1F2)),
            .groups = "drop")

cat("\n--- Mahalanobis groups (participant x label): vowels vs consonant targets ---\n")
print(mahal_groups %>%
        group_by(set) %>%
        summarise(groups = n(),
                  n_computed = sum(computed),
                  n_skipped = sum(!computed),
                  median_tokens = median(tokens),
                  median_distinct_f1f2 = median(distinct_f1f2),
                  min_distinct_f1f2 = min(distinct_f1f2), .groups = "drop"))

vowel_groups <- mahal_groups %>% filter(set == "vowels") %>% select(-set)
cat("\nVowel groups WITHOUT a Mahalanobis value (fewest distinct F1/F2 points first):\n")
print(vowel_groups %>% filter(!computed) %>% arrange(distinct_f1f2, rows), n = 40)
cat("Share of vowel rows without zF1F2:", round(mean(is.na(vowel_context_df$zF1F2)), 3), "\n")

write.csv(vowel_groups,
          file.path(base_path, 'vs/output_preproc/pharylary_vowel_group_counts.csv'),
          row.names = FALSE)

# Trials per vowel: the vowel half of the table of trials per target segment (the table itself is built in section 8).
# A trial = one participant x phrase. Counted from the rows as they are saved below, i.e. after every transformation above.
# The outlier columns only FLAG rows (they stay in the CSV, and the models drop flagged rows feature by feature), so by default every
# trial in the saved data is counted. TRUE leaves out trials flagged as an outlier in ANY feature (the formants or any z-score).
exclude_flagged_trials <- FALSE
vowel_rows <- NULL      # the vowel labels to list, in this order (e.g. c("a", "i", "u")); NULL = every label in vowel_context_df, most trials first

vowel_trials <- ungroup(vowel_context_df)
if (exclude_flagged_trials) vowel_trials <- filter(vowel_trials, !if_any(ends_with("_outlier"), ~ .x %in% "outlier"))
vowel_trial_counts <- vowel_trials %>%
  group_by(segment = interval) %>%
  summarise(trials = n_distinct(paste(participant, phrase)), .groups = "drop") %>%
  arrange(desc(trials))
if (!is.null(vowel_rows)) vowel_trial_counts <- tibble(segment = vowel_rows) %>% left_join(vowel_trial_counts, by = "segment")

# FOUR SMALL TABLES of the vowels and the targets, all from the data as it stands here: after the relabelling (swap key, IPA, length marks) and
# before any filtering for the models (the outlier flags are only flags; no vowel is dropped except the labels that are not a / i / u).
# Two kinds of count: "unique phrases" = how many different stimulus words (phrase numbers) there are, however many participants said them;
# "trials" = participant x phrase, as in the segment table in section 8.
#   vowels_per_label_table.tex   rows /a i u/:  unique phrases with that vowel before the target (Preceding) and after it (Following)
#   vowels_by_target_table.tex   rows = the targets, columns = /a i u/ each split into Preceding and Following (unique phrases)
#   vowel_trials_table.tex       rows /a i u/:  trials with that vowel next to a target
#   target_trials_table.tex      rows = the targets: trials with that target
# Every vowel label is reduced to a / i / u with the same key as the models script (length marks ignored); any other vowel (e, the diphthongs ...)
# is left out of these tables and counted in the message below.
vowel_key <- c("ɑ" = "a", "a" = "a", "æ" = "a", "i" = "i", "ɪ" = "i", "u" = "u", "ʊ" = "u")
vowel_levels <- c("a", "i", "u")
table_dir_cleaning <- file.path(base_path, '1A/tables')
dir.create(table_dir_cleaning, recursive = TRUE, showWarnings = FALSE)

vowel_units <- vowel_trials %>%                          # one row per participant x phrase x target x side the vowel is on
  distinct(participant, phrase, target = target_interval, vowel_position, vowel_label = interval) %>%
  mutate(vowel = factor(unname(vowel_key[str_remove_all(vowel_label, "[ːˑ:]")]), levels = vowel_levels))
cat("\nVowel rows left out of the a / i / u tables (not a, i or u after relabelling):\n")
print(vowel_units %>% filter(is.na(vowel)) %>% count(vowel_label, sort = TRUE), n = Inf)
vowel_units <- filter(vowel_units, !is.na(vowel))

# 1. unique phrases per vowel, before and after the target
vowel_phrase_counts <- vowel_units %>%
  group_by(Vowel = vowel) %>%
  summarise(Preceding = n_distinct(phrase[vowel_position == "preceding"]),
            Following = n_distinct(phrase[vowel_position == "following"]), .groups = "drop") %>%
  complete(Vowel = factor(vowel_levels, levels = vowel_levels), fill = list(Preceding = 0L, Following = 0L)) %>%
  mutate(Vowel = paste0("/", Vowel, "/"))
cat("\n--- Unique phrases per vowel ---\n"); print(vowel_phrase_counts)
vowel_phrase_table_latex <- vowel_phrase_counts %>%
  kable(format = "latex", booktabs = TRUE, align = "lcc", linesep = "",
        caption = "Total number of possible vowels in preceding and following positions. Labels are phonemic and contain both short and long vowels of MSA.", label = "vowels_per_label") %>%
  kable_styling(latex_options = "hold_position", font_size = 9)
cat(vowel_phrase_table_latex, file = file.path(table_dir_cleaning, "vowels_per_label_table.tex"))

# 2. the same, for every target: the vowel on top (split into Preceding and Following), the targets down the side
vowel_by_target <- vowel_units %>%
  group_by(Target = factor(target, levels = targets), vowel, vowel_position) %>%
  summarise(n = n_distinct(phrase), .groups = "drop") %>%
  complete(Target, vowel, vowel_position = c("preceding", "following"), fill = list(n = 0L)) %>%
  mutate(column = paste(vowel, vowel_position, sep = "_")) %>%
  select(Target, column, n) %>%
  pivot_wider(names_from = column, values_from = n) %>%
  select(Target, all_of(as.vector(rbind(paste0(vowel_levels, "_preceding"), paste0(vowel_levels, "_following"))))) %>%
  filter(rowSums(across(-Target)) > 0) %>%              # a target that has no vowel next to it at all is not listed
  mutate(Target = as.character(Target))
cat("\n--- Unique phrases per target and vowel ---\n"); print(vowel_by_target, n = Inf)
vowel_by_target_latex <- vowel_by_target %>%
  kable(format = "latex", booktabs = TRUE, align = "lcccccc", linesep = "",
        col.names = c("Target", rep(c("Preceding", "Following"), length(vowel_levels))),
        caption = "Number of vowels preceding and following a target segment. Labels are phonemic and contain both short and long vowels of MSA.", label = "vowels_by_target") %>%
  add_header_above(c(" " = 1, setNames(rep(2, length(vowel_levels)), paste0("/", vowel_levels, "/")))) %>%
  kable_styling(latex_options = "hold_position", font_size = 9)
cat(vowel_by_target_latex, file = file.path(table_dir_cleaning, "vowels_by_target_table.tex"))

# 3. trials per vowel (a trial = one participant x phrase; a trial with the vowel on both sides of a target counts once)
vowel_trial_table <- vowel_units %>%
  group_by(Vowel = vowel) %>%
  summarise(Trials = n_distinct(paste(participant, phrase)), .groups = "drop") %>%
  complete(Vowel = factor(vowel_levels, levels = vowel_levels), fill = list(Trials = 0L)) %>%
  mutate(Vowel = paste0("/", Vowel, "/"))
cat("\n--- Trials per vowel ---\n"); print(vowel_trial_table)
vowel_trial_latex <- vowel_trial_table %>%
  kable(format = "latex", booktabs = TRUE, align = "lc", linesep = "",
        caption = "Total number of tokens per adjacent vowel included in LME models.", label = "vowel_trials") %>%
  kable_styling(latex_options = "hold_position", font_size = 9)
cat(vowel_trial_latex, file = file.path(table_dir_cleaning, "vowel_trials_table.tex"))

# 4. trials per target (from target_tokens, the target set of section 4: after cleaning and the mismatch filter)
target_trial_table <- target_tokens %>%
  group_by(Target = factor(interval, levels = targets)) %>%
  summarise(Trials = n_distinct(paste(participant, phrase)), .groups = "drop") %>%
  complete(Target, fill = list(Trials = 0L)) %>%
  mutate(Target = as.character(Target))
cat("\n--- Trials per target ---\n"); print(target_trial_table, n = Inf)
target_trial_latex <- target_trial_table %>%
  kable(format = "latex", booktabs = TRUE, align = "lc", linesep = "",
        caption = "Total number of tokens per target segment included in LME models.", label = "target_trials") %>%
  kable_styling(latex_options = "hold_position", font_size = 9)
cat(target_trial_latex, file = file.path(table_dir_cleaning, "target_trials_table.tex"))
release(vowel_trials, vowel_units)

# Write results to CSV
vowel_output_path <- file.path(base_path, 'vs/output_preproc/pharylary_vowel_context_subset_mean.csv')
write.csv(vowel_context_df, vowel_output_path, row.names = FALSE)
cat("Vowel context output written to:", vowel_output_path, "\n")

# ---------------------------------------------------------------------------
# 6b. VOWEL THIRDS: THE END OF EACH PRECEDING VOWEL AND THE START OF EACH FOLLOWING VOWEL
# ---------------------------------------------------------------------------
# To look at coarticulation more directly than the mean of the whole vowel does, this keeps only
#   the LAST third of the vowel that PRECEDES a target (the part next to the target), and
#   the FIRST third of the vowel that FOLLOWS a target (the part next to the target),
# and runs those frames through exactly the same processing as the whole vowels (transform_vowel_frames, section 6):
# feature means, Mahalanobis formant outliers, Delta-F, logs, z-scores and H1res (its model is refitted on the third rows).
# Same vowel links, labels, swaps and IPA relabelling as vowel_context_df; the only difference is which frames are averaged.
# Output: vowel_third_df and pharylary_vowel_context_thirds_subset_mean.csv, which the models script reads like the whole-vowel file.

## Settings ---------------------------------------------------------------------
third_fraction   <- 1/3     # the share of the vowel kept: 1/3 = a third; 1/2 would give the half next to the target
min_third_frames <- 1       # a vowel interval with fewer frames than this in its third is left out (1 = only empty thirds are dropped)

## 1. Pick the frames ------------------------------------------------------------
# t_prop is each frame's position in its vowel interval, 0 (first frame) to 100 (last frame), set in the Python step.
# It is NA for an interval with a single frame, which has no thirds, so that interval is left out.
if (!"t_prop" %in% names(vowel_frames_raw)) stop("t_prop is not in the data: the vowel thirds need it (it comes from the Python step)")
tol <- 1e-9
vowel_third_frames <- vowel_frames_raw %>%
  filter(case_when(vowel_position == "preceding" ~ t_prop >= 100 * (1 - third_fraction) - tol,     # the last third
                   vowel_position == "following" ~ t_prop <= 100 * third_fraction + tol,           # the first third
                   TRUE ~ FALSE)) %>%
  group_by(context_id) %>%
  mutate(third = if_else(vowel_position == "preceding", "last third", "first third"),
         n_frames_third = n()) %>%
  ungroup() %>%
  filter(n_frames_third >= min_third_frames)

## 2. Report what the thirds keep -------------------------------------------------
all_contexts   <- distinct(vowel_frames_raw, context_id, vowel_position)
third_contexts <- distinct(vowel_third_frames, context_id, vowel_position)
cat("\n--- Vowel thirds: frames kept ---\n")
cat("Vowel intervals x target pairings (context_id): whole vowels", nrow(all_contexts), "| with a third", nrow(third_contexts),
    "| left out", nrow(all_contexts) - nrow(third_contexts), "\n")
print(full_join(count(all_contexts, vowel_position, name = "whole_vowels"),
                count(third_contexts, vowel_position, name = "with_third"), by = "vowel_position"))
third_sizes <- distinct(vowel_third_frames, context_id, n_frames_third)$n_frames_third
cat("Frames per third (min / median / max):", min(third_sizes), "/", median(third_sizes), "/", max(third_sizes), "\n")
cat("Thirds with fewer than 5 frames:", sum(third_sizes < 5), "\n")
dropped_third_contexts <- all_contexts %>% anti_join(third_contexts, by = "context_id")     # kept so you can look at what was left out

## 3. The same processing as the whole vowels ---------------------------------------------------
vowel_third_result <- transform_vowel_frames(vowel_third_frames, "Vowel-third")
vowel_third_df <- vowel_third_result$data

cat("\n--- Vowel thirds dataframe ---\n")
cat("Rows (frames):", nrow(vowel_third_df), "\n")
cat("Vowel intervals x target pairings (context_id):", n_distinct(vowel_third_df$context_id), "\n")
cat("Rows by position:\n")
print(table(vowel_third_df$vowel_position))
cat("Share of third rows without zF1F2 (whole vowels:", round(mean(is.na(vowel_context_df$zF1F2)), 3), "):",
    round(mean(is.na(vowel_third_df$zF1F2)), 3), "\n")
print(vowel_third_df %>%
        group_by(interval) %>%
        summarise(unique_vowel_tokens = n_distinct(token_id), pairings = n_distinct(context_id),
                  participants = n_distinct(participant), frames = n(), .groups = "drop") %>%
        arrange(desc(unique_vowel_tokens)), n = Inf)

## 4. Write ---------------------------------------------------------------------------------------
vowel_third_output_path <- file.path(base_path, 'vs/output_preproc/pharylary_vowel_context_thirds_subset_mean.csv')
write.csv(vowel_third_df, vowel_third_output_path, row.names = FALSE)
cat("Vowel thirds output written to:", vowel_third_output_path, "\n")
release(vowel_frames_raw, vowel_third_frames, vowel_third_result)     # the frames before and after the third selection, and the H1res model data

# ---------------------------------------------------------------------------
# 7. FRICATIVES
# ---------------------------------------------------------------------------
# FRICATIVE DATA EXTRACTION
# ---------------------------------------------------------------------------
# Extract data for fricative analysis (phonetic tier only, like the targets above)

subset_fric_data <- data %>%
  filter(tier == "phonetic",
         interval %in% c('ħ', 'ʕ', 'h', 's', 'sˤ', 'ð', 'ʁ', 'ðˤ'))

# ---------------------------------------------------------------------------
# FRICATIVE FEATURE MEANS CALCULATION
# ---------------------------------------------------------------------------
subset_mean_fric <- subset_fric_data %>%
  group_by(participant, phrase, interval) %>%
  mutate(duration_mean = mean(duration, na.rm = TRUE)) %>%
  mutate(cog_mean = mean(cog, na.rm = TRUE)) %>%
  mutate(peak_mean = mean(peak, na.rm = TRUE)) %>%
  mutate(peakamp_mean = mean(peakamp, na.rm = TRUE)) %>%
  mutate(midbandpeak_mean = mean(midbandpeak, na.rm = TRUE)) %>%
  mutate(minbandmin_mean = mean(minbandmin, na.rm = TRUE)) %>%
  mutate(spectralvar_mean = mean(spectral.var, na.rm = TRUE)) %>%
  mutate(skew_mean = mean(skew, na.rm = TRUE)) %>%
  mutate(kurtosis_mean = mean(kurtosis, na.rm = TRUE)) %>%
  mutate(degsibilance_mean = mean(degsibilance, na.rm = TRUE)) %>%
  ungroup()
release(subset_fric_data)

# ---------------------------------------------------------------------------
# 8. OUTPUT
# ---------------------------------------------------------------------------

# Trials per target segment, consonants and vowels in one table. A trial = one participant x phrase, counted from subset_mean as it is
# saved below (after every transformation above), with the same exclude_flagged_trials setting as the vowels (section 6).
consonant_trials <- ungroup(subset_mean)
if (exclude_flagged_trials) consonant_trials <- filter(consonant_trials, !if_any(ends_with("_outlier"), ~ .x %in% "outlier"))
consonant_trial_counts <- consonant_trials %>%
  group_by(segment = interval) %>%
  summarise(trials = n_distinct(paste(participant, phrase)), .groups = "drop")
release(consonant_trials)

trial_counts <- bind_rows(
  tibble(group = "Consonants", segment = consonant_targets) %>% left_join(consonant_trial_counts, by = "segment"),
  mutate(vowel_trial_counts, group = "Vowels")) %>%
  mutate(trials = coalesce(trials, 0L))                    # a listed segment with no trials shows 0
cat("\n--- Trials per target segment (across participants) ---\n")
print(trial_counts, n = Inf)

trial_table_path <- file.path(base_path, '1A/tables/trials_per_segment_table.tex')
dir.create(dirname(trial_table_path), recursive = TRUE, showWarnings = FALSE)
group_sizes <- table(factor(trial_counts$group, levels = unique(trial_counts$group)))
trial_table_latex <- trial_counts %>%
  select(Segment = segment, Trials = trials) %>%
  kable(format = "latex", booktabs = TRUE, align = "lr", linesep = "",
        caption = "Number of trials per target segment across participants.", label = "trials_per_segment") %>%
  kable_styling(latex_options = "hold_position", font_size = 9) %>%
  pack_rows(index = setNames(as.integer(group_sizes), names(group_sizes)))
cat(trial_table_latex, file = trial_table_path)
# trial_table_latex          # type the name to print the LaTeX code

# Write results to CSV
output_path <- file.path(base_path, 'vs/output_preproc/pharylary_subset_mean_truncated.csv')
write.csv(subset_mean, output_path, row.names = FALSE)

cat("\n--- Pipeline Complete ---\n")
cat("Output written to:", output_path, "\n")

# ---------------------------------------------------------------------------
# 9. V-SEQUENCE TIER (for the time-series GAMM)
# ---------------------------------------------------------------------------
# PASTE AT THE VERY END of the preprocessing script (after section 8).
# Uses the same cleaned `data` as everything else, so whitespace trimming, label swaps, excluded trials and
# "ignore" comments are already applied. `data` is not modified after section 3, so nothing above changes.
# Writes its own CSV; subset_mean and the main output are untouched.
# Relies on objects defined earlier in the script: features, cols_to_z, thresh, distance_cutoff, vmahalanobis.
#
# Two kinds of derived columns end up in the file:
#   *_mean, DF, F1n_mean ... : interval-level, one value per event repeated on every frame (same names as subset_mean)
#   no _mean suffix (strF0_z, CPP_log, F1n, H1res ...) : the frame's own value. Use THESE in the time-series GAMM.

vseq_labels <- c("ħ-V", "h-V", "ʔ-V", "ʕ-V", "son-V",           # CV
                 "V-ħ-V", "V-h-V", "V-ʔ-V", "V-ʕ-V", "V-son-V",  # VCV
                 "V-ħ", "V-h", "V-ʔ", "V-ʕ", "V-son")            # VC

# a "son" label is only valid when the stimulus Segment is one of these
son_segments <- c("j", "w")

## 9a. Select, label-check, de-duplicate -------------------------------------------------------------------
cat("\n--- Tiers in the cleaned data (rows) ---\n")
print(table(data$tier, useNA = "ifany"))

if (!any(data$tier == "V-sequence", na.rm = TRUE)) {
  stop("No V-sequence rows in `data`. They were dropped before this script: ",
       "preproc_matchesformeans_v2.csv only holds phonetic-tier rows. ",
       "Regenerate that file (Python step) keeping the V-sequence rows, or point data_path at a file that has them.")
}

vseq_all <- data %>% filter(tier == "V-sequence")

cat("\n--- V-sequence labels (tokens per label; kept = in the GAMM label set) ---\n")
print(vseq_all %>%
        distinct(token_id, interval) %>%
        count(interval, sort = TRUE) %>%
        mutate(kept = interval %in% vseq_labels),
      n = Inf)

vseq_data <- vseq_all %>%
  filter(interval %in% vseq_labels) %>%
  mutate(
    # strip the V- and -V flanks; what is left is the consonant (h, ʔ, ħ, ʕ or son)
    vseq_consonant = str_remove_all(interval, "^V-|-V$"),
    position_from_label = case_when(
      str_detect(interval, "^V-.+-V$") ~ "VCV",
      str_detect(interval, "^V-")      ~ "VC",
      str_detect(interval, "-V$")      ~ "CV"),
    # keep the specific sonorant (j / w) for later; equals vseq_consonant for everything else
    cons_detail = if_else(vseq_consonant == "son", Segment, vseq_consonant)
  )
release(vseq_all)                                 # vseq_data has the rows that are kept

## Position_2 (VC / CV / VCV) should agree with the label. (`Position` is word position: Initial / Medial / Final.)
if ("Position_2" %in% names(vseq_data)) {
  pos_mismatch <- vseq_data %>% filter(Position_2 != position_from_label) %>%
    distinct(participant, phrase, interval, Position_2)
  cat("\nTokens where Position_2 disagrees with the label:", nrow(pos_mismatch), "\n")
  if (nrow(pos_mismatch) > 0) print(head(pos_mismatch, 30))
}

## Same mismatch rule as section 4: the label's consonant must equal the stimulus Segment.
## For "son" labels, Segment must be j or w instead.
vseq_data <- vseq_data %>%
  mutate(seg_match = if_else(vseq_consonant == "son",
                             Segment %in% son_segments,
                             vseq_consonant == Segment))

vseq_mismatch <- vseq_data %>%
  filter(!seg_match) %>%
  distinct(participant, phrase, interval, Segment) %>%
  arrange(participant, phrase)

cat("\n--- V-sequence mismatches (label consonant != Segment) ---\n")
if (nrow(vseq_mismatch) > 0) {
  print(vseq_mismatch, n = Inf)
} else {
  cat("No mismatches found.\n")
}

vseq_data <- vseq_data %>%
  filter(seg_match, is.finite(t_prop)) %>%
  mutate(event = token_id)                     # one event = one V-sequence interval in one file (use for AR.start)

## Boundary frames: a frame that falls exactly on the edge between two sub-segments (vs_label) is present once
## per sub-segment, with identical acoustics (only vs_label / seg_Start / seg_End differ). The first frame can
## even be claimed by the segment just BEFORE the interval. Keep one row per (event, t_ms): the sub-segment whose
## edges contain the frame time (distance 0), the later sub-segment on ties.
n_before_dedup <- nrow(vseq_data)
vseq_data <- vseq_data %>%
  mutate(seg_dist = pmax(seg_Start - t_ms, t_ms - seg_End, 0, na.rm = TRUE)) %>%
  arrange(event, t_ms, seg_dist, desc(seg_Start)) %>%
  distinct(event, t_ms, .keep_all = TRUE) %>%
  select(-seg_dist) %>%
  arrange(participant, phrase, event, t_ms)

cat("\n--- Boundary frames de-duplicated ---\n")
cat("Rows before:", n_before_dedup, "| after:", nrow(vseq_data), "| removed:", n_before_dedup - nrow(vseq_data), "\n")

## Checks that matter for AR1: frames per event, and no duplicated frames
frames_per_event <- vseq_data %>% count(event, name = "n_frames")
cat("\n--- V-sequence events kept ---\n")
cat("Events:", nrow(frames_per_event), "| participants:", n_distinct(vseq_data$participant),
    "| rows:", nrow(vseq_data), "\n")
cat("Frames per event (min / median / max):",
    min(frames_per_event$n_frames), "/", median(frames_per_event$n_frames), "/", max(frames_per_event$n_frames), "\n")
cat("Events with fewer than 5 frames:", sum(frames_per_event$n_frames < 5), "\n")
dup_frames <- vseq_data %>% count(event, t_ms) %>% filter(n > 1)
cat("Duplicated (event, t_ms) frames:", nrow(dup_frames), "(should be 0)\n")
if (nrow(dup_frames) > 0) warning("duplicated (event, t_ms) frames remain in vseq_data")
cat("Events per label x position:\n")
print(vseq_data %>% distinct(event, interval, position_from_label) %>% count(position_from_label, interval), n = Inf)

## 9b. Same processing as the consonant targets (mirrors section 5) ---------------------------------------------
# Runs AFTER the de-duplication so boundary frames are not counted twice in means, z-scores or the H1res model.
log_pos <- function(x) {                       # log only positive, finite values
  v <- suppressWarnings(as.numeric(x))
  ifelse(is.finite(v) & v > 0, log(v), NA_real_)
}
z_score <- function(x) {                       # z-score with a guard for sd = 0 or NA
  m <- mean(x, na.rm = TRUE); s <- sd(x, na.rm = TRUE)
  if (is.finite(s) && s > 0) (x - m) / s else rep(NA_real_, length(x))
}
flag_z <- function(x) if_else(is.finite(x) & abs(x) > thresh, "outlier", "OK")

## 9b-1. Feature means across the frames of each event
vseq_data <- vseq_data %>%
  group_by(event) %>%
  mutate(across(all_of(features), ~ mean(.x, na.rm = TRUE), .names = "{.col}_mean")) %>%
  ungroup()

## 9b-2. Formant outliers (Mahalanobis, same function and cutoff), grouped by participant and label.
# This is an EVENT-level flag (computed from the interval means), so a flagged event is flagged on all its frames.
vseq_data <- vseq_data %>%
  group_by(participant, interval) %>%
  do(vmahalanobis(.)) %>%
  ungroup() %>%
  mutate(formant_outlier = if_else(!is.na(zF1F2) & zF1F2 > distance_cutoff, "outlier", NA_character_))

## 9b-3. Delta-F: interval-level (from the means) and per frame (from the frame's own formants)
vseq_data <- vseq_data %>%
  mutate(
    DF = (sF1_mean/0.5 + sF2_mean/1.5 + sF3_mean/2.5) / 3,
    F1n_mean = sF1_mean/DF, F2n_mean = sF2_mean/DF, F3n_mean = sF3_mean/DF,
    DF_frame = (sF1/0.5 + sF2/1.5 + sF3/2.5) / 3,
    F1n = sF1/DF_frame, F2n = sF2/DF_frame, F3n = sF3/DF_frame
  )

## 9b-4. Log transformation: soe_mean_log / Energy_mean_log / CPP_mean_log, and per frame soe_log / Energy_log / CPP_log
vseq_data <- vseq_data %>%
  mutate(
    across(all_of(c("soe_mean", "Energy_mean", "CPP_mean")), log_pos, .names = "{.col}_log"),
    across(all_of(c("soe", "Energy", "CPP")),                log_pos, .names = "{.col}_log")
  )

## 9b-5. Z-scoring per participant (across that participant's V-sequence rows) and outlier flags
vseq_z_interval <- cols_to_z                                          # strF0_mean, H1H2c_mean, CPP_mean_log, ...
vseq_z_frame    <- c("strF0", "H1H2c", "CPP_log", "Energy_log", "soe_log")

vseq_data <- vseq_data %>%
  group_by(participant) %>%
  mutate(
    across(all_of(vseq_z_interval), z_score, .names = "{.col}_z"),
    across(all_of(vseq_z_frame),    z_score, .names = "{.col}_z")
  ) %>%
  ungroup() %>%
  mutate(across(all_of(paste0(c(vseq_z_interval, vseq_z_frame), "_z")), flag_z, .names = "{.col}_outlier"))

## 9b-6. H1res, fitted on the V-sequence rows themselves (not the consonant coefficient), as for the vowels.
# Interval-level version: same model as the consonants.
H1c_mod_dat_vseq <- vseq_data %>%
  filter(is.finite(H1c_mean), is.finite(Energy_mean_log), !is.na(strF0_mean_z_outlier),
         formant_outlier != "outlier" | is.na(formant_outlier))
mod_vseq <- lmer(H1c_mean ~ Energy_mean_log + strF0_mean + (Energy_mean_log | participant),
                 data = H1c_mod_dat_vseq)
H1res_estimate_vseq <- coef(summary(mod_vseq))["Energy_mean_log", "Estimate"]
cat("\nV-sequence H1res coefficient, interval level (Energy_mean_log):", H1res_estimate_vseq, "\n")
release(H1c_mod_dat_vseq)

# Per-frame version: same model on the frames' own H1c, Energy_log and strF0.
H1c_mod_dat_vseq_frame <- vseq_data %>%
  filter(is.finite(H1c), is.finite(Energy_log), is.finite(strF0),
         formant_outlier != "outlier" | is.na(formant_outlier))
mod_vseq_frame <- lmer(H1c ~ Energy_log + strF0 + (Energy_log | participant),
                       data = H1c_mod_dat_vseq_frame)
H1res_estimate_vseq_frame <- coef(summary(mod_vseq_frame))["Energy_log", "Estimate"]
cat("V-sequence H1res coefficient, per frame (Energy_log):", H1res_estimate_vseq_frame, "\n")
release(H1c_mod_dat_vseq_frame)

vseq_data <- vseq_data %>%
  mutate(
    H1res_mean = if_else(is.finite(H1c_mean) & is.finite(Energy_mean_log),
                         H1c_mean - H1res_estimate_vseq * Energy_mean_log, NA_real_),
    H1res      = if_else(is.finite(H1c) & is.finite(Energy_log),
                         H1c - H1res_estimate_vseq_frame * Energy_log, NA_real_)
  ) %>%
  group_by(participant) %>%
  mutate(across(all_of(c("H1res_mean", "H1res")), z_score, .names = "{.col}_z")) %>%
  ungroup() %>%
  mutate(across(all_of(c("H1res_mean_z", "H1res_z")), flag_z, .names = "{.col}_outlier"))

cat("Non-finite H1res_mean:", sum(!is.finite(vseq_data$H1res_mean)),
    "| non-finite per-frame H1res:", sum(!is.finite(vseq_data$H1res)), "\n")
cat("Events flagged as formant outliers:",
    n_distinct(vseq_data$event[vseq_data$formant_outlier %in% "outlier"]), "of", n_distinct(vseq_data$event), "\n")

## 9c. Write --------------------------------------------------------------------------------------------------
vseq_output_path <- file.path(base_path, 'vs/output_preproc/pharylary_vsequence_for_gamm.csv')
write.csv(vseq_data, vseq_output_path, row.names = FALSE)
cat("V-sequence output written to:", vseq_output_path, "\n")