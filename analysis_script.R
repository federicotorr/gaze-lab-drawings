# This is a script that collects all the ***_fixations.csv files in the "data" folder and does descriptive statistics (time course and bar plots of fixations within each AOI)
library(readr); library(dplyr); library(tidyr); library(purrr); library(ggplot2)

data_dir <- file.path(dirname(rstudioapi::getSourceEditorContext()$path), "data")
bin_ms   <- 100    # width of each time bin in ms. Webcam gaze changes about every 33 ms,
# so bins narrower than that add no information

# Read all *_fixations.csv. One row per fixation, with start and end in ms from stimulus onset
# and the AOI the fixation fell in ("none" = outside every AOI).
files <- list.files(data_dir, pattern = "_fixations\\.csv$", full.names = TRUE)
if (length(files) == 0) stop("No *_fixations.csv found in: ", data_dir)
fix <- files |>
  map_dfr(read_csv, show_col_types = FALSE,
          col_types = cols(participant = col_character(), stimulus = col_character(),
                           aoi = col_character())) |>
  mutate(run = if ("run" %in% names(pick(everything()))) coalesce(as.integer(run), 1L) else 1L) |>
  # a participant can appear both in their own file and in a pooled_ file
  distinct(participant, run, stimulus, fixation, .keep_all = TRUE) |>
  # each repeated run of the same person counts as its own unit, for example P01_run2
  mutate(participant = if_else(run > 1, paste0(participant, "_run", run), participant))
if (!"aoi" %in% names(fix) || all(is.na(fix$aoi)))
  stop("The fixation tables have no AOI labels. Define the AOIs in the app before the session or on the analysis page.")

# The AOIs of each stimulus, without fixations outside every AOI
aois <- fix |>
  filter(!is.na(aoi), aoi != "none") |>
  distinct(stimulus, aoi)

# Time bins per stimulus, up to the end of the last fixation on that stimulus
bins <- fix |>
  group_by(stimulus) |>
  summarise(bin_start = list(seq(0, max(end_ms), by = bin_ms)), .groups = "drop") |>
  unnest(bin_start)

# Share of each time bin spent fixating each AOI (per participant x stimulus)
binned <- fix |>
  semi_join(aois, by = c("stimulus", "aoi")) |>
  mutate(bin_start = map2(start_ms, end_ms, ~ seq(floor(.x / bin_ms) * bin_ms,
                                                  floor(.y / bin_ms) * bin_ms, by = bin_ms))) |>
  unnest(bin_start) |>
  mutate(overlap = pmax(0, pmin(end_ms, bin_start + bin_ms) - pmax(start_ms, bin_start))) |>
  group_by(participant, stimulus, aoi, bin_start) |>
  summarise(prop = sum(overlap) / bin_ms, .groups = "drop")

# Every participant x stimulus x AOI x bin, with 0 where the AOI was not fixated
by_bin <- distinct(fix, participant, stimulus) |>
  inner_join(aois, by = "stimulus", relationship = "many-to-many") |>
  inner_join(bins, by = "stimulus", relationship = "many-to-many") |>
  left_join(binned, by = c("participant", "stimulus", "aoi", "bin_start")) |>
  mutate(prop = coalesce(prop, 0), time_s = (bin_start + bin_ms / 2) / 1000)

se <- function(x) if (length(x) > 1) sd(x) / sqrt(length(x)) else NA_real_

# Growth curve: mean +/- SE across participants, thin lines = participants
curve <- by_bin |>
  group_by(stimulus, aoi, time_s) |>
  summarise(m = mean(prop), se = se(prop), .groups = "drop")

print(
  ggplot() +
    geom_line(data = by_bin, aes(time_s, prop, colour = aoi, group = interaction(participant, aoi)),
              alpha = 0.25, linewidth = 0.4) +
    geom_ribbon(data = filter(curve, !is.na(se)),
                aes(time_s, ymin = pmax(0, m - se), ymax = pmin(1, m + se), fill = aoi), alpha = 0.2) +
    geom_line(data = curve, aes(time_s, m, colour = aoi), linewidth = 1) +
    facet_wrap(~ stimulus, labeller = label_wrap_gen(40)) +
    scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
    labs(x = "Time since stimulus onset (s)", y = "Share of time fixating AOI",
         colour = "AOI", fill = "AOI") +
    theme_minimal(base_size = 12)
)

# Barplot: total fixation time per AOI (mean +/- SE across participants, dots = participants)
by_part <- by_bin |>
  group_by(participant, stimulus, aoi) |>
  summarise(dwell_s = sum(prop) * bin_ms / 1000, .groups = "drop")

bars <- by_part |>
  group_by(stimulus, aoi) |>
  summarise(m = mean(dwell_s), se = se(dwell_s), .groups = "drop")

print(
  ggplot(bars, aes(aoi, m, fill = aoi)) +
    geom_col(width = 0.7, show.legend = FALSE) +
    geom_errorbar(aes(ymin = pmax(0, m - se), ymax = m + se), width = 0.2, na.rm = TRUE) +
    geom_point(data = by_part, aes(y = dwell_s), shape = 21, fill = "white", size = 2,
               position = position_jitter(width = 0.12, height = 0, seed = 1)) +
    facet_wrap(~ stimulus, labeller = label_wrap_gen(40)) +
    labs(x = "AOI", y = "Total fixation time (s)") +
    theme_minimal(base_size = 12)
)