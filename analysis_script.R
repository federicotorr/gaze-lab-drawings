# Collects all *_fixations.csv files in the "data" folder, labels every fixation with the area of
# interest (AOI) it falls in, and plots time courses and bar plots of fixation time per AOI.


library(readr); library(dplyr); library(tidyr); library(purrr); library(ggplot2)

script_dir <- tryCatch(dirname(rstudioapi::getSourceEditorContext()$path), error = function(e) getwd())
data_dir <- file.path(script_dir, "data")
aoi_file <- file.path(data_dir, "aois.csv")
bin_ms   <- 100    # width of each time bin in ms. Webcam gaze changes about every 33 ms,
# so bins narrower than that add no information

# ---- Fixations ----------------------------------------------------------------------------------
# One row per fixation. start_ms and end_ms run from stimulus onset, x_stim and y_stim are the
# fixation centre in pixels of the original image or video, origin top left.
files <- list.files(data_dir, pattern = "_fixations\\.csv$", full.names = TRUE)
if (length(files) == 0) stop("No *_fixations.csv found in: ", data_dir)

num_cols <- c("run", "fixation", "start_ms", "end_ms", "duration_ms", "media_start_s",
              "x_stim", "y_stim", "n_samples", "stim_w", "stim_h")
fix <- files |>
  map_dfr(read_csv, col_types = cols(.default = col_character())) |>
  mutate(across(any_of(num_cols), as.numeric))
if (!"run" %in% names(fix)) fix$run <- 1
if (!"stimulus_type" %in% names(fix)) fix$stimulus_type <- NA_character_   # tables from older app versions

fix <- fix |>
  mutate(run = coalesce(as.integer(run), 1L)) |>
  # a participant can appear both in their own file and in a pooled_ file
  distinct(participant, run, stimulus, fixation, .keep_all = TRUE) |>
  # each repeated run of the same person counts as its own unit, for example P01_run2
  mutate(participant = if_else(run > 1, paste0(participant, "_run", run), participant),
         fid = row_number())

# ---- AOIs ---------------------------------------------------------------------------------------
if (file.exists(aoi_file)) {
  # aois.csv may have been saved by Excel with semicolons and decimal commas
  first_line <- readLines(aoi_file, n = 1, warn = FALSE)
  semi <- grepl(";", first_line) && !grepl(",", first_line)
  dec  <- locale(decimal_mark = if (semi) "," else ".")
  aoi_def <- read_delim(aoi_file, delim = if (semi) ";" else ",",
                        col_types = cols(.default = col_character()))
  
  missing <- setdiff(c("stimulus", "aoi", "x", "y", "width", "height"), names(aoi_def))
  if (length(missing)) stop("aois.csv lacks the column(s): ", paste(missing, collapse = ", "))
  for (col in c("stim_w", "stim_h", "from_s", "to_s"))
    if (!col %in% names(aoi_def)) aoi_def[[col]] <- NA_character_
  
  aoi_def <- aoi_def |>
    mutate(across(c(x, y, width, height, stim_w, stim_h, from_s, to_s), ~ parse_double(.x, locale = dec))) |>
    group_by(stimulus) |>
    mutate(order = row_number(),
           aoi = if_else(is.na(aoi) | aoi == "", paste("AOI", order), aoi)) |>
    ungroup() |>
    filter(!is.na(x), !is.na(y), width > 0, height > 0)
  
  # If aois.csv was drawn on a version of the stimulus with another pixel size,
  # rescale the areas to the size recorded in the fixation tables
  if (all(c("stim_w", "stim_h") %in% names(fix))) {
    sizes <- fix |> group_by(stimulus) |>
      summarise(fw = first(stim_w), fh = first(stim_h), .groups = "drop")
  } else {
    sizes <- tibble(stimulus = character(), fw = numeric(), fh = numeric())
  }
  aoi_def <- aoi_def |>
    left_join(sizes, by = "stimulus") |>
    mutate(sx = if_else(!is.na(fw) & !is.na(stim_w) & stim_w > 0, fw / stim_w, 1),
           sy = if_else(!is.na(fh) & !is.na(stim_h) & stim_h > 0, fh / stim_h, 1),
           x = x * sx, width = width * sx, y = y * sy, height = height * sy) |>
    select(stimulus, aoi, order, x, y, width, height, from_s, to_s)
  
  # Every fixation tested against every area of its stimulus. The last matching area wins.
  hits <- fix |>
    select(fid, stimulus, stimulus_type, x_stim, y_stim, media_start_s) |>
    inner_join(aoi_def, by = "stimulus", relationship = "many-to-many") |>
    filter(x_stim >= x, x_stim <= x + width, y_stim >= y, y_stim <= y + height,
           # time windows apply to videos only, as in the app
           (!is.na(stimulus_type) & stimulus_type != "video") |
             ((is.na(from_s) | media_start_s >= from_s) & (is.na(to_s) | media_start_s <= to_s))) |>
    group_by(fid) |>
    slice_max(order, n = 1, with_ties = FALSE) |>
    ungroup() |>
    select(fid, aoi_r = aoi)
  
  fix <- fix |>
    select(-any_of("aoi")) |>
    left_join(hits, by = "fid") |>
    mutate(aoi = coalesce(aoi_r, "none")) |>
    select(-aoi_r)
  
  no_area <- setdiff(unique(fix$stimulus), aoi_def$stimulus)
  if (length(no_area))
    message("aois.csv has no areas for: ", paste(no_area, collapse = ", "),
            ". Their fixations are labelled none and left out of the plots.")
  unused <- setdiff(unique(aoi_def$stimulus), fix$stimulus)
  if (length(unused))
    message("aois.csv has areas for stimuli without fixations: ", paste(unused, collapse = ", "),
            ". Check that the file names match.")
  message("AOIs taken from ", aoi_file)
  
  # The AOIs of each stimulus in the order of aois.csv, including areas nobody fixated
  aois <- aoi_def |>
    semi_join(fix, by = "stimulus") |>
    arrange(stimulus, order) |>
    distinct(stimulus, aoi)
} else {
  if (!"aoi" %in% names(fix) || all(is.na(fix$aoi) | fix$aoi == ""))
    stop("There is no aois.csv in ", data_dir, " and the fixation tables have no AOI labels. ",
         "Define the AOIs in the app, export aois.csv and put it in the data folder.")
  fix <- fix |> mutate(aoi = if_else(is.na(aoi) | aoi == "", "none", aoi))
  message("No aois.csv found, so the AOI labels in the fixation tables are used.")
  aois <- fix |>
    filter(aoi != "none") |>
    distinct(stimulus, aoi)
}

# The labelled fixations, for statistics elsewhere
write_csv(select(fix, -fid), file.path(data_dir, "fixations_labelled.csv"))

# ---- Time course --------------------------------------------------------------------------------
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
  mutate(prop = coalesce(prop, 0), time_s = (bin_start + bin_ms / 2) / 1000,
         aoi = factor(aoi, levels = unique(aois$aoi)))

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

# ---- Total fixation time ------------------------------------------------------------------------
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
    facet_wrap(~ stimulus, scales = "free_x", labeller = label_wrap_gen(40)) +
    labs(x = "AOI", y = "Total fixation time (s)") +
    theme_minimal(base_size = 12)
)