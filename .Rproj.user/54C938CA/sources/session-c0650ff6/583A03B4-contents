library(tidyverse)
library(here)

crops_df <- read_csv(here("crop_data", "crops.csv"), show_col_types = FALSE)

# turn "carrot;onion" into c("carrot", "onion")
split_list <- function(x) str_split(x, ";")[[1]]

get_companions <- function(one_crop) {
  crops_df |> filter(crop == one_crop) |> pull(companions) |> split_list()
}

get_avoid <- function(one_crop) {
  crops_df |> filter(crop == one_crop) |> pull(avoid) |> split_list()
}

# TRUE if either crop lists the other (fixes one-way listings)
are_companions <- function(a, b) b %in% get_companions(a) || a %in% get_companions(b)
are_enemies    <- function(a, b) b %in% get_avoid(a)      || a %in% get_avoid(b)

# line crops up so companions sit side by side
order_crops <- function(crops) {
  ordered   <- crops[1]
  remaining <- crops[-1]
  while (length(remaining) > 0) {
    last      <- tail(ordered, 1)
    friends   <- remaining[map_lgl(remaining, ~ are_companions(last, .x))]
    next_crop <- if (length(friends) > 0) friends[1] else remaining[1]
    ordered   <- c(ordered, next_crop)
    remaining <- setdiff(remaining, next_crop)
  }
  ordered
}

# returns one short message per bad pair (empty if there are none)
bad_neighbors <- function(crops) {
  if (length(crops) < 2) return(character(0))
  out <- character(0)
  for (p in combn(crops, 2, simplify = FALSE)) {
    if (are_enemies(p[1], p[2])) {
      out <- c(out, paste(p[1], "and", p[2]))
    }
  }
  out
}

# prints a note for the web page
neighbor_note <- function(crops) {
  bad <- bad_neighbors(crops)
  if (length(bad) == 0) {
    cat("*No bad neighbors among these crops.*\n")
  } else {
    cat("\n::: {.callout-warning}\n**Bad neighbors:** ",
        paste(bad, collapse = "; "),
        ". Each of these crops lists the other as one to avoid, so consider planting them in separate beds.\n:::\n\n",
        sep = "")
  }
}

# warn about bad neighbors
check_pairs <- function(crops) {
  if (length(crops) < 2) return(invisible(NULL))
  for (p in combn(crops, 2, simplify = FALSE)) {
    if (are_enemies(p[1], p[2])) {
      warning(p[1], " and ", p[2], " should not be planted together")
    }
  }
}

plan_garden <- function(crops, bed_width_ft, bed_length_ft, spacing = "tight") {
  
  # bed size in inches (the spacing columns are in inches)
  bed_w <- bed_width_ft * 12
  bed_l <- bed_length_ft * 12
  
  # check inputs, warn about bad pairs, and order companions together
  unknown <- setdiff(crops, crops_df$crop)
  if (length(unknown) > 0) stop("Not in the crop table: ", paste(unknown, collapse = ", "))
  check_pairs(crops)
  crops <- order_crops(crops)
  
  # 1. pick the chosen crops, in the order given, and choose a spacing
  chosen <- crops_df |>
    filter(crop %in% crops) |>
    arrange(match(crop, crops)) |>
    mutate(
      spacing_in = if (spacing == "tight") spacing_min_in else spacing_max_in,
      strip_w    = bed_w / n(),
      x_start    = (row_number() - 1) * strip_w
    )
  
  # warn if a crop's strip is narrower than its spacing
  if (any(chosen$strip_w < chosen$spacing_in)) {
    warning("Not enough room, left out of the map: ",
            paste(chosen$crop[chosen$strip_w < chosen$spacing_in], collapse = ", "))
  }
  
  # 2. work out the x and y position of every plant
  plants <- chosen |>
    rowwise() |>
    mutate(
      n_across = floor(strip_w / spacing_in),
      n_down   = floor(bed_l / spacing_in),
      pts = list(expand_grid(
        x = x_start + (seq_len(n_across) - 0.5) * strip_w / n_across,
        y = (seq_len(n_down) - 0.5) * bed_l / n_down
      ))
    ) |>
    ungroup() |>
    select(crop, spacing_in, pts) |>
    unnest(pts)
  
  # 3. draw it
  ggplot(plants, aes(x, y, fill = crop)) +
    geom_tile(aes(width = spacing_in, height = spacing_in), color = "white") +
    annotate("rect", xmin = 0, xmax = bed_w, ymin = 0, ymax = bed_l,
             fill = NA, color = "saddlebrown", linewidth = 1.2) +
    coord_equal() +
    labs(title = "Garden layout",
         subtitle = paste(bed_width_ft, "ft x", bed_length_ft, "ft bed,", spacing, "spacing"),
         x = "inches", y = "inches", fill = "Crop") +
    theme_minimal()
}

garden_notes <- function(crops) {
  soil_notes <- read_csv(here("crop_data", "soil_notes.csv"), show_col_types = FALSE)
  
  tibble(crop = crops) |>
    left_join(soil_notes, by = "crop")
}

plant_calendar <- function(crops,
                           last_frost  = "2027-05-07",
                           first_frost = "2027-10-02") {
  
  last_frost  <- as.Date(last_frost)
  first_frost <- as.Date(first_frost)
  
  windows <- read_csv(here("crop_data", "planting.csv"), show_col_types = FALSE)
  
  cal <- crops_df |>
    filter(crop %in% crops) |>
    left_join(windows, by = "crop") |>
    mutate(
      plant_date   = last_frost + plant_offset_wks * 7,
      harvest_date = plant_date + days_to_harvest,
      status = if_else(
        season == "warm" & harvest_date > first_frost,
        "May not mature before first frost",
        "Matures before first frost"
      )
    ) |>
    arrange(plant_date) |>
    mutate(crop = factor(crop, levels = rev(crop)))   # earliest crop at the top
  
  ggplot(cal) +
    geom_segment(aes(x = plant_date, xend = harvest_date,
                     y = crop, yend = crop, color = status),
                 linewidth = 6) +
    geom_vline(data = tibble(d = c(last_frost, first_frost)),
               aes(xintercept = d), linetype = "dashed") +
    scale_color_manual(values = c("Matures before first frost" = "forestgreen",
                                  "May not mature before first frost" = "firebrick")) +
    scale_x_date(date_breaks = "1 month", date_labels = "%b") +
    labs(title = "Planting calendar",
         subtitle = "Each bar runs from planting to harvest",
         caption = "Dashed lines: average last spring frost and first fall frost",
         x = NULL, y = NULL, color = NULL) +
    theme_minimal() +
    theme(legend.position = "bottom")
}