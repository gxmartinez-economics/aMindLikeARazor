# ---- Packages ----
pkgs <- c("tidyverse", "janitor", "scales")
new  <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new)
library(tidyverse)
library(janitor)
library(scales)

# ---- Settings ----
start_year <- 2000
end_year   <- 2024
countries  <- NULL   # NULL = all countries in the file; or e.g. c("France","Germany","Italy")
# if (!requireNamespace("here", quietly = TRUE)) install.packages("here")
data_file <- here::here("data", "OECDproductivityData00_22.csv")

# ---- Read data ----
raw <- read_csv(data_file, show_col_types = FALSE) |> clean_names()

# Find the columns holding country, measure label, year, and value
pick <- function(candidates, df) {
  hit <- candidates[candidates %in% names(df)]
  if (!length(hit)) stop("None of these columns found: ", paste(candidates, collapse = ", "),
                         "\nColumns available: ", paste(names(df), collapse = ", "))
  hit[1]
}
col_country <- pick(c("reference_area", "country", "ref_area_2"), raw)
col_year    <- pick(c("time_period", "year", "time"), raw)
col_value   <- pick(c("obs_value", "value"), raw)
col_asset   <- pick(c("asset_code"), raw)

# Prefer a text label column for the measure if the file has one
measure_candidates <- c("measure_2", "measure_label", "measure", "subject", "indicator")
measure_candidates <- measure_candidates[measure_candidates %in% names(raw)]
col_measure <- measure_candidates[
  which.max(sapply(measure_candidates, function(m)
    sum(str_detect(raw[[m]], regex("^Contribution of", TRUE)), na.rm = TRUE)))]
message("Using columns: country=", col_country, ", year=", col_year,
        ", measure=", col_measure, ", value=", col_value)

# ---- Classify the three contributions ----
dat <- raw |>
  transmute(
    country = .data[[col_country]],
    year    = as.integer(str_sub(as.character(.data[[col_year]]), 1, 4)),
    measure = .data[[col_measure]],
    asset   = .data[[col_asset]],
    value   = as.numeric(.data[[col_value]])
  ) |>
  mutate(component = case_when(
    str_detect(measure, regex("^Contribution of hours worked to GVA growth", TRUE))   ~ "Labour (hours worked)",
    str_detect(measure, regex("^Contribution of capital services to GVA growth", TRUE)) ~ "Capital services",
    str_detect(measure, regex("^Contribution of MFP to GVA growth", TRUE))            ~ "Technology",
    TRUE ~ NA_character_
  )) |>
  # Capital services is reported for ICT, non-ICT and total (_T); keep the total only
  filter(!is.na(component),
         component != "Capital services" | asset == "_T",
         between(year, start_year, end_year))

if (!is.null(countries)) dat <- filter(dat, country %in% countries)
if (nrow(dat) == 0) stop("No rows matched. Check measure labels with: unique(raw[[col_measure]])")

# ---- Average over the period ----
# Keep only country-years with all three components, so the parts add up to the total
dat <- dat |>
  group_by(country, year) |>
  filter(n_distinct(component[!is.na(value)]) == 3) |>
  ungroup()

avg <- dat |>
  group_by(country, component) |>
  summarise(avg = mean(value, na.rm = TRUE), n_years = n(), .groups = "drop")

total <- avg |> group_by(country) |> summarise(gva = sum(avg), .groups = "drop")

# Order countries by total growth (highest at the top)
gva_order <- total |>
  arrange(gva) |>            # ascending: ggplot puts the last level at the top
  pull(country) |>
  as.character()

avg$country   <- factor(avg$country,   levels = gva_order)
total$country <- factor(total$country, levels = gva_order)
avg$component <- factor(avg$component,
                        levels = c("Technology", "Labour (hours worked)", "Capital services"))

# Sort rows in chart order so the line connects neighbouring countries
total <- total |> arrange(country)

print(total |> arrange(desc(gva)) |> mutate(gva = round(gva, 2)), n = Inf)

# ---- Plot ----
period <- if (start_year == end_year) start_year else paste0(start_year, "\u2013", end_year)

p <- ggplot() +
  geom_vline(xintercept = 0, colour = "grey40") +
  geom_col(data = avg, aes(x = avg, y = country, fill = component),
           position = position_stack(reverse = TRUE),
           width = 0.65, colour = "black", linewidth = 0.2) +
  geom_path(data = total, aes(x = gva, y = country, group = 1,
                              linetype = "Total GVA growth"),
            linewidth = 0.8, colour = "black") +
  geom_point(data = total, aes(x = gva, y = country), size = 1.8, colour = "black") +
  scale_linetype_manual(values = c("Total GVA growth" = "solid")) +
  scale_fill_manual(values = c("Technology"                   = "#f5f2b0",
                               "Labour (hours worked)" = "#a0306b",
                               "Capital services"      = "#9fa8f0")) +
  scale_x_continuous(labels = label_number(accuracy = 0.1)) +
  labs(title = paste0("Determinants of Gross Value Added growth, ", period),
       x = "Average annual contribution (percentage points)", y = NULL,
       fill = "Contribution from:", linetype = NULL,
       caption = paste0("Source: OECD Productivity Database. Technology is is hour-based multi-factor productivity.\n",
                        "OECD Data Explorer, all countries, contributions to GVA growth, total, annual, 2000-2022")) +
  guides(fill     = guide_legend(order = 1, nrow = 1),
         linetype = guide_legend(order = 2, nrow = 1)) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        legend.box = "horizontal",
        legend.box.just = "center",
        legend.spacing.x = unit(1, "cm"),
        panel.grid.major.y = element_blank())

print(p)
ggsave("gva_growth_contributions.png", p, width = 9, height = 8, dpi = 300)
