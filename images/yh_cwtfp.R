#| label: fig-pwt
#| echo: false
#| warning: false
#| message: false
#| fig-cap: "Total Factor Productivity and output per hour across countries, 2023. The Y axis uses a log scale, in 2023 international dollars per hour worked. The dashed line shows the fitted relationship. Source: Penn World Table 11.0 (Feenstra, Inklaar and Timmer 2015), author's calculations."
#| fig-alt: "Scatterplot of a technology measure against output per hour worked for countries in 2023, output per hour on log scale, showing a strong positive relationship."

library(pwt10)
library(dplyr)
library(ggplot2)
library(ggrepel)
library(scales)

#------
# get_pwt11.R  -  download PWT 11.0 and save it in the book's data folder
library(haven)
library(jsonlite)

options(timeout = 300)

doi      <- "doi:10.34894/FABVLR"
base_url <- "https://dataverse.nl"
data_dir <- "C:/Users/gabriel.martinez/aMindLikeARazor/data"
dir.create(data_dir, showWarnings = FALSE, recursive = TRUE)

# 1. List the files in the latest published version of the dataset
files_url <- paste0(base_url, "/api/datasets/:persistentId/versions/:latest-published/files",
                    "?persistentId=", doi)
files <- fromJSON(files_url, flatten = TRUE)$data

# 2. Find the Stata file
row <- files[files$label == "pwt110.dta", ]
stopifnot(nrow(row) == 1)
file_id <- row$dataFile.id

# 3. Download it
dta_path <- file.path(data_dir, "pwt110.dta")
download.file(paste0(base_url, "/api/access/datafile/", file_id),
              destfile = dta_path, mode = "wb")

# 4. Convert to R and save
pwt110 <- read_dta(dta_path)
saveRDS(pwt110, file.path(data_dir, "pwt110.rds"))

# Quick check
dim(pwt110)
head(names(pwt110), 15)
#------


df <- pwt110 |>
  filter(year == 2023) |>
  mutate(
    hours = emp * avh,
    t = cwtfp,
    y = cgdpo / hours
  ) |>
  filter(!is.na(t), !is.na(y), is.finite(t), is.finite(y))

labels <- c("USA", "DEU", "KOR", "CHN", "IND", "BRA", "ETH", "NOR", "MEX", "JPN", "ECU")

ggplot(df, aes(t, y)) +
  geom_point(aes(size = pop), alpha = 0.5, colour = "#2c5f8a") +
  geom_smooth(se = FALSE, colour = "maroon",
              linetype = "dashed", linewidth = 0.6) +
  geom_text_repel(data = filter(df, countrycode %in% labels),
                  aes(label = countrycode), size = 3) +
#  scale_x_log10(labels = label_dollar()) +
  scale_y_log10(labels = label_dollar()) +
  scale_size_area(max_size = 10, guide = "none") +
  labs(x = "Total Factor Productivity ",
       y = "Output per hour worked (Y/h), 2021 int'l $") +
  theme_minimal(base_size = 12)
