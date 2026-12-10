#| label: fig-pwt
#| echo: false
#| warning: false
#| message: false
#| fig-cap: "Capital per hour and output per hour across countries, 2023. Both axes use a log scale, in 2021 international dollars per hour worked. The dashed line shows the fitted relationship. Source: Penn World Table 11.0 (Feenstra, Inklaar and Timmer 2015), author's calculations."
#| fig-alt: "Scatterplot of capital per hour worked against output per hour worked for countries in 2021, both on log scales, showing a strong positive relationship."

library(pwt10)
library(dplyr)
library(ggplot2)
library(ggrepel)
library(scales)

data("pwt10.01")

df <- pwt110 |>
  filter(year == 2023) |>
  mutate(
    hours = emp * avh,
    k = cn / hours,
    y = cgdpo / hours
  ) |>
  filter(!is.na(k), !is.na(y), is.finite(k), is.finite(y))

labels <- c("USA", "DEU", "KOR", "CHN", "IND", "BRA", "ETH", "NOR", "MEX", "JPN", "ECU")

ggplot(df, aes(k, y)) +
  geom_point(aes(size = pop), alpha = 0.5, colour = "#2c5f8a") +
  geom_smooth(method = "lm", se = FALSE, colour = "grey30",
              linetype = "dashed", linewidth = 0.6) +
  geom_text_repel(data = filter(df, countrycode %in% labels),
                  aes(label = countrycode), size = 3) +
  scale_x_log10(labels = label_dollar()) +
  scale_y_log10(labels = label_dollar()) +
  scale_size_area(max_size = 10, guide = "none") +
  labs(x = "Capital per hour worked (K/h), 2021 int'l $",
       y = "Output per hour worked (Y/h), 2021 int'l $") +
  theme_minimal(base_size = 12)
