# Final Project - Paris 2024 medals vs. GDP
# Do countries with bigger economies win more Olympic medals?

library(dplyr)
library(ggplot2)
library(jsonlite)
library(rvest)

theme_set(theme_minimal(base_size = 10))
dir.create("results", showWarnings = FALSE)

# ---- Read the data ----

# medal table from the saved Wikipedia page
page <- read_html("data/paris2024_medal_table.html", encoding = "UTF-8")
all_tables <- html_table(html_elements(page, "table.wikitable"), fill = TRUE)

# the medal table is the first one that has a Gold column
for (t in all_tables) {
  if ("Gold" %in% names(t)) {
    medal_raw <- t
    break
  }
}

# World Bank files: the data is in the second part of the JSON
gdp_raw <- fromJSON("data/worldbank_gdp_2023.json", flatten = TRUE)[[2]]
pop_raw <- fromJSON("data/worldbank_population_2023.json", flatten = TRUE)[[2]]

# my table for countries that have different names in the two sources
name_fix <- read.csv("data/country_name_lookup.csv")

dim(medal_raw)
dim(gdp_raw)
dim(pop_raw)

# ---- Clean the medal table ----

# remove Wikipedia footnotes like [A] and symbols like France*,
# then keep only letters, spaces and normal punctuation
medal_raw$NOC <- gsub("\\[[A-Za-z0-9]+\\]", "", medal_raw$NOC)
medal_raw$NOC <- gsub("[^A-Za-z .'-]", "", medal_raw$NOC)
medal_raw$NOC <- trimws(medal_raw$NOC)

medals <- medal_raw |>
  filter(!grepl("Totals", NOC)) |>          # drop the totals row at the bottom
  transmute(country = NOC,
            gold = as.numeric(Gold),
            silver = as.numeric(Silver),
            bronze = as.numeric(Bronze),
            total = as.numeric(Total))

n_medal_rows <- nrow(medals)

# check the medal counts add up
sum(medals$gold + medals$silver + medals$bronze != medals$total)  # should be 0

# these teams are not countries so they don't have GDP
not_countries <- c("Refugee Olympic Team", "Individual Neutral Athletes")
n_not_countries <- sum(medals$country %in% not_countries)
medals <- medals |> filter(!country %in% not_countries)

# any repeated countries?
sum(duplicated(medals$country))

# ---- Clean the World Bank data ----

gdp <- gdp_raw |>
  select(iso3 = countryiso3code, wb_name = country.value, gdp = value)

pop <- pop_raw |>
  select(iso3 = countryiso3code, population = value)

sum(duplicated(gdp$wb_name))
sum(duplicated(pop$iso3))

# ---- Join ----

# change medal table names to World Bank names where they differ
medals <- medals |>
  left_join(name_fix, by = c("country" = "medal_table_name")) |>
  mutate(wb_name = ifelse(is.na(world_bank_name), country, world_bank_name)) |>
  select(-world_bank_name)

# countries that still don't match anything in the World Bank data
no_match <- anti_join(medals, gdp, by = "wb_name")
no_match

countries <- medals |>
  inner_join(gdp, by = "wb_name") |>
  left_join(pop, by = "iso3")

# countries that matched but have no GDP or population number
no_data <- countries |> filter(is.na(gdp) | is.na(population))
no_data

olympics <- countries |>
  filter(!is.na(gdp), !is.na(population)) |>
  mutate(gdp_billions = gdp / 1e9,
         pop_millions = population / 1e6)

nrow(olympics)

# record counts for the report
data_checks <- data.frame(
  Step = c("Rows in medal table",
           "Teams that are not countries (removed)",
           "Names changed with my lookup table",
           "No match in World Bank data (removed)",
           "No 2023 GDP or population (removed)",
           "Countries used in the analysis"),
  Count = c(n_medal_rows, n_not_countries, nrow(name_fix),
            nrow(no_match), nrow(no_data), nrow(olympics))
)

# ---- Explore ----

summary(olympics$total)
summary(olympics$gdp_billions)

summary_table <- data.frame(
  Variable = c("Total medals", "GDP ($ billions)", "Population (millions)"),
  Min = c(min(olympics$total), min(olympics$gdp_billions), min(olympics$pop_millions)),
  Median = c(median(olympics$total), median(olympics$gdp_billions), median(olympics$pop_millions)),
  Mean = c(mean(olympics$total), mean(olympics$gdp_billions), mean(olympics$pop_millions)),
  Max = c(max(olympics$total), max(olympics$gdp_billions), max(olympics$pop_millions))
)

# histograms - both variables are very skewed
hist_data <- rbind(
  data.frame(variable = "Total medals", value = olympics$total),
  data.frame(variable = "GDP ($ billions)", value = olympics$gdp_billions)
)

p_hist <- ggplot(hist_data, aes(value)) +
  geom_histogram(bins = 20, fill = "steelblue", colour = "white") +
  facet_wrap(~variable, scales = "free_x") +
  labs(x = NULL, y = "Number of countries")

# same thing on a log scale
p_hist_log <- p_hist +
  scale_x_log10() +
  labs(x = "Log scale")

# medals vs GDP
p_scatter <- ggplot(olympics, aes(gdp_billions, total)) +
  geom_point(colour = "steelblue", size = 2) +
  scale_x_log10() +
  scale_y_log10() +
  labs(x = "GDP in 2023 ($ billions, log scale)",
       y = "Total medals (log scale)")

# medals vs population
p_pop <- ggplot(olympics, aes(pop_millions, total)) +
  geom_point(colour = "steelblue", size = 2) +
  scale_x_log10(labels = scales::label_comma()) +
  scale_y_log10() +
  labs(x = "Population in 2023 (millions, log scale)",
       y = "Total medals (log scale)")

# ---- Model ----

# using log10 of both because the histograms were so skewed
olympics <- olympics |>
  mutate(log_medals = log10(total),
         log_gdp = log10(gdp),
         log_pop = log10(population))

model_gdp <- lm(log_medals ~ log_gdp, data = olympics)
model_pop <- lm(log_medals ~ log_pop, data = olympics)
model_both <- lm(log_medals ~ log_gdp + log_pop, data = olympics)

summary(model_gdp)
summary(model_pop)
summary(model_both)
confint(model_gdp)

# slope in log-log means: 10x the GDP -> medals multiplied by 10^slope
slope <- coef(model_gdp)[2]
10^slope

r2_table <- data.frame(
  Model = c("GDP only", "Population only", "GDP and population"),
  R_squared = c(summary(model_gdp)$r.squared,
                summary(model_pop)$r.squared,
                summary(model_both)$r.squared)
)
names(r2_table) <- c("Model", "R-squared")

# coefficient table for the report, with readable p-values
gdp_coefs <- as.data.frame(summary(model_gdp)$coefficients)
gdp_coefs$`Pr(>|t|)` <- format.pval(gdp_coefs$`Pr(>|t|)`, digits = 3, eps = 0.001)

# fitted line on the scatterplot
p_fit <- p_scatter +
  geom_smooth(method = "lm", formula = y ~ x, colour = "darkorange")

# ---- Check the model ----

olympics$fitted <- fitted(model_gdp)
olympics$resid <- residuals(model_gdp)

p_resid <- ggplot(olympics, aes(fitted, resid)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_point(colour = "steelblue") +
  labs(x = "Fitted log10(medals)", y = "Residual")

p_qq <- ggplot(olympics, aes(sample = resid)) +
  stat_qq(colour = "steelblue") +
  stat_qq_line(colour = "darkorange") +
  labs(x = "Theoretical quantiles", y = "Residuals")

# countries that won a lot more or less than the model expects
olympics$expected_medals <- 10^olympics$fitted

top_over <- olympics |>
  arrange(desc(resid)) |>
  head(5) |>
  select(country, total, gdp_billions, expected_medals)

top_under <- olympics |>
  arrange(resid) |>
  head(5) |>
  select(country, total, gdp_billions, expected_medals)

# ---- Save ----

write.csv(olympics, "results/olympics_joined.csv", row.names = FALSE)
write.csv(data_checks, "results/data_checks.csv", row.names = FALSE)
write.csv(rbind(no_match[, c("country", "total")], no_data[, c("country", "total")]),
          "results/removed_countries.csv", row.names = FALSE)
ggsave("results/medals_vs_gdp.png", p_fit, width = 6.5, height = 3.8, dpi = 200, bg = "white")
