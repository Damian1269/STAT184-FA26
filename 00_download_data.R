dir.create("data", showWarnings = FALSE)

# Dataset 1: Paris 2024 medal table (Wikipedia page, saved as raw HTML)
download.file("https://en.wikipedia.org/wiki/2024_Summer_Olympics_medal_table",
              "data/paris2024_medal_table.html", mode = "wb", quiet = TRUE)

# Dataset 2: GDP, current US$, 2023 (World Bank indicator NY.GDP.MKTP.CD)
download.file(paste0("https://api.worldbank.org/v2/country/all/indicator/",
                     "NY.GDP.MKTP.CD?date=2023&format=json&per_page=500"),
              "data/worldbank_gdp_2023.json", mode = "wb", quiet = TRUE)

# Dataset 3: Population, total, 2023 (World Bank indicator SP.POP.TOTL)
download.file(paste0("https://api.worldbank.org/v2/country/all/indicator/",
                     "SP.POP.TOTL?date=2023&format=json&per_page=500"),
              "data/worldbank_population_2023.json", mode = "wb", quiet = TRUE)

writeLines(paste("Accessed:", Sys.Date()), "data/ACCESS_DATE.txt")
cat("Done. Raw files saved in data/\n")
