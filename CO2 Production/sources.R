# Recreate the three small input tables from the original sources.
# Run from the CO2 Production directory. Optionally supply local source files:
# Rscript sources.R /path/to/owid-co2-data.csv /path/to/aravg.ann.land.asc
args <- commandArgs(trailingOnly = TRUE)
source_file <- function(i, url) {
  if (length(args) >= i) return(args[i])
  path <- tempfile()
  download.file(url, path, mode = "wb")
  path
}
# Global Carbon Budget (2022) via Our World in Data. Territorial CO2 from
# fossil fuels and industry, excluding land-use change. See the pinned codebook.
owid <- read.csv(source_file(1, paste0("https://raw.githubusercontent.com/owid/co2-data/",
  "0531f2fbe577d772ddaa904eaf63e30c539e4da5/owid-co2-data.csv")))
hdi_path <- "human_development_index.csv"
if (!file.exists(hdi_path)) {
  hdi_path <- file.path("Global Socio-Economic & Environmental Indicators", hdi_path)
}
hdi <- read.csv(hdi_path, fileEncoding = "UTF-8-BOM")
hdi <- subset(hdi, ISO3 != "" & !is.na(hdi_2021) & hdicode != "")
countries <- subset(owid, year >= 1990 & year <= 2021 & iso_code %in% hdi$ISO3 &
                    is.finite(co2_per_capita))
all_years <- names(which(table(countries$iso_code) == 32))
countries <- subset(countries, iso_code %in% all_years)
index <- match(countries$iso_code, hdi$ISO3)
panel <- data.frame(Country = countries$country, ISO3 = countries$iso_code,
                    Year = countries$year, PerCapita = countries$co2_per_capita,
                    HDI = hdi$hdi_2021[index], Group = hdi$hdicode[index])
stopifnot(nrow(panel) == 186 * 32, !anyNA(panel), all(table(panel$ISO3, panel$Year) == 1))
write.csv(panel, "country-years.csv", row.names = FALSE)

# OWID reports world total CO2 in millions of tonnes. Convert to billions.
world <- subset(owid, country == "World" & year >= 1990 & year <= 2021)
stopifnot(identical(world$year, 1990:2021))
write.csv(data.frame(Year = world$year, Gigatonnes = world$co2 / 1000,
                     PerCapita = world$co2_per_capita), "world.csv", row.names = FALSE)

# NOAA GlobalTemp v5.1, annual land-only anomalies, 90 degrees S to 90 degrees N.
# Recenter using all 100 years of 1901-2000 and stop at the last full year of interest.
land <- read.table(source_file(2, paste0("https://www.ncei.noaa.gov/data/",
    "noaa-global-surface-temperature/v5.1/access/timeseries/",
    "aravg.ann.land.90S.90N.v5.1.0.202312.asc")))
land <- subset(land, V1 >= 1850 & V1 <= 2022)
stopifnot(identical(land$V1, 1850:2022), all(abs(land$V2) < 10))
base <- mean(land$V2[land$V1 %in% 1901:2000])
write.csv(data.frame(Year = land$V1, AnomalyC = land$V2 - base),
          "land.csv", row.names = FALSE)
