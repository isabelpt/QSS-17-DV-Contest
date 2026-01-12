## Data Visualization (GOVT16-QSS17)
## Project 03
##
## Name: Isabel Prado-Tucker
## Date: 03/02/2025

# Initial settings --------------------------------------------------------
library(tidyverse)
library(ggthemes)
library(usmap)
library(zipcodeR)
library(rvest)

fig_h <- 8
fig_w <- 11
options(warn = -1)

# Functions ------------------------------------------------------------
# Function to read a CSV/TSV file
read_data <- function(filename, type = "csv") {
  path <- file.path("data", filename)
  if (type == "csv") {
    return(read_csv(path, show_col_types = FALSE))
  } else if (type == "tsv") {
    return(read_tsv(path, show_col_types = FALSE))
  }
}

# Function to geocode a ZIP code
geocode_zipcode <- function(zip) {
  result <- geocode_zip(zip)
  if (!is.null(result) & nrow(result) > 0) {
    return(c(lat = result %>% select(lat) %>% pull(), lon = result %>% select(lng) %>% pull()))
  }
  return(c(lat = NA, lon = NA))
}

# Function to process water contaminant data
process_contaminant_data <- function(states) {
  read_data("UCMR5_All.txt", "tsv") %>%
    filter(str_detect(Contaminant, "^PFO") & !is.na(AnalyticalResultValue)) %>%
    left_join(zipcodes, join_by(PWSID), relationship = "many-to-many") %>%
    left_join(zip_county, join_by(ZIPCODE == ZIP), relationship = "many-to-many") %>%
    filter(State %in% states & !is.na(ZIPCODE)) %>%
    group_by(STCOUNTYFP) %>%
    summarise(Value = mean(AnalyticalResultValue) * 1000, .groups = "drop") %>%
    rename(fips = STCOUNTYFP)
}

# Function to process violations data
process_violations <- function(states) {
  violations %>%
    left_join(water_systems, join_by(PWSID), relationship = "many-to-many") %>%
    left_join(zip_county, join_by(ZIP_CODE == ZIP), relationship = "many-to-many") %>%
    group_by(ZIP_CODE, STATE) %>%
    summarise(violations = n(), .groups = "drop") %>%
    filter(STATE %in% states & !is.na(ZIP_CODE)) %>%
    mutate(lat = geocode_zip(ZIP_CODE) %>% select(lat) %>% pull(),
           lon = geocode_zip(ZIP_CODE) %>% select(lng) %>% pull()) %>%
    filter(!is.na(lat) & !is.na(lon)) %>%
    select(lon, lat, "width" = violations) %>%
    usmap_transform(input_names = c("lon", "lat"))
}

# Function to plot the data
plot_water_quality <- function(df, viols, states) {
  plot_usmap(data = df,
             values = "Value",
             regions = "counties",
             include = states,
             linewidth = 0.3,
             color = "black") +
    scale_fill_continuous(limits = c(0, 22), breaks = seq(0, 20, 5), labels = c("<4", "5", "10", "15", "20"), 
                          low = "white", high = "red", na.value = "white", name = "Average PFOA/PFOS Levels (PPT) in 2023") +
    geom_sf(data = viols, mapping = aes(size = width), color = "blue", fill = "blue", alpha = 0.5) +
    scale_size_area(limits = c(0, 175), breaks = seq(0, 150, 75)) +
    theme(legend.position = "right",
          plot.caption = element_text(hjust = -2.5)) +
    labs(title = "Most California counties experience poor drinking water quality",
         subtitle = "Counties with PFOS/PFOA levels above EPA maximum level of 4 PPT and utilities with water quality violations",
         size = "Number of water quality violations per zipcode in 2024",
         caption = "Source: EPA Compliance and Enforcement History and Unregulated Contaminant Monitoring") +
    guides(size = guide_legend(reverse = TRUE))
}

# Prepare Data  --------------------------------------------------------
states <- c("CA")
zipcodes <- read_data("UCMR5_ZIPCodes.txt", "tsv") %>% 
  select(PWSID, ZIPCODE)
zip_county <- read_data("zip_county.csv")
violations <- read_data("SDWA_PN_VIOLATION_ASSOC.csv") %>% 
  select(PWSID)
systems <- read_data("SDWA_PUB_WATER_SYSTEMS.csv")

df <- process_contaminant_data(states)
water_systems <- systems %>%
  group_by(PWSID, ZIP_CODE) %>%
  summarise(n = n(), .groups = "drop") %>%
  filter(!is.na(ZIP_CODE))

viols <- process_violations(states)

# Figure ------------------------------------------------------------------
plot_water_quality(df, viols, states)
ggsave("figures/Figure1.pdf", width = fig_w, height = fig_h)