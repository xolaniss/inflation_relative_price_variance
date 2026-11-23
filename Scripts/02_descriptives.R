# Description
# Descriptives table - Xolani Sibande October 2025
# Preliminaries -----------------------------------------------------------
# core
library(tidyverse)
library(readr)
library(readxl)
library(here)
library(lubridate)
library(xts)
library(broom)
library(glue)
library(scales)
library(kableExtra)
library(pins)
library(timetk)
library(uniqtag)
library(quantmod)
library(qs2)

# graphs
library(PNWColors)
library(patchwork)

# eda
library(psych)
library(DataExplorer)
library(skimr)

# econometrics
library(tseries)
library(strucchange)
library(vars)
library(urca)
library(mFilter)
library(car)

# Parallel processing
library(furrr)
library(parallel)
library(tictoc)

# Functions ---------------------------------------------------------------
source(here("Functions", "fx_plot.R"))
source(here("Functions", "desc_stats.R"))

# Import -------------------------------------------------------------
price_data_tbl <- read_rds(here("Outputs", "artifacts_price_data.rds")) |> pluck(1,1)
rpd_tbl <- read_rds(here("Outputs", "artifacts_rpd_measures.rds")) |> pluck(1)

# Descriptive statistics -----------------------------------------------------------------
# CPI categories, headline and core inflation
category_stats_tbl <- price_data_tbl |> 
  pivot_longer(cols = -Date, names_to = "Goods category", values_to = "inflation_rate") |> 
  filter(!`Goods category` %in% c("rvp", "headline_inflation")) |> 
  desc_stats()

# Relative price dispersion (RPD) as its own row
rpd_stats_tbl <- rpd_tbl |> 
  transmute(`Goods category` = "Relative Price Dispersion (RPD)", inflation_rate = rpd) |> 
  desc_stats()

desc_stats_tbl <- bind_rows(category_stats_tbl, rpd_stats_tbl)

# Export ---------------------------------------------------------------
artifacts_descriptives <- list (
  desc_stats_tbl = desc_stats_tbl
)

write_rds(artifacts_descriptives, file = here("Outputs", "artifacts_descriptives.rds"))


