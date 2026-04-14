# load libraries
library(dplyr)
library(lubridate)
library(readr)

# read data
covid <- read_csv("data/raw/COVID19Cases_geoRegion.csv")

covid
