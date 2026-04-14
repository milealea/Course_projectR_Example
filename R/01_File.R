

library(labelled)
library(tidyverse)
library(readr)
library(usethis)
library(here)
library(gtsummary)

data1 <- read_csv(here("data", "raw", "insurance_with_date.csv"))
data2 <- read.csv(here("data", "raw", "insurance_with_date.csv"))

data_reformat <- data1 |>
  mutate(across(c(sex,region),as.factor),
         children2 = children < 2,
         smokes = (smoker == "yes"),
         date6m = date + months(6))
         


