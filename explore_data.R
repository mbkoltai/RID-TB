# explore data

library(haven)

LTBITesting <- read_dta("data/Dx/Data/final_data/LTBITesting.dta")

View(LTBITesting %>% filter(if_any(contains("time"), ~ nchar(.) > 0)))