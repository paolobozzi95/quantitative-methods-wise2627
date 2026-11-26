
#Data loading and cleaning

library(readxl)
library(dplyr)

df <- read_excel("C:/Users/bop33746/Dropbox/11 - Teaching/WiSe 2026-2027/QMH (WiSe 26-27) - Quantitative methods for historians/Data/df.xlsx")

credits <- read_excel("C:/Users/bop33746/Dropbox/11 - Teaching/WiSe 2026-2027/QMH (WiSe 26-27) - Quantitative methods for historians/Data/credit.xlsx")
credits <- credits %>%
  mutate(province = provincia,
         year = as.character(year))


#left join
data <- left_join(df, credits, by = c("province", "year"))
                