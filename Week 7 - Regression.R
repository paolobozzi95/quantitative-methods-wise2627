
#Data loading and cleaning

library(readxl)
library(dplyr)

df <- read_excel("C:/Users/bop33746/Dropbox/11 - Teaching/WiSe 2026-2027/QMH (WiSe 26-27) - Quantitative methods for historians/Data/df.xlsx")

credits <- read_excel("C:/Users/bop33746/Dropbox/11 - Teaching/WiSe 2026-2027/QMH (WiSe 26-27) - Quantitative methods for historians/Data/credit.xlsx")
credits <- credits %>%
  mutate(province = provincia,
         year = as.character(year))

unique(credits$year)

#left join
data <- left_join(df, credits, by = c("province", "year"))
               
data_1982 <- data %>%
  filter(year == 1983 | year == 1982)


#copy the credits for 1982 to 1981
#copy the credits for 1982 to 1983
data_1983 <- data %>%
  filter(year == 1982 | year == 1983) %>%
  group_by(province) %>%
  mutate(across(c(crediti_agevolati, credit_total),
                ~ if_else(year == 1983, first(.x[year == 1982]), .x))) %>%
  ungroup() %>%
  filter(year == 1983) %>%
  mutate(share_subsidy = crediti_agevolati / credit_total)

unique(data_1983$share_subsidy)   # should no longer be all NA



plot(data_1983$share_subsidy, data_1983$share_votes_DC,
     xlab = "Share of subsidised credit (1982)",
     ylab = "DC vote share (1983)")


library(ggplot2)

ggplot(data_1983, aes(x = share_subsidy, y = share_votes_DC)) +
  geom_point(size = 2.5, alpha = 0.7, colour = "#2c6e9e") +
  geom_smooth(method = "lm", se = FALSE, colour = "grey30", linewidth = 0.8) +
  labs(
    title = "Subsidised credit and DC vote share by province",
    x = "Share of subsidised credit in total credit (1982)",
    y = "DC vote share (1983)",
    caption = "Source: own elaboration on provincial data"
  ) +
  theme_classic(base_size = 12) +
  theme(panel.grid.minor = element_blank())

#Regression

library(fixest)

model <- feols(
          
          share_subsidy ~ share_votes_DC,
          
          data = data_1983)


summary(model)

#GDP


ggplot(data_1983, aes(x = GDP_percapita, y = share_subsidy)) +
  geom_point(size = 2.5, alpha = 0.7, colour = "#2c6e9e") +
  geom_smooth(method = "lm", se = FALSE, colour = "grey30", linewidth = 0.8) +
  theme_classic(base_size = 12) +
  theme(panel.grid.minor = element_blank())

#Regression

library(fixest)

model <- feols(
  
  share_subsidy*1000 ~ GDP_pc,
  
  data = data_1983)


summary(model)
