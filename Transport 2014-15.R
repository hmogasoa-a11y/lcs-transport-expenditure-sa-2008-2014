library(haven); library(dplyr)

lcs14 <- read_dta("lcs-2014-2015-total-v1.dta")

# Show all variable names alphabetically so we can spot them fast
names(lcs14) %>% sort()

#So Value is spend on that item. We have to sum all 07* rows per UQNO to get total transport.

library(haven); library(dplyr)

lcs14 <- read_dta("lcs-2014-2015-total-v1.dta")

# 1. Sum to household level: Transport vs Total
lcs_hh <- lcs14 %>%
  group_by(UQNO, hholds_wgt, hhsize) %>%
  summarise(
    exp_trans = sum(Value[MainGroup == 7], na.rm = TRUE),   # All transport
    totexp    = sum(Valueannualized_adj, na.rm = TRUE),     # Total annualised spend
    .groups = "drop"
  ) %>%
  mutate(
    trans_share = exp_trans / totexp * 100,
    trans_share = ifelse(trans_share > 100 | trans_share < 0 | !is.finite(trans_share), NA, trans_share)
  )

# Check it worked
summary(lcs_hh$trans_share)

#It’s valueannualized_adj with a lowercase v. Not Valueannualized_adj.
library(haven); library(dplyr)

lcs14 <- read_dta("lcs-2014-2015-total-v1.dta")

lcs_hh <- lcs14 %>%
  group_by(UQNO, hholds_wgt, hhsize) %>%
  summarise(
    exp_trans = sum(Value[MainGroup == 7], na.rm = TRUE), # Transport = MainGroup 7
    totexp = sum(valueannualized_adj, na.rm = TRUE), # lowercase v
    .groups = "drop"
  ) %>%
  mutate(
    trans_share = exp_trans / totexp * 100,
    trans_share = ifelse(trans_share > 100 | trans_share < 0 |!is.finite(trans_share), NA, trans_share)
  )

summary(lcs_hh$trans_share)

#Checking what MainGroup actually looks like
lcs14 %>% 
  count(MainGroup, sort = TRUE) %>% 
  head(20)

# So MainGroup is a labelled numeric, not character.That’s why MainGroup == "07" gave 0s. R saw it as a labelled class from haven.
lcs_hh <- lcs14 %>%
  group_by(UQNO, hholds_wgt, hhsize) %>%
  summarise(
    exp_trans = sum(Value[MainGroup == 7], na.rm = TRUE),  # 7 not "07"
    totexp = sum(valueannualized_adj, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    trans_share = exp_trans / totexp * 100,
    trans_share = ifelse(trans_share > 100 | trans_share < 0 |!is.finite(trans_share), NA, trans_share)
  )

summary(lcs_hh$trans_share)

#Checking which Value column has transport money.
lcs14 %>%
  filter(MainGroup == 7) %>%
  summarise(
    Value = sum(Value, na.rm = TRUE),
    ValueDiary = sum(ValueDiary, na.rm = TRUE),
    ValueMain = sum(ValueMain, na.rm = TRUE),
    Value_adj = sum(Value_adj, na.rm = TRUE)
  )
#So 2014 LCS puts all recall transport spend in ValueMain, not Value.
library(haven); library(dplyr)

lcs14 <- read_dta("lcs-2014-2015-total-v1.dta")

lcs_hh <- lcs14 %>%
  group_by(UQNO, hholds_wgt, hhsize, province_code) %>%
  summarise(
    exp_trans = sum(ValueMain[MainGroup == 7], na.rm = TRUE),  # Key change
    totexp    = sum(valueannualized_adj, na.rm = TRUE),        # Total annualised spend
    .groups = "drop"
  ) %>%
  mutate(
    trans_share = exp_trans / totexp * 100,
    trans_share = ifelse(trans_share > 100 | trans_share < 0 |!is.finite(trans_share), NA, trans_share)
  )

summary(lcs_hh$trans_share)

#Successful: now Getting the national weighted average for 2014
wtd_mean_2014 <- weighted.mean(lcs_hh$trans_share, lcs_hh$hholds_wgt, na.rm = TRUE)
wtd_mean_2014

#Now for 2008
library(haven); library(dplyr)

lcs08 <- read_dta("LCS 2008-2009 Total LCS_v1.dta") # note the spaces in filename

lcs08_hh <- lcs08 %>%
  group_by(UQNO, hholds_wgt, hhsize, province_code) %>%
  summarise(
    exp_trans = sum(ValueMain[MainGroup == 7], na.rm = TRUE), # transport
    totexp    = sum(valueannualized_adj, na.rm = TRUE),       # total annualised 
    .groups = "drop"
  ) %>%
  mutate(
    trans_share = exp_trans / totexp * 100,
    trans_share = ifelse(trans_share > 100 | trans_share < 0 |!is.finite(trans_share), NA, trans_share)
  )

wtd_mean_2008 <- weighted.mean(lcs08_hh$trans_share, lcs08_hh$hholds_wgt, na.rm = TRUE)
wtd_mean_2008

#2008 uses different variable names. 2014 has hholds_wgt, hhsize, province_code. 2008 doesn’t.
#Checking 2008 variable names

names(lcs08)
#Key differences vs 2014: 
#weight not hholds_wgt 
#province not province_codeMainadjusted = ValueMain in 2014
#Valueadjusted = valueannualized_adj in 2014No hhsize in this file. 
# dropping it.

lcs08_hh <- lcs08 %>%
  group_by(UQNO) %>% 
  summarise(
    exp_trans = sum(Mainadjusted[COICOP >= 700 & COICOP < 800], na.rm = TRUE), # Transport = COICOP 7xx
    totexp    = sum(Valueadjusted, na.rm = TRUE),                              # Total annualised 
    wgt       = first(weight),                                                 # 2008 weight
    .groups = "drop"
  ) %>%
  mutate(
    trans_share = exp_trans / totexp * 100,
    trans_share = ifelse(trans_share > 100 | trans_share < 0 |!is.finite(trans_share), NA, trans_share)
  )

wtd_mean_2008 <- weighted.mean(lcs08_hh$trans_share, lcs08_hh$wgt, na.rm = TRUE)
wtd_mean_2008

#So COICOP coding is different in 2008. Attempting to diagnose it.
#Checking what COICOP codes actually exist for Transport in 2008.

lcs08 %>% 
  filter(Mainadjusted > 0) %>%
  count(COICOP, sort = TRUE) %>%
  head(30)
#Checking if transport is coded as 07xx instead of 7xx
lcs08 %>%
  filter(COICOP >= 7 & COICOP < 8) %>%
  summarise(n_rows = n(), sum_Mainadjusted = sum(Mainadjusted, na.rm=TRUE))

#Checking what columns actually have transport money.
lcs08 %>% 
  summarise(across(c(Valuediary, Valuemain, Diaryadjusted, Mainadjusted, Valueadjusted), 
                   ~sum(.x, na.rm=TRUE)))lcs08 %>% 
  
  #now attempting to run a coorect code for 7 digit COICOP
  lcs08_hh <- lcs08 %>%
  group_by(UQNO) %>% 
  summarise(
    exp_trans = sum(Mainadjusted[floor(COICOP/1000000) == 7], na.rm = TRUE), # 7,000,000 to 7,999,999 = Transport
    totexp    = sum(Valueadjusted, na.rm = TRUE),                            
    wgt       = first(weight),                                                 
    .groups = "drop"
  ) %>%
  mutate(
    trans_share = exp_trans / totexp * 100,
    trans_share = ifelse(trans_share > 100 | trans_share < 0 |!is.finite(trans_share), NA, trans_share)
  )

wtd_mean_2008 <- weighted.mean(lcs08_hh$trans_share, lcs08_hh$wgt, na.rm = TRUE)
wtd_mean_2008

#Final Results: wtd_mean_2014
[1] 4.926676
# wtd_mean_2008
[1] 4.296717

#Now lets find out what was the cause of these results.
# 2008 Split
lcs08_split <- lcs08 %>%
  group_by(UQNO) %>%
  summarise(
    trans_71 = sum(Mainadjusted[floor(COICOP/100000) == 71], na.rm = TRUE), # Vehicles
    trans_72 = sum(Mainadjusted[floor(COICOP/100000) == 72], na.rm = TRUE), # Operation/Fuel
    trans_73 = sum(Mainadjusted[floor(COICOP/100000) == 73], na.rm = TRUE), # Services/Taxis
    totexp = sum(Valueadjusted, na.rm = TRUE),
    wgt = first(weight),
    .groups = "drop"
  ) %>%
  mutate(across(starts_with("trans_"), ~.x / totexp * 100,.names = "share_{.col}"))

wtd_2008 <- summarise(lcs08_split,
                      across(starts_with("share_trans_"), ~weighted.mean(.x, wgt, na.rm=TRUE))
)
#2014 Split
lcs14_split <- lcs14 %>%
  group_by(UQNO) %>%
  summarise(
    trans_71 = sum(valueannualized_adj[MainGroup == 7 & CoicopType >= 71 & CoicopType < 72], na.rm = TRUE),
    trans_72 = sum(valueannualized_adj[MainGroup == 7 & CoicopType >= 72 & CoicopType < 73], na.rm = TRUE),
    trans_73 = sum(valueannualized_adj[MainGroup == 7 & CoicopType >= 73 & CoicopType < 74], na.rm = TRUE),
    totexp = sum(valueannualized_adj, na.rm = TRUE),
    wgt = first(hholds_wgt),
    .groups = "drop"
  ) %>%
  mutate(across(starts_with("trans_"), ~.x / totexp * 100,.names = "share_{.col}"))

wtd_2014 <- summarise(lcs14_split,
                      across(starts_with("share_trans_"), ~weighted.mean(.x, wgt, na.rm=TRUE))
)

#show results of code above.
wtd_2008
wtd_2014

#Running diagnosis on 2014 code
lcs14 %>%
  mutate(MainGroup = as.numeric(MainGroup), CoicopType = as.numeric(CoicopType)) %>%
  filter(MainGroup == 7) %>%
  count(CoicopType, sort = TRUE) %>%
  head(20)

# there is a bug, CoicopType = 1 for ALL 58,673 transport rows. 
# So 2014’s COICOP isn’t at the 2-digit 71/72/73 level in CoicopType. 
# StatsSA put the full 5/7-digit code somewhere else.

# attempting to find where the real COICOP codes are.
names(lcs14)[grep("coicop", names(lcs14), ignore.case = TRUE)]

#Coicop is the answer. 
#CoicopType = 1 was useless. Coicop is the full 5/7-digit COICOP code like 2008.

#Conirming the codes.
lcs14 %>%
  mutate(MainGroup = as.numeric(MainGroup), Coicop = as.numeric(Coicop)) %>%
  filter(MainGroup == 7) %>%
  distinct(Coicop) %>%
  arrange(Coicop) %>%
  head(20)

# using this exact 2014 split
wtd_2014 <- lcs14 %>%
  mutate(
    MainGroup = as.numeric(MainGroup), 
    Coicop = as.numeric(Coicop),
    division = floor(Coicop/100000)  # 71xxx -> 71, 72xxx -> 72, 73xxx -> 73
  ) %>%
  filter(MainGroup == 7) %>%
  summarise(
    share_trans_71 = 100 * sum(valueannualized_adj[division == 71], na.rm = TRUE) / sum(valueannualized_adj, na.rm = TRUE),
    share_trans_72 = 100 * sum(valueannualized_adj[division == 72], na.rm = TRUE) / sum(valueannualized_adj, na.rm = TRUE),
    share_trans_73 = 100 * sum(valueannualized_adj[division == 73], na.rm = TRUE) / sum(valueannualized_adj, na.rm = TRUE)
  )

# now checking results
wtd_2014

lcs14 %>%
  mutate(MainGroup = as.numeric(MainGroup)) %>%
  summarise(
    total_trans_share = 100 * sum(valueannualized_adj[MainGroup == 7], na.rm = TRUE) / sum(valueannualized_adj, na.rm = TRUE)
  )

#Converting to % of total expenditure so we can compare properly.
wtd_2014_abs <- wtd_2014 * 5.34 / 100
wtd_2014_abs

#mismatch explained
#4.93% = Average household share. 
#Take each household’s % transport, then average across households using hholds_wgt. 
#Big spenders don’t dominate.5.34% = Share of national expenditure. Pool all rands together first, then take %. Rich/big households dominate here.

# This gives you both totals + both splits using Method 2 = aggregate, so 2008 vs 2014 are comparable:

library(dplyr); library(haven)

# 2014
lcs14 <- read_dta("lcs-2014-2015-total-v1.dta")
res14 <- lcs14 %>%
  mutate(MainGroup = as.numeric(MainGroup), Coicop = as.numeric(Coicop), div = floor(Coicop/100000)) %>%
  summarise(
    total = 100*sum(valueannualized_adj[MainGroup==7], na.rm=T)/sum(valueannualized_adj, na.rm=T),
    s71 = 100*sum(valueannualized_adj[MainGroup==7 & div==71], na.rm=T)/sum(valueannualized_adj, na.rm=T),
    s72 = 100*sum(valueannualized_adj[MainGroup==7 & div==72], na.rm=T)/sum(valueannualized_adj, na.rm=T),
    s73 = 100*sum(valueannualized_adj[MainGroup==7 & div==73], na.rm=T)/sum(valueannualized_adj, na.rm=T)
  ) %>% mutate(year=2014, .before=1)

# 2008 
lcs08 <- read_dta("LCS 2008-2009 Total LCS_v1.dta")
res08 <- lcs08 %>%
  summarise(
    total = 100*sum(Mainadjusted[floor(COICOP/1000000)==7], na.rm=T)/sum(Valueadjusted, na.rm=T),
    s71 = 100*sum(Mainadjusted[floor(COICOP/100000)==71], na.rm=T)/sum(Valueadjusted, na.rm=T),
    s72 = 100*sum(Mainadjusted[floor(COICOP/100000)==72], na.rm=T)/sum(Valueadjusted, na.rm=T),
    s73 = 100*sum(Mainadjusted[floor(COICOP/100000)==73], na.rm=T)/sum(Valueadjusted, na.rm=T)
  ) %>% mutate(year=2008, .before=1)

bind_rows(res08, res14)

#Adding a Transport Burden by Income Decile chart.

#Hypothesis test: Did the poor get hit harder by transport costs? 
#Is 73 Services regressive vs 71 Vehicles progressive?

library(dplyr); library(haven); library(ggplot2)

# -------- 2014 Deciles --------
lcs14 <- read_dta("lcs-2014-2015-total-v1.dta") %>%
  mutate(MainGroup = as.numeric(MainGroup), Coicop = as.numeric(Coicop), div = floor(Coicop/100000))

res14_dec <- lcs14 %>%
  group_by(decile = expenditure_decile) %>%
  summarise(
    total = 100*sum(valueannualized_adj[MainGroup==7], na.rm=T)/sum(valueannualized_adj, na.rm=T),
    s71 = 100*sum(valueannualized_adj[MainGroup==7 & div==71], na.rm=T)/sum(valueannualized_adj, na.rm=T),
    s72 = 100*sum(valueannualized_adj[MainGroup==7 & div==72], na.rm=T)/sum(valueannualized_adj, na.rm=T),
    s73 = 100*sum(valueannualized_adj[MainGroup==7 & div==73], na.rm=T)/sum(valueannualized_adj, na.rm=T),
    year = 2014
  )

# -------- 2008 Deciles --------
lcs08 <- read_dta("LCS 2008-2009 Total LCS_v1.dta")

res08_dec <- lcs08 %>%
  mutate(decile = expedicile) %>% # 2008 uses expedicile
  group_by(decile) %>%
  summarise(
    total = 100*sum(Mainadjusted[floor(COICOP/1000000)==7], na.rm=T)/sum(Valueadjusted, na.rm=T),
    s71 = 100*sum(Mainadjusted[floor(COICOP/100000)==71], na.rm=T)/sum(Valueadjusted, na.rm=T),
    s72 = 100*sum(Mainadjusted[floor(COICOP/100000)==72], na.rm=T)/sum(Valueadjusted, na.rm=T),
    s73 = 100*sum(Mainadjusted[floor(COICOP/100000)==73], na.rm=T)/sum(Valueadjusted, na.rm=T),
    year = 2008
  )

deciles <- bind_rows(res08_dec, res14_dec) %>% mutate(year = factor(year))

# -------- Figure 1: Total Transport Burden by Decile --------
ggplot(deciles, aes(x = decile, y = total, group = year, color = year)) +
  geom_line(linewidth = 1.1) + geom_point(size = 2) +
  labs(title = "Transport Expenditure Share by Income Decile", 
       subtitle = "LCS 2008 vs 2014 | % of total household expenditure",
       x = "Expenditure Decile: 1=Poorest, 10=Richest", y = "% of Total Expenditure") +
  theme_minimal()

# -------- Figure 2: Stacked by Division for 2014 --------
library(tidyr)
deciles_14_long <- res14_dec %>% 
  select(decile, s71, s72, s73) %>% 
  pivot_longer(-decile, names_to="div", values_to="share")

ggplot(deciles_14_long, aes(x = decile, y = share, fill = div)) +
  geom_col() +
  labs(title = "2014 Transport Burden: Composition by Decile",
       x = "Expenditure Decile", y = "% of Total Expenditure", fill = "COICOP Division")
print(deciles, n = 20)

# CALCULATING THE TOTAL TRANSPORT SHARE
deciles <- deciles %>%
  mutate(transport_share = 100 * (s71 + s72 + s73) / total)

res08_dec <- deciles %>% filter(year == 2008) %>% select(decile, share_2008 = transport_share)
res14_dec <- deciles %>% filter(year == 2014) %>% select(decile, share_2014 = transport_share)

table2 <- left_join(res08_dec, res14_dec, by="decile") %>%
  mutate(change_pp = share_2014 - share_2008)

print(table2, n=20)

# Fixing an error in the last line. 
# total is the transport share. Don't divide 

# We already have 'total' = transport share. Just rename it
res08_dec <- res08_dec %>% select(decile, share_2008 = total)
res14_dec <- res14_dec %>% select(decile, share_2014 = total)

table2 <- left_join(res08_dec, res14_dec, by="decile") %>%
  mutate(change_pp = share_2014 - share_2008)

print(table2, n=20)

# Still failed, running fresh code
library(dplyr)

# Rebuild from your deciles dataframes
res08_dec <- deciles %>% filter(year == 2008) %>% select(decile, share_2008 = total)
res14_dec <- deciles %>% filter(year == 2014) %>% select(decile, share_2014 = total)

table2 <- left_join(res08_dec, res14_dec, by="decile") %>%
  mutate(change_pp = share_2014 - share_2008)

print(table2, n=10)