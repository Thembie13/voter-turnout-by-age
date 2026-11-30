#pacakges 
library(ipumsr)
library(dplyr)
library(survey)
library(ggplot2)
library(emmeans)

#data 
setwd("~/Desktop")
ddi <- read_ipums_ddi("cps_00001.xml")
data <- read_ipums_micro(ddi)

View(data)
names(data)
str(data)

# variables 
ipums_val_labels(data$VOTED)
ipums_val_labels(data$MONTH)
ipums_val_labels(data$CITIZEN)
ipums_val_labels(data$EDUC)
ipums_val_labels(data$RACE)
ipums_val_labels(data$HISPAN)
ipums_val_labels(data$FAMINC)


#important varaibles
table(data$YEAR)
summary(data$AGE)

#age grouping for dataset, changing to factors 
data_clean <- data %>% 
  mutate (
    age_group = case_when(
      AGE >= 18 & AGE <= 29 ~ "18-29", 
      AGE >= 30 & AGE <= 64 ~ "30-64", 
      AGE >= 65 ~ "65+",
      TRUE ~ NA_character_
    ),
    
    year = factor(YEAR),
    
    #control variables 
    educ = factor(EDUC),
    race = factor(RACE),
    hispan = factor(HISPAN),
    fam_inc = factor(FAMINC)
  ) %>%
  #drop old columns 
  select(-YEAR, -AGE, -EDUC, -RACE, -HISPAN, - FAMINC)

names(data_clean)

sum(is.na(data_clean)) #105556 

#age N/A - 1055
sum(is.na(data_clean$age_group))

#remove n/a from age group 
data_clean <- data_clean %>%
  filter(!is.na(age_group))

table(data_clean$year)
sum(is.na(data_clean$year))

#citizen - remove those not citizens 
#not citizens or not asked - 5, 9
data_clean <- data_clean %>% 
  filter(CITIZEN != 5)
data_clean <- data_clean %>% 
  filter(CITIZEN != 9)

#voted
data_clean <- data_clean %>%
  #keep only 1,2(did not vote, and voted respectively)
  filter(VOTED %in% c(1,2)) %>%
  mutate(
    #make binary, 0 for no, 1 for yes 
    voted = ifelse(VOTED == 2,1,0)
  ) %>%
  select(-VOTED)

names(data_clean)

#weights,  no 0 or neg 
#weights - adjust sample to accuractly mirror the real world
summary(data_clean$VOSUPPWT) 
summary(data_clean$WTFINL)
summary(data_clean$HWTFINL)

#do not need any wieght other than VOSUPPWT 
data_clean <- data_clean %>%
  select(-HWTFINL, -WTFINL)

#drop the columns with unnecessary id 
data_clean <- data_clean %>% 
  select(-SERIAL, -MONTH, -CPSID, -STATEFIP, -PERNUM, -CPSIDP, -CPSIDV)

#rename others 
data_clean <- data_clean %>%
  rename(vote_wt = VOSUPPWT, citizen = CITIZEN)


#final data_clean 
colSums(is.na(data_clean))
nrow(data_clean)
table(data_clean$year)
summary(data_clean)


#weight into data 
design <- svydesign(
  ids = ~1, #no cluster, every variable independent 
  weights = ~vote_wt,
  data = data_clean
)

turnout_summary <- svyby(
  formula = ~voted, 
  by = ~age_group + year, 
  design = design, 
  FUN = svymean, 
  na.rm = TRUE 
)

#older have higher rate, which makes sense 
turnout_summary

pdf("voter_turnout_by_age.pdf", width = 8, height = 5)

print(
  ggplot(turnout_summary, 
       aes(x = year, y = voted, color = age_group, group = age_group)) +
  geom_line() +
  geom_point(size = 3) +
  labs(
    title = "Voter Turnout by Age Group (2012-2024)", 
    x = "Presidential Election Year", 
    y = "Weighted Probability of Voting", 
    color = "Age Group"
  ) 
)

dev.off 

#logistic regression 
#age group only
model1 <- svyglm(
  voted ~ age_group, 
  design = design, 
  family = quasibinomial()
)
summary(model1)


#age and election 
model2 <- svyglm(
  voted ~ age_group + year,
  design = design,
  family = quasibinomial()
)
summary(model2)


#+education 
model3 <- svyglm(
  voted ~ age_group + year + educ,
  design = design,
  family = quasibinomial()
)
summary(model3)

#+race and ethinity 
model4 <- svyglm(
  voted ~ age_group + year + educ +
    race + hispan, 
  design = design,
  family = quasibinomial()
) 
summary(model4)

#+income
model5 <- svyglm(
  voted ~ age_group + year + educ + 
    race + hispan + fam_inc, 
  design = design, 
  family = quasibinomial()
)
summary(model5)

#age and year interaction 
model_6 <- svyglm(
  voted ~ age_group * year + educ + 
    race + hispan + fam_inc, 
  design = design, 
  family = quasibinomial()
)
summary(model_6)

#predicted probabilites 
predictions <- emmeans(
  model_6,
  ~ age_group * year,
  nuisance = c("educ", "fam_inc", "hispan", "race"), 
  type = "response"
)

#results
summary(predictions)

























