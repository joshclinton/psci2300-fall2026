# PSC 2300: Data and Politics I
# Session 23: Multiple Regression and Causal Regression
# Prof. Josh Clinton
# Vanderbilt University


# ---- 1. Setup ---------------------------------------------------------------

# Make sure the following are in the same folder and are named as follows:
#
# Session23_MultipleAndCausalRegression.R
# pandemic.csv
# socialpressure.csv
#
# Then choose Session > Set Working Directory > To Source File Location


# Load the tidyverse package.
library(tidyverse)


# ---- 2. The pandemic survey: read in the data -------------------------------

# Each row is one survey respondent.
# QPID: 1 = Democrat, 2 = Republican, 3 = Independent. Party: the same answer
# as text. Qvaxpersonal: 1 = vaccinated, 0 = not vaccinated.
# The FT_ variables are feeling thermometers from 0 to 100.
dat = read.csv("pandemic.csv")

glimpse(dat)

# Summary statistics about the respondents.
dat |>
  rename(Vax = Qvaxpersonal,
         WearMask = c_Masking,
         CovidDeath = KnowCovidDeath,
         TestPositive = Qtestedpositive,
         Age = age,
         Male = d_GenderMale,
         White = Race_White,
         Black = Race_Black,
         Hispanic = Qhispanic,
         Kids = Qkids,
         HealthCond = Qhealthcondition,
         BornAgain = Qbornagain) |>
  select(Vax,WearMask,TestPositive,CovidDeath,Age,Male,White,Black,Hispanic,Kids,HealthCond,BornAgain) |>
  summarise_all(mean,na.rm=TRUE)


# ---- 3. Average thermometer scores by group ---------------------------------

# By party.
dat |>
  group_by(Party) |>
  select(starts_with("FT_")) |>
  summarize_all(mean,na.rm=TRUE)

# By personal vaccination status.
dat |>
  drop_na(Qvaxpersonal) |>
  group_by(Qvaxpersonal) |>
  select(starts_with("FT_")) |>
  summarize_all(mean,na.rm=TRUE)

# Is partisanship a confounder? Percent vaccinated by party.
dat |>
  drop_na(Party) |>
  group_by(Party) |>
  summarize(PctVaccinated = mean(Qvaxpersonal,na.rm=TRUE))


# ---- 4. Multiple regression: partisanship and vaccination status ------------

# QPID is categorical (1, 2, 3), but this treats it as a number.
lm(FT_Vax ~ QPID + Qvaxpersonal,
   data = dat)

# What values does QPID take?
dat |> count(QPID)

# Make an indicator for Democrats and an indicator for Republicans.
dat = dat |>
  mutate(Democrat = if_else(Party == "Democrat",1,0),
         Republican = if_else(Party == "Republican",1,0))

# Check to make sure recoding worked
dat |>
  count(QPID,Party,Democrat,Republican)

lm(FT_Vax ~ Democrat + Republican + Qvaxpersonal,
   data = dat)


# ---- 5. Adding other factors -------------------------------------------------

# Feelings toward the vaccinated.
reg.ftvax = lm(FT_Vax ~ Democrat + Republican + Qvaxpersonal + Qhealthcondition + KnowCovidDeath,
   data = dat)

reg.ftvax

summary(reg.ftvax)

# Feelings toward the unvaccinated.
reg.ftunvax = lm(FT_Unvax ~ Democrat + Republican + Qvaxpersonal + Qhealthcondition + KnowCovidDeath,
   data = dat)

reg.ftunvax

reg.ftvax
reg.ftunvax


# ---- 6. Including lots of predictors ----------------------------------------

# The outcome is the difference in thermometer scores toward the vaccinated
# and the unvaccinated.

# Demographics.
reg.Demographics = lm(FT_Vax - FT_Unvax ~ Qkids + Qhealthcondition + Race_White + Race_Black + Qhispanic + d_GenderMale + age + SomeCollege + College + GradDegree,
          data=dat)

reg.Demographics

# Demographics plus vaccination status and personal experiences with the pandemic.
reg.DemographicsHeath = lm(FT_Vax - FT_Unvax ~ Qkids + Qhealthcondition + Race_White + Race_Black + Qhispanic + d_GenderMale + age + SomeCollege + College + GradDegree + Qfearneedles + Qvaxpersonal + Qtestedpositive + KnowCovidDeath + c_Masking,
          data=dat)

reg.DemographicsHeath

# Plus partisanship and "born again" status.
reg.DemographicsHeathPID = lm(FT_Vax - FT_Unvax ~ Qkids + Qhealthcondition + Race_White + Race_Black + Qhispanic + d_GenderMale + age + SomeCollege + College + GradDegree + Qfearneedles + Qvaxpersonal + Qtestedpositive + KnowCovidDeath + c_Masking + Qbornagain + Democrat + Republican,
          data=dat)

reg.DemographicsHeathPID


# ---- 7. Revisiting the social pressure experiment ---------------------------

# Each row is one voter.
# messages: Control, Civic Duty, Hawthorne, or Neighbors.
# primary2006: did the voter vote in the 2006 primary election? (1 = Yes, 0 = No)
social = read.csv("socialpressure.csv")

social |>
  count(messages)

# Average turnout in each group.
EstMeans = social |>
  group_by(messages) |>
  summarize(AvgTurnout = mean(primary2006,na.rm=TRUE))

EstMeans


# ---- 8. Regression as a difference of means ---------------------------------

# Make an indicator for each treatment. Control is the group left out.
social = social |>
  mutate(CivicDuty = if_else(messages == "Civic Duty",1,0),
         Hawthorne = if_else(messages == "Hawthorne",1,0),
         Neighbors = if_else(messages == "Neighbors",1,0))

# Check to make sure recoding worked
social |>
  count(messages,CivicDuty,Hawthorne,Neighbors)

summary(lm(primary2006 ~ CivicDuty + Hawthorne + Neighbors, data = social))
