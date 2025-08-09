#Create Table One

####Load Packages####
library(dplyr)
library(tidyr)
library(janitor)
################################################################
# load and clean data

#setwd("~/Dropbox/Research/Byron_Cohen/outcome/")
setwd("/Users/byroncohen/OneDrive - Harvard University/WHA Documents (V2)/2018 Research Study UCSD/Gulu Water Study Github Repository Clone Version 6_12_2021")
dat <- read.csv("data_raw/WHA_7_19_2020.csv")

# sort out column names
dat <- dat %>% clean_names()

# sort out dates
dat <- dat %>%
  mutate(dateofvisit2 = mdy(dat$dateofvisit2),
         date = dateofvisit2,
         dayofyear = yday(date)) %>%
  arrange(dayofyear)

# convert strings to factors
facVars <- as.character(quote(c( 
  watersourcetype2, # 8
  watersourcetype, # 16
  division, # 8
  parish, # 51
  villagetown, # 76
  sampletaken, # 2
  topography, # 3
  landcover_un_developedor_developed, # 2
  temp_c, # 60
  functional_v1, # 2
  knownfunctionalproblem, # 2
  x1_1subcounty, # 4
  x1_1subcounty, # 4
  x1_9_positionrespond, # 8
  x2_1_responsible, # 10
  x2_2_a_caretaker, # 2
  x2_2_b_caretakerpaid, # 2
  x2_4wuc_admin, # 1
  x2_4wu_cfeecollect, # 1
  x2_4wu_cfinmgmt, # 1
  x2_4wu_ctechnical, # 1
  x2_6_meetsched, # 3
  x2_9_meetminutes, # 2
  x2_10_minutesviewed, # 4
  x2_11_wu_cpay80, # 2
  x2_12_a_pubmeet, # 2
  x2_13_a_meetaccount, # 2
  x3_1_a_functional, # 2
  x3_1_b_openallday, # 2
  x3_1_c_opentimes, # 2
  x3_1_d_primaryuse, # 5
  x3_4_a_breaklastyear, # 2
  x3_4_b_breaklast2weeks, # 2
  x3_6_enoughwater, # 2
  x4_0_yearbuilt, # 39
  x4_3_a_authorizedlist, # 2
  x4_3_c_updateduserlist, # 2
  x4_3_d_listshown, # 4
  x4_4_feecollectionsystem, # 2
  x4_5_feeregular, # 2
  x4_6_b_percentfeesother, # 0
  x4_6_b_percentfeesdontknow, # 0
  x4_11_a_feecollectrecords, # 2
  x4_11_b_feerecordsshown, # 5
  x4_12_reactive, # 5
  x4_14_a_finmgmtrecords, # 2
  x4_14_b_namenumber, # 8
  x4_15_savingsstorage, # 6
  x4_17_plan_oand_m, # 2
  x4_18_enoughfundsrepair, # 2
  x4_19_personrepair, # 2
  x4_20_persontrained, # 2
  x5_1_a_facilitator, # 2
  x5_1_c_whofacilitated, # 4
  x5_2_a_od_fdeclaration, # 3
  x6_1_irritated, # 3
  x6_2_trustworthy, # 3
  x6_3_interviewquality, # 3
  ttcge1, # 2
  ttcge10, # 2
  ttcge50, # 2
  ttcge100, # 2
  ttcge125, # 2
  unmanaged # 2
)))[-1]

#Create TTC thresholds
dat$ttc_11 <- factor(ifelse(dat$ttc >= 11, 1, 0))
dat$ttc_101 <- factor(ifelse(dat$ttc >= 101, 1, 0))
###Recode categorical variables###

#Water Source Type
dat$Water_source_type<-dat$watersourcetype2
dat$Water_source_type<- ifelse(dat$Water_source_type == 1, "1_Borehole_with_handpump", ifelse(dat$Water_source_type == 2, "2_Borehole_with_mechanical_pump", ifelse(dat$Water_source_type == 3, "3_Open_dug_well", ifelse(dat$Water_source_type == 4, "4_Dug_well_with_handpump", ifelse(dat$Water_source_type == 5, "5_Protected_spring", ifelse(dat$Water_source_type == 6, "6_Unprotected_spring",ifelse(dat$Water_source_type == 7, "7_Rainwater_harvest_tank",ifelse(dat$Water_source_type == 8, "8_Household_water_storage_container", NA))))))))
#Subcounty
dat$Subcounty<- ifelse(dat$x1_1subcounty ==1, "Laroo", ifelse(dat$x1_1subcounty==2, "Pece", ifelse(dat$x1_1subcounty==3,"Layibi", ifelse(dat$x1_1subcounty==4, "Bar_Dege", NA))))
dat$Subcounty
table(dat$Subcounty, useNA = "always")
table(dat$x1_1subcounty, useNA = "always")
#Risk Of Contamination Score
dat$Risk_of_contamination_score<- dat$riskofcontamination10
#Land Cover Undeveloped?
dat$Land_Cover_Undeveloped<- dat$landcover_un_developedor_developed
#Water Source Management
dat$Responsible_Manager<- dat$x2_1_responsible
dat$Responsible_Manager<- ifelse(dat$x2_1_responsible==1, "1_Church_or_mosque", ifelse(dat$x2_1_responsible==2, "2_Water_User_Committee", ifelse(dat$x2_1_responsible==3, "3_Health_center", ifelse(dat$x2_1_responsible==4, "4_Municipality", ifelse(dat$x2_1_responsible==5, "5_NGO", ifelse(dat$x2_1_responsible==6, "6_Private_Owner", ifelse(dat$x2_1_responsible==7, "7_Other", ifelse(dat$x2_1_responsible==8, "8_No_One", ifelse(dat$x2_1_responsible==9, "9_School", ifelse(dat$x2_1_responsible==10, "Don't Know", NA))) )))))))
#Caretaker
dat$Caretaker<- dat$x2_2_a_caretaker
#Functionality
dat$Functional<-dat$functionalinferred
#Primary Use
dat$Primary_Usage<- dat$x3_1_d_primaryuse
dat$Primary_Usage<- ifelse(dat$x3_1_d_primaryuse==0, "0_Residential_households_regular_use", ifelse(dat$x3_1_d_primaryuse==1, "1_Irregular_use_by_transient_persons", ifelse(dat$x3_1_d_primaryuse==2, "2_Both", ifelse(dat$x3_1_d_primaryuse==3, "3_Other", ifelse(dat$x3_1_d_primaryuse==4,"4_Don't_Know", NA)))))
#Length of Breakdown
dat$Length_of_breakdown<- dat$x3_3_a_lengthbreakdown
#Produces Enough Water Year Round
dat$Enough_water_year_round<- dat$x3_6_enoughwater
#Number of Regular User Households
dat$Regular_user_hhs<- dat$x4_2_regularuserhhs
#Authorized User List
dat$Authorized_user_list<- dat$x4_3_a_authorizedlist
#Fee Collection System
dat$Fee_collection_system<- dat$x4_4_feecollectionsystem
#Plan For Operation & Maintenance
dat$Plan_OandM<- dat$x4_17_plan_oand_m
#Enough Funds For Repairs
dat$Enough_repair_funds<- dat$x4_18_enoughfundsrepair
#Designated Person For Repairs
dat$Designated_person_for_repairs<-dat$x4_19_personrepair
#Designated Repairperson Trained
dat$Designated_person_trained<- dat$x4_20_persontrained
#TTC
dat$TTC<- dat$ttc
dat$TTC_11<- dat$ttc_11
dat$TTC_101<- dat$ttc_101
#Distance From Town Center
dat$Distance_town_center_m<- dat$prox_tc
#Distance from Marshland
dat$Distance_marshland_m<- dat$proxmarsh

## tableone package itself
library(tableone)

## Vector of variables to summarize
myVars <- c("Water_source_type", "Subcounty", "Risk_of_contamination_score", "Land_Cover_Undeveloped", "Responsible_Manager", "Caretaker", "Functional",
             "Primary_Usage", "Length_of_breakdown", "Enough_water_year_round", "Regular_user_hhs", "Authorized_user_list", "Fee_collection_system",
            "Plan_OandM", "Enough_repair_funds", "Designated_person_for_repairs", "Designated_person_trained", "TTC","TTC_11", "TTC_101","Distance_town_center_m","Distance_marshland_m")
## Vector of categorical variables that need transformation
catVars <- c("Water_source_type", "Subcounty", "Land_Cover_Undeveloped", "Responsible_Manager",
             "Caretaker", "Functional",  "Primary_Usage", "Enough_water_year_round", "Authorized_user_list", "Fee_collection_system", "Plan_OandM", "Enough_repair_funds", "Designated_person_for_repairs", "Designated_person_trained","TTC_11", "TTC_101")
## Create a TableOne object
tab1 <- CreateTableOne(vars = myVars, data = dat, factorVars = catVars)
#Create A Printed TableOne object
TableOne<- print(tab1)
#Export it
write.csv(TableOne, file = "Table_One.csv")


####Crosstabs functionality X water source type####
library(dplyr)
library(janitor)

#Drop uneccessary rows
dat <- dat %>% 
  filter(!(watersourcetype2 %in% c(7, 8)))     # keep rows that are NOT 7 or 8

# ── 0.  (Optional) Clean functional_v1 exactly as before ───────────
dat <- dat |>
  mutate(
    functional_v1 = if_else(is.na(functional_v1), 0, functional_v1),
    functional_v1 = factor(
      functional_v1,
      levels = c(1, 0),
      labels = c("Functional", "Non-functional")
    )
  )

# ── 1A.  Water-source type  ➜  functionality  (counts + %) ─────────
ws_by_fun <- tabyl(dat, Water_source_type, functional_v1) |>
  adorn_totals("row") |>            # “Total” row (optional)
  adorn_percentages("row") |>       # convert to row-wise proportions
  adorn_pct_formatting(digits = 1) |> # “55.6%” instead of 0.556
  adorn_ns(position = "rear")       # add counts in parentheses

ws_by_fun            # e.g. "55.6% (10)"
write.csv(ws_by_fun, file = "WS_type_by_funct.csv")


# ── 1B.  Functionality  ➜  water-source type  (counts + %) ─────────
fun_by_ws <- tabyl(dat, functional_v1, Water_source_type) |>
  adorn_totals("row") |>
  adorn_percentages("row") |>
  adorn_pct_formatting(digits = 1) |>
  adorn_ns(position = "rear")

fun_by_ws

