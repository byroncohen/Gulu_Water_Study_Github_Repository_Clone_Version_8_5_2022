
options(scipen=20)

################################################################
# load and install binary packages

ipak <- function(pkg){
  new.pkg <- pkg[!(pkg %in% installed.packages()[, "Package"])]
  if(length(new.pkg)) install.packages(new.pkg, dependencies = TRUE)
  sapply(pkg, require, character.only = TRUE)
}

packages <- c("janitor", "lubridate", "tidyverse", "dplyr", "readxl", "knitr","kableExtra","gmodels", "psych" )

ipak(packages)

# Load and Clean data
################################################################

setwd("/Users/byroncohen/OneDrive - Harvard University/WHA Documents (V2)/2018 Research Study UCSD/Gulu Water Study Github Repository Clone Version 8_5_2022")

#Part 1: Combine water source data with Parish SES data 

SAP_Northern_SES_Data_2014_reduced <- read_excel("/Users/byroncohen/OneDrive - Harvard University/WHA Documents (V2)/2018 Research Study UCSD/Data Analysis/Parish SES Data/SAP_Northern_SES_Data_2014_reduced.xlsx", sheet = "Combined")
#rename data
SES<-SAP_Northern_SES_Data_2014_reduced
rm(SAP_Northern_SES_Data_2014_reduced)

#subset the SES data to just include rows that are Gulu County or Koro SubCounty, Ongako Subcounty, or Bungatira Subcounty and Laroo parish

SES<- subset(SES[SES$County== "Gulu Municipality" | SES$Subcounty== "Koro"| SES$Subcounty=="Ongako" |  SES$Subcounty=="Bungatira" & SES$Parish=="Laroo",])


#Create inverses of selected variables
SES$Pcthhnotsubsistencefarm<- 100-SES$Pcthhsubsistencefarm
SES$Pcthhall5upeat2ormoremealsday <- 100-SES$Pcthhall5upeatlessthan2mealsday

#Define the list of variables that will comprise the neighborhood SES index
vars<-c("Pcthhnotsubsistencefarm", "Pcthhall5upeat2ormoremealsday", "Pctwanysanitationaccess","Pcthhproperlydisposewaste","Pctpermanentfloor", "Pctpermanentwall", "Pctpermanentroof", "Pctelectricitymainlightsource", "Pctowntelevision", "Pctownradio", "Pctownbicycle")
vars
#Create a subset of the data that includes only those variables, and only complete cases (excluding missing values)
SES.sub<-subset(SES[,vars], complete.cases(SES[,vars]))

#I have used the variance covariance matrix decomposition, and 
#rotated factor loadings using varimax.The first principal component
#explains the largest proportion of the total variance and it is 
#used as the wealth index to represent the household's wealth.

prn<-psych::principal(SES[,vars], rotate="varimax", nfactors=3,covar=T, scores=TRUE) #Create principal component matrix with three factors
prn$scores #Show principal-component matrix
SES$wealthindex=prn$scores[,1] #Create new variable in SES called wealthmatrix made up of first column of the 

#principal-component matrix, which is the first principal-component
summary(prn)

#show principal component loadings
prn$loadings
#show principal component scores
prn$scores

#Open the water source data with the location data, rename it to dat
Join_Features_to_WHA_7_19_2020 <- read.csv("~/OneDrive - Harvard University/WHA Documents (V2)/2018 Research Study UCSD/Data Analysis/Parish SES Data/Join_Features_to_WHA_7_19_2020.csv")
dat<-Join_Features_to_WHA_7_19_2020
rm(Join_Features_to_WHA_7_19_2020)

#Rename the enumerator-tagged location variables to avoid confusion with the GPS-based location variables
dat<-dplyr::rename (dat, enumeratordivision= Division)
dat<- dplyr::rename(dat, enumeratorparish= Parish)

dat$District<- dat$NAME_1
dat$County<- dat$NAME_2
dat$Subcounty<- dat$NAME_3
dat$Parish<- dat$NAME_4
dat$District[dat$County== "Omoro"]<- "Omoro"

#Move the location variables to the front of the df for ease of spot checks later
##arrange df vars by position
##'vars' must be a named vector, e.g. c("var.name"=1)
arrange.vars <- function(data, vars){
  ##stop if not a data.frame (but should work for matrices as well)
  stopifnot(is.data.frame(data))
  
  ##sort out inputs
  data.nms <- names(data)
  var.nr <- length(data.nms)
  var.nms <- names(vars)
  var.pos <- vars
  ##sanity checks
  stopifnot( !any(duplicated(var.nms)), 
             !any(duplicated(var.pos)) )
  stopifnot( is.character(var.nms), 
             is.numeric(var.pos) )
  stopifnot( all(var.nms %in% data.nms) )
  stopifnot( all(var.pos > 0), 
             all(var.pos <= var.nr) )
  
  ##prepare output
  out.vec <- character(var.nr)
  out.vec[var.pos] <- var.nms
  out.vec[-var.pos] <- data.nms[ !(data.nms %in% var.nms) ]
  stopifnot( length(out.vec)==var.nr )
  
  ##re-arrange vars by position
  data <- data[ , out.vec]
  return(data)
}
dat<-arrange.vars(dat, c("District"=1, "County"=2, "Subcounty"=3, "Parish"=4))


#Ensure that the matching variables are the same in both datasets
table(dat$District)
table(SES$District)
table(dat$County)
table(SES$County)
SES$County<-recode(SES$County, "Gulu Municipality"= "Gulu")
table(dat$Subcounty)
table(SES$Subcounty)
SES$Subcounty<- recode(SES$Subcounty, "Bar Dege Division"= "Bar-Dege", "Laroo Division"="Laroo", "Layibi Division"= "Layibi", "Pece Division"="Pece")
table(dat$Parish)
table(SES$Parish)
dat$Parish<- recode(dat$Parish, "Agwee Ward"= "Agwee", "Bar-Dege Ward"= "Bar-Dege",
                    "For God Ward"= "For God", "Iriaga Ward"= "Iriaga", 
                    "Kanyagoga Ward"="Kanyagoga", "Kasubi Ward"= "Kasubi", 
                    "Kirombe Ward"= "Kirombe", "Labour Line Ward"= "Labour Line",
                    "Laro"= "Laroo", "Library Ward"= "Library", "Patuda Ward"= "Patuda",
                    "Pece Prisons Ward"= "Pece Prison", "Queen'S Avenue Ward"= "Queen's",
                    "Techo Ward"= "Techo", "Tegwana Ward"= "Tegwana", "Vanguard Ward"= "Vanguard")
SES$Parish<- recode(SES$Parish, "Queen'S"= "Queen's", "Bar Dege"= "Bar-Dege")

#merge dat and SES.sub based on District, County, Subcounty, and Parish
comb<-merge(dat, SES,all=TRUE, by=c("District", "County", "Subcounty", "Parish" ))
comb<- subset(comb, !is.na(comb$OBJECTID))
comb<- arrange.vars(comb, c("wealthindex"=5))



################################################################
#Part 2: Clean combined water source and SES data

#rename comb to dat
dat<- comb
rm(comb)

# sort out column names
dat <- dat %>% clean_names()

#remove " 0:00"  from character variable dateofvisit2
dat$dateofvisit2<- gsub('[ 0:00]', '', dat$dateofvisit2)

# sort out dates
dat <- dat %>%
  mutate(dateofvisit2 = mdy(dat$dateofvisit2),
         date = dateofvisit2,
         dayofyear = yday(date)) %>%
  arrange(dayofyear)

facVars <-  c("watersourcetype2", # 8
  "watersourcetype", # 16
  "enumeratordivision", # 8
  "enumeratorparish", # 51
  "villagetown", # 76
  "sampletaken", # 2
  "topography", # 3
  "landcover_un_developedor_developed", # 2
  "temp_c", # 60
  "functional_v1", # 2
  "knownfunctionalproblem", # 2
  "x1_1subcounty", # 4
  "x1_9_positionrespond", # 8
  "x2_1_responsible", # 10
  "x2_2_a_caretaker", # 2
  "x2_2_b_caretakerpaid", # 2
  "x2_4wuc_admin", # 1
  "x2_4wu_cfeecollect", # 1
  "x2_4wu_cfinmgmt", # 1
  "x2_4wu_ctechnical", # 1
  "x2_6_meetsched", # 3
  "x2_9_meetminutes", # 2
  "x2_10_minutesviewed", # 4
  "x2_11_wu_cpay80", # 2
  "x2_12_a_pubmeet", # 2
  "x2_13_a_meetaccount", # 2
  "x3_1_a_functional", # 2
  "x3_1_b_openallday", # 2
  "x3_1_c_opentimes", # 2
  "x3_1_d_primaryuse", # 5
  "x3_4_a_breaklastyear", # 2
  "x3_4_b_breaklast2weeks", # 2
  "x3_6_enoughwater", # 2
  "x4_0_yearbuilt", # 39
  "x4_3_a_authorizedlist", # 2
  "x4_3_c_updateduserlist", # 2
  "x4_3_d_listshown", # 4
  "x4_4_feecollectionsystem", # 2
  "x4_5_feeregular", # 2
  "x4_6_b_percentfeesother", # 0
  "x4_6_b_percentfeesdontknow", # 0
  "x4_11_a_feecollectrecords", # 2
  "x4_11_b_feerecordsshown", # 5
  "x4_12_reactive", # 5
  "x4_14_a_finmgmtrecords", # 2
  "x4_14_b_namenumber", # 8
  "x4_15_savingsstorage", # 6
  "x4_17_plan_oand_m", # 2
  "x4_18_enoughfundsrepair", # 2
  "x4_19_personrepair", # 2
  "x4_20_persontrained", # 2
  "x5_1_a_facilitator", # 2
  "x5_1_c_whofacilitated", # 4
  "x5_2_a_od_fdeclaration", # 3
  "x6_1_irritated", # 3
  "x6_2_trustworthy", # 3
  "x6_3_interviewquality", # 3
  "ttcge1", # 2
  "ttcge10", # 2
  "ttcge50", # 2
  "ttcge100", # 2
  "ttcge125", # 2
  "unmanaged") # 2

# Replace"x_#"  variable names with "x#" variable names to ensure 
#compatibility of code with new water source data that has location tags
colnames31_165<- colnames(dat)[31:165]
colnames31_165<-str_replace(colnames31_165, "x_", "x")
names(dat)[31:165]<-colnames31_165

# convert strings to factors
facVars <- as.character(quote(c( 
  watersourcetype2, # 8
  watersourcetype, # 16
  enumeratordivision, # 8
  enumeratorparish, # 51
  villagetown, # 76
  sampletaken, # 2
  topography, # 3
  landcover_un_developedor_developed, # 2
  temp_c, # 60
  functional_v1, # 2
  knownfunctionalproblem, # 2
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

names(dat)

intersect(facVars,names(dat))

#dat <- as.data.frame(unclass(dat),                     # Convert all columns to factor
                     #stringsAsFactors = TRUE)


dat[, facVars] <- lapply(dat[, facVars], factor) 
str(dat)


# view factor levels
lapply(dat[, facVars], table)
lapply(dat[, facVars], nlevels)

# missingness
missing <- sapply(dat[, facVars], function(x) (sum(is.na(x)) / length(x)) * 100)
sort(missing, dec=TRUE) %>% round()


####################################################################################
# Part 3: merge in environmental variables by date

load("data_cleaned/arima_daily_tempC_avg.Rdata")
load("data_cleaned/arima_daily_relhumid_avg.Rdata")
load("data_cleaned/arima_daily_precip2_mm.Rdata")

dat <- merge(dat, arima_daily_tempC_avg, by = c("date", "dayofyear"), all.x = TRUE)
dat <- merge(dat, arima_daily_relhumid_avg, by = c("date", "dayofyear"), all.x = TRUE)
dat <- merge(dat, arima_daily_precip2_mm, by = c("date", "dayofyear"), all.x = TRUE)

# create log Transformations of distance variables

vars2log <- c("avgprox3func", "avgprox3func_nwsc", "avgprox3funcprotect", "avgprox3funcprotect_nwsc", 
"proxalt", "prox_nwsc", "proxaltfunc", "proxaltfunc_nwsc", "proxbore", "proxfuncbore", "proxprotect",
"proxfuncprotect", "proxfuncprotect_nwsc", "prox_tc", "proxmarsh", "proxfunct_ttc_125",
 "proxfunctprotect_ttc_125", "proxfunctprotect_ttc_125nwsc")
 
 map(dat[, vars2log], summary) # lots of zero minimum values
 
 dat[, vars2log] <- map(dat[, vars2log], ~ log(.x + 1)) # add 1 to all variables prior to logging


############Recode responses for predictors#######
 
dat$topography<- ifelse(dat$topography==0, "0: Low-Lying", ifelse(dat$topography==1, "1:Elevated", ifelse(dat$topography==2, "2:Flat", NA)))
dat$watersourcetype2<- as.factor(dat$watersourcetype2)
dat$watersourcetype2<- recode(dat$watersourcetype2, '1' = "1:Borehole with handpump", '2' ="2:Borehole with mechanical pump", '3' ="3:Open dug well", '4' ="4:Dug well with handpump", '5' ="5:Protected spring", '6' ="6:Unprotected spring", '7' ="7:Rainwater harvesting tank", '8' ="8:Household water storage container")
dat$x2_1_responsible<- as.factor(dat$x2_1_responsible)
dat$x2_1_responsible<- recode(dat$x2_1_responsible, '1' = "1:Church or mosque", '2' ="2:Water User Committee", '3' = "3:Health Center", '4' = "4:Municipality", '5'= "5:NGO", '6' = "6:Private owner", '7' ="7:Other", '8' = "8:No One", '9' = "9:School", '10' = "10:Don't know")
dat$x2_2_a_caretaker<- recode(dat$x2_2_a_caretaker, '0' = "0: No", '1'= "1: Yes")
dat$x3_1_d_primaryuse<- recode(dat$x3_1_d_primaryuse, '0'= "0: Regular use by residential households", '1'="1: Irregular Use by Transient Persons", '2'="2:Both regular use by residential HHs and irregular use by transients", '3'="3: Other", '4'="4: Don't know")
dat$x4_3_a_authorizedlist<- recode(dat$x4_3_a_authorizedlist, '0'="0: No", '1'="1: Yes")
dat$x4_4_feecollectionsystem  <- recode(dat$x4_4_feecollectionsystem, '0'= "0: No", '1'="1: Yes")
dat$x4_19_personrepair  <- recode(dat$x4_19_personrepair, '0'= "0: No", '1'= "1: Yes")             
dat$x4_17_plan_oand_m <- recode(dat$x4_17_plan_oand_m, '0'= "0: No", '1'= "1: Yes")       
dat$x4_18_enoughfundsrepair   <- recode(dat$x4_18_enoughfundsrepair,'0'= "0: No", '1'= "1: Yes") 
dat$x4_20_persontrained <- recode(dat$x4_20_persontrained, '0'= "0: No", '1'= "1: Yes")
dat$x5_1_a_facilitator <- recode(dat$x5_1_a_facilitator, '0'= "0: No", '1'= "1: Yes")
dat$x5_2_a_od_fdeclaration<- recode(dat$x5_2_a_od_fdeclaration, '0'= "0: No", '1'= "1: Yes", 'Don\'t knowPe angeyo '= "2: Don't know")
dat$landcover_un_developedor_developed<- recode(dat$landcover_un_developedor_developed, '0'= "0: Undeveloped", '1'="1: Developed")


####################################################################################
# Create list of predictors

# 37 predictor variables from main data, plus 3 from environmental data
predictor_vars <- as.character(quote(c(   
  avgprox3func,                 
  avgprox3func_nwsc, 
  avgprox3funcprotect,          
  avgprox3funcprotect_nwsc, 
  landcover_un_developedor_developed,
  proxalt,
  prox_nwsc, 
  proxaltfunc,                  
  proxaltfunc_nwsc, 
  proxbore,                     
  proxfuncbore, 
  proxprotect,                  
  proxfuncprotect, 
  proxfuncprotect_nwsc,                           
  prox_tc, 
  proxmarsh,                 
  proxfunct_ttc_125, 
  proxfunctprotect_ttc_125,      
  proxfunctprotect_ttc_125nwsc, 
  riskofcontamination10,  
  topography,
  watersourcetype2,
  x2_1_responsible,
  x2_2_a_caretaker,
  x2_3_inspectorvisits,
  x3_1_d_primaryuse,
  x4_2_regularuserhhs,
  x4_3_a_authorizedlist,
  x4_4_feecollectionsystem,   
  x4_19_personrepair,                
  x4_17_plan_oand_m,          
  x4_18_enoughfundsrepair,            
  x4_20_persontrained, 
  x5_0_latrineaccess,
  x5_1_a_facilitator,
  x5_2_a_od_fdeclaration,
  precip2_mm_cumsum,
  tempC_avg_rollmean,
  relhumid_avg_rollmean, 
  wealthindex
)))[-1]

# missingness
missing <- sapply(dat[, predictor_vars], function(x) (sum(is.na(x)) / length(x)) * 100)
sort(missing, dec=TRUE) %>% round()


####################################################################################
# variables for each model

# outcome model 1: two alternate responses
functionality_response <- c("functionalinferred",  "x3_1_a_functional")      
functionality_vars <- c(functionality_response, predictor_vars)
#
# outcome model 2: dichotomize at: 1) 11+, 2) 101+
ttc_response <- "ttc" 
ttc_vars <- c(ttc_response, predictor_vars)
#
# outcome model 3 
breakdown_response <- "x3_3_a_lengthbreakdown" 
breakdown_predictors <- predictor_vars[!(predictor_vars %in% c("x5_0_latrineaccess", "x5_1_a_facilitator"))]
breakdown_vars <- c(breakdown_response, breakdown_predictors)
# 
# outcome model 4
# actual_fees_response <- "x4_9_actualmonthlyfees" 
# actual_fees_vars <- c(actual_fees_response, predictor_vars)
#
# outcome model 5 
# reported_fees_response <- "reportedfeesdividedbyallusers" 
# reported_fees_vars <- c(reported_fees_response, predictor_vars)
#
# outcome model 6
enough_water_response <- "x3_6_enoughwater" 
enough_water_predictors <- "functionalinferred"
enough_water_vars <- c(enough_water_response, enough_water_predictors, predictor_vars)

# imputation model (don't impute "x3_3_a_lengthbreakdown")
all_impute_vars <- Reduce(union, list(predictor_vars, "functionalinferred", "ttc" , "x3_6_enoughwater")) # 43

# save output
save(dat, 
     all_impute_vars,
     predictor_vars,
     file = "data_cleaned/cleaned_data.Rdata", 
     compress = "gzip")

