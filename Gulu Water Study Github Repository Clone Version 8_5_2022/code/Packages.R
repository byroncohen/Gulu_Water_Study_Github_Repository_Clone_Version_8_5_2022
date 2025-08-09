packages_all<- c("glmnet", "geepack", "mice", "tidyverse","stringi", "lubridate", "forecast", "data.table", "tibbletime","janitor", "dplyr", "readxl", "knitr","kableExtra","gmodels", "psych","mice")
packages_all
ipak <- function(pkg){
new.pkg <- pkg[!(pkg %in% installed.packages()[, "Package"])]
  if(length(new.pkg)) install.packages(new.pkg, dependencies = TRUE)
  sapply(pkg, require, character.only = TRUE)
}
#install.packages(c("glmnet", "geepack", "mice", "tidyverse","stringi", "lubridate", "forecast", "data.table", "tibbletime","janitor", "dplyr", "readxl", "knitr","kableExtra","gmodels", "psych","mice"))

ipak(packages_all)
install.packages("tidyverse")
install.packages("stringi")
install.packages("lubridate")

library()
sessionInfo()