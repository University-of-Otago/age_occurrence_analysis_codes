library(dplyr)

setwd("~/Documents/Documents - Carlo’s MacBook Air (2)/University Work/2025S3/SummerTyphoidVaccine/General")
ageOc <- readxl::read_xlsx("merged_data.xlsx")

str(ageOc)

# removed individuals with no age
filtOc <- filter(ageOc,!is.na(Calculated_age_in_years)&!is.na(Age_Accuracy)&!is.na(Calculated_age_in_months))


# collapse urban-rural
filtOc$UrbanRural <- rep("Non-Urban",nrow(filtOc))
filtOc$UrbanRural[filtOc$Setting=="Urban"] <- "Urban"




# add a jittered monthly age for plotting
yearAccObs <- filtOc$Age_Accuracy=="Year"


filtOc$Jittered_age_in_months <- filtOc$Calculated_age_in_months
filtOc$Jittered_age_in_months[yearAccObs] <- filtOc$Calculated_age_in_months[yearAccObs] + runif(sum(yearAccObs),0,12)

# min and max age for censoring (in months, to monthly accuracy)
filtOc$min_age_months <- round(filtOc$Calculated_age_in_months) # the rounding here just changes a single 19.2 to 19
filtOc$max_age_months_continuous <- round(filtOc$Calculated_age_in_months)
filtOc$max_age_months_discrete <- round(filtOc$Calculated_age_in_months)

# min/max age are exact age and equal to each other when we have month-accurate data
# for year accurate data, min is the smallest possible age in months, while max is the largest 
# max differs based on response distribution, see below

# increase the max age for the censored obs
filtOc$max_age_months_continuous[filtOc$Age_Accuracy=="Year"] <- 
  filtOc$min_age_months[filtOc$Age_Accuracy=="Year"] + 12

filtOc$max_age_months_discrete[filtOc$Age_Accuracy=="Year"] <- 
  filtOc$max_age_months_discrete[filtOc$Age_Accuracy=="Year"] + 11

# add 12 for the "continous" metric, otherwise add 11

# this "continuous" is still recorded to a monthly accuracy, but the bound is increased by 1 to
# allow for proper censoring when using a continous distribution as an approximate distribution (eg. Gamma)

# eg. a 1 year old should have the censored set {12,13,14,15,16,17,18,19,20,21,22,23} for a poisson distribution.
# and the censored interval [12,24) for gamma distribution.


studies_to_use <- c("Carey2021 - India", "Sekwadi2024 - South Africa", "FCCDC Surveillance - Fiji", "Hoa1998 - Vietnam", "SETA - Burkina Faso",
                    "SETA - DRC", "SETA - Ethiopia", "SETA - Ghana", "SETA - Madagascar", "SETA - Nigeria", "Malawi Blood CSF - Malawi", "Olgemoeller2020 - Malawi",
                    "Diaz-Guevara2020 - Colombia", "Hendriksen2015 - Zambia", "STRATAA - Bangladesh", "SEAP - Bangladesh", "SEAP - Nepal", "SEAP - Pakistan",
                    "STRATAA - Nepal", "STRAATA - Malawi","TSAP - Burkina Faso", "TSAP - Ethiopia",  "TSAP - Guineabissau", "TSAP - Kenya",
                    "TSAP - Madagascar", "TSAP - South Africa", "TSAP - Senegal", "TSAP - Tanzania", "SEFI - Tier 2 - India")

filtOc <- filter(filtOc,Subproject%in%studies_to_use)


writexl::write_xlsx(filtOc,"filtered_data.xlsx")
writexl::write_xlsx(filtOc,"../General/merged_data_withoutexclusions.xlsx")























names <- unique(ageOc$Project_Name)

for(i in 1:length(names) ){
  subOc <- filter(ageOc,Project_Name==names[i])
  print(paste(names[i], "--", unique(subOc$Project)))
}





# 
# # Basic exploration -------------------------------------------------------
# 
# library(tidyverse)
# 
# 
# # for just typhi
# typhOc <- filter(filtOc,Organism=="typhi")
# 
# tableData <- filtOc |>
#   group_by(Project_Name) |>
#   summarise(Count=n(), StartYear=min(Date_sample_collection,na.rm=TRUE),
#             EndYear=max(Date_sample_collection,na.rm=TRUE), .groups="drop")
# kable(arrange(tableData,desc(Count)))
# 
# 
# tableData <- filtOc |>
#   group_by(Country) |>
#   summarise(Count=n(), StartYear=min(Date_sample_collection,na.rm=TRUE),
#             EndYear=max(Date_sample_collection,na.rm=TRUE), .groups="drop")
# kable(arrange(tableData,desc(Count)))
# 
# tableData <- filtOc |>
#   group_by(Project_Name,Country) |>
#   summarise(Count=n(), .groups="drop") |>
#   pivot_wider(names_from = Country,values_from = Count, values_fill = 0)
# kable(tableData)
# 
# 
# multOc <- filter(filtOc,Jittered_age_in_months<=60)
# multOc$Organism <- replace(multOc$Organism,multOc$Organism=="Salmonella group D"|
#                              multOc$Organism=="Salmonella typhimurium"|multOc$Organism=="Salmonella enteritidis"|
#                              multOc$Organism=="Salmonella species","Non-typhoidal Salmonella")
# 
# tableData <- multOc |>
#   group_by(Project_Name,Organism) |>
#   summarise(Count=n(), .groups="drop") |>
#   pivot_wider(names_from = Organism,values_from = Count, values_fill = 0)
# kable(tableData)
# 
# # lets start with the top four here, SEAP, Malawi_blood_csf_salmonella, 9861362, IVI_SETA, large counts and wide times
# 
# 
# 
# 
# 
# # 
# 




