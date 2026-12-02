
library(dplyr)
library(knitr)
library(tidyr)
library(readxl)
library(writexl)

setwd("~/Documents/Documents - Carlo’s MacBook Air (2)/University Work/2025S3/SummerTyphoidVaccine/Initial Exploration")

fileNames <- list.files("./Excel_Data_16thDec2025")
filePaths <- paste("./Excel_Data_16thDec2025/",fileNames,sep="")

datasets <- lapply(filePaths,read_xlsx)


# manual edits required to:
# OUTBREAK ZAMBIA - update dates to correct format

# manual conversion of columns to the apprpopriate format...
for(i in 1:length(datasets)){
  print(fileNames[i])
  # change all names to the same format
  if( any(colnames(datasets[[i]])=="EstimatedAge0-ExactAge1") ){
    datasets[[i]] <- rename(datasets[[i]], EstimatedAge0_ExactAge1=`EstimatedAge0-ExactAge1` )
  }
  if( any(colnames(datasets[[i]])=="AgeCategories") ){
    datasets[[i]] <- rename(datasets[[i]], Age_Categories=AgeCategories )
  }
  if( any(colnames(datasets[[i]])=="Project_me") ){
    datasets[[i]] <- rename(datasets[[i]], Project_Name=Project_me )
  }
  
  datasets[[i]] <- mutate(datasets[[i]],PID=as.character(PID), Blood_culture_results = as.character(Blood_culture_results),
                          Date_of_birth = as.Date(Date_of_birth), Birth_month = as.character(Birth_month),
                          Age_in_months = as.numeric(Age_in_months), Age_in_days = as.numeric(Age_in_days),
                          blood_volume = as.numeric(blood_volume),mr_date = as.character(mr_date),vacc_date = as.character(vacc_date),age_at_vacc = as.numeric(age_at_vacc),
                          labno = as.character(labno), Calculated_age_in_months = as.numeric(Calculated_age_in_months),
                          Site = as.character(Site), vacc_age_months = as.numeric(vacc_age_months), 
                          ward_clinic = as.character(ward_clinic), Project_Name = as.character(Project_Name),Date_sample_collection = as.Date(Date_sample_collection),
                          Patient_age=as.numeric(Patient_age), `EstimatedAge0_ExactAge1` = as.numeric(`EstimatedAge0_ExactAge1`), 
                          Age_in_years = as.numeric(Age_in_years), Age_Categories = as.character(Age_Categories), Birth_month = as.numeric(Birth_month)
  )
  print(range(datasets[[i]]$Date_sample_collection,na.rm=TRUE))
}

mergedData <- bind_rows(datasets)
str(mergedData)



# spain exlcuded per Rabab
mergedData <- filter(mergedData,!Country=="Spain")

# tackle duplicate organisms
mergedData$Organism <- replace(mergedData$Organism,mergedData$Organism==unique(mergedData$Organism)[5],unique(mergedData$Organism)[1])
mergedData$Organism <- replace(mergedData$Organism,mergedData$Organism=="Salmonella Paratyphi","Salmonella paratyphi")
mergedData$Organism <- replace(mergedData$Organism,mergedData$Organism=="Salmonella Enteritidis","Salmonella enteritidis")
mergedData$Organism <- replace(mergedData$Organism,mergedData$Organism=="Salmonella sp.","Salmonella species")
mergedData$Organism <- replace(mergedData$Organism,mergedData$Organism=="Salmonella Typhimurium","Salmonella typhimurium")
mergedData$Organism <- replace(mergedData$Organism,mergedData$Organism=="salmonella group D","Salmonella group D")
mergedData$Organism <- replace(mergedData$Organism,mergedData$Organism=="Salmonella  typhi","Salmonella Typhi")
unique(mergedData$Organism)

# change "Days" to "Day" in age accuracy
mergedData$Age_Accuracy <- replace(mergedData$Age_Accuracy,mergedData$Age_Accuracy=="Days","Day")
unique(mergedData$Age_Accuracy)

# consistent sites
mergedData$Site <- replace(mergedData$Site,mergedData$Site=="Imerinsiatosika","Imerintsiatosika")
unique(mergedData$Site)

# swap M and F with Male and Female
mergedData$Gender <- replace(mergedData$Gender,mergedData$Gender=="M","Male")
mergedData$Gender <- replace(mergedData$Gender,mergedData$Gender=="F","Female")
unique(mergedData$Gender)

# move arizona & cholerasusis and enterica to subspecies
mergedData$subspecies <- replace(mergedData$subspecies,mergedData$Organism=="Salmonella Arizona","Salmonella Arizona")
mergedData$subspecies <- replace(mergedData$subspecies,mergedData$Organism=="Salmonella Choleraesuis","Salmonella Choleraesuis")
mergedData$subspecies <- replace(mergedData$subspecies,mergedData$Organism=="Salmonella enterica spp enterica","Salmonella enterica")

mergedData$Organism <- replace(mergedData$Organism,mergedData$Organism=="Salmonella Arizona"|mergedData$Organism=="Salmonella enterica spp enterica"
                               |mergedData$Organism=="Salmonella Choleraesuis","Non-typhoidal Salmonella")
unique(mergedData$Organism)


# include new variables

# Project Name
mergedData$Project <- rep(NA,nrow(mergedData))
weird_name_pubmed1 <- unique(mergedData$Project_Name)[2]
weird_name_NPH <- unique(mergedData$Project_Name)[20]
weird_name_VOID <- unique(mergedData$Project_Name)[31]

# check these!!
weird_name_pubmed1; weird_name_NPH; weird_name_VOID

mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="IVI_SETA","SETA")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="IVI_TSAP","TSAP")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="SEAP","SEAP")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="STAAATA_Malawi","STRAATA_Malawi")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="Tyvac_Bangladesh","Tyvac - Qadri2021")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="STAATA-Bangladesh","STRATAA")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="STRATAA_Nepal PS VISITS","STRATAA")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="SEFI_T1","SEFI - Tier 1")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="SEFI_T2","SEFI - Tier 2")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="33515460","Carey2021")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name==weird_name_pubmed1,"Das2022")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="34297962","Yousafzai2021")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="38505295","Sekwadi2024")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="32352959","Myat2020")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="FCCDC surveillance","FCCDC Surveillance")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="9861362","Hoa1998")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="Malawi_blood_csf_salmonella","Malawi Blood CSF")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="Nepal_Tyvac_mr","Tyvac - MR")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="Nepal_Tyvac_ps","Tyvac - PS - Shakya2021")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="35945044","Thobani2022")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="32155148","Diaz-Guevara2020")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="25392358","Hendriksen2015")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="33042671","Umair2020")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name==weird_name_NPH,"National Pediatric Hospital")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="35242726","Ogunkunle2022")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="Tyvac_Bangladesh_ps","Tyvac - PS - Qadri2021")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="Tyvac_Malawi","Tyvac - Patel2024")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name==weird_name_VOID,"TyVOID Bangladesh")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="36074783","Soedarmono2022")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="35238363","Sinha2021")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="29684022","Zmora2018")
mergedData$Project <- replace(mergedData$Project,mergedData$Project_Name=="32725231","Olgemoeller2020")
unique(mergedData$Project)
unique(mergedData$Project_Name[which(is.na(mergedData$Project))])


# for subprojects by country
mergedData <- mutate(mergedData,Subproject=paste(Project," - ",Country,sep=""))
mergedData$Subproject <- replace(mergedData$Subproject,mergedData$Subproject=="STRAATA_Malawi - Malawi","STRAATA - Malawi")
mergedData$Subproject <- replace(mergedData$Subproject,mergedData$Subproject=="TyVOID Bangladesh - Bangladesh","TyVOID - Bangladesh")
unique(mergedData$Subproject)


# UN_region
mergedData$UN_region <- rep(NA,nrow(mergedData))
mergedData$UN_region <- replace(mergedData$UN_region,mergedData$Country%in%c("Colombia"),"Americas")
mergedData$UN_region <- replace(mergedData$UN_region,mergedData$Country%in%c("Fiji"),"Oceania")
mergedData$UN_region <- replace(mergedData$UN_region,mergedData$Country%in%c("India","Bangladesh","Pakistan","Myanmar","Vietnam","Nepal","Cambodia","Indonesia"),"Asia")
mergedData$UN_region <- replace(mergedData$UN_region,mergedData$Country%in%c("South Africa","Burkina Faso","DRC","Ethiopia","Ghana","Madagascar","Nigeria",
                                                                             "Guineabissau","Kenya","Senegal","Tanzania","Malawi","Zambia"),"Africa")
#mergedData$UN_region <- replace(mergedData$UN_region,mergedData$Country%in%c("Spain"),"Europe")
unique(mergedData$UN_region)
unique(mergedData$Project[which(is.na(mergedData$UN_region))])

#Incidence
mergedData$Incidence <- rep(NA,nrow(mergedData))
mergedData$Incidence <- replace(mergedData$Incidence, (mergedData$Project=="SETA"&mergedData$Country%in%c("Nigeria","Ethiopia"))|
                                  (mergedData$Project=="TSAP"&mergedData$Country%in%c("Madagascar","Guineabissau"))|
                                  (mergedData$Project=="FCCDC Surveillance")|
                                  (mergedData$Project=="SETA"&mergedData$Site%in%c("Mahajanga")), "Medium")

mergedData$Incidence <- replace(mergedData$Incidence, (mergedData$Project=="SETA"&mergedData$Country%in%c("Burkina Faso","DRC","Ghana"))|
                                  (mergedData$Project=="TSAP"&mergedData$Country%in%c("Kenya","Tanzania","Ghana","Burkina Faso"))|
                                  (mergedData$Project=="SEAP"&mergedData$Country%in%c("Pakistan","Nepal"))|
                                  (mergedData$Project=="STRAATA_Malawi")|
                                  (mergedData$Project=="Tyvac - MR")|
                                  (mergedData$Project=="Tyvac - PS - Shakya2021")|
                                  (mergedData$Project=="Tyvac - PS - Qadri2021")|
                                  (mergedData$Project=="Tyvac - Patel2024")|
                                  (mergedData$Project=="SETA"&mergedData$Site%in%c("Imerintsiatosika")), "High")

mergedData$Incidence <- replace(mergedData$Incidence, (mergedData$Project=="SEAP"&mergedData$Country%in%c("Bangladesh"))|
                                  (mergedData$Project=="STRATAA"&mergedData$Country%in%c("Bangladesh","Nepal"))|
                                  (mergedData$Project=="Tyvac - Qadri2021")|
                                  (mergedData$Project=="Yousafzai2021")|
                                  (mergedData$Project=="SEFI - Tier 1")|(mergedData$Project=="SEFI - Tier 2"), "Very High")
unique(mergedData$Incidence)
unique(mergedData$Project[which(is.na(mergedData$Incidence))])

#Quality
mergedData$Quality <- rep(NA,nrow(mergedData))
mergedData$Quality <- replace(mergedData$Quality,mergedData$Project%in%c("Carey2021","Hoa1998","Sekwadi2024","Tyvac - MR","Tyvac - PS - Shakya2021",
                                                                         "Hendriksen2015","Diaz-Guevara2020","Yousafzai2021","Thobani2022",
                                                                         "Das2022","Umair2020","FCCDC Surveillance","Ogunkunle2022","Zmora2018"),"Low")
mergedData$Quality <- replace(mergedData$Quality,mergedData$Project%in%c("SEAP","SEFI - Tier 1","SEFI - Tier 2","Myat2020",
                                                                         "Tyvac - Patel2024"),"Moderate")
mergedData$Quality <- replace(mergedData$Quality,mergedData$Project%in%c("SEAP","SETA","STRATAA","STRAATA_Malawi","Tyvac - PS - Qadri2021","Tyvac - Qadri2021",
                                                                         "TSAP","TyVOID Bangladesh","Malawi Blood CSF","Soedarmono2022","Sinha2021"),"High")
unique(mergedData$Quality)
unique(mergedData$Project[which(is.na(mergedData$Quality))])


#Urban-Rural
mergedData$Setting <- rep(NA,nrow(mergedData))
mergedData$Setting <- replace(mergedData$Setting, (mergedData$Project=="SETA"&mergedData$Country%in%c("Burkina Faso","Nigeria"))|
                                  (mergedData$Project=="TSAP"&mergedData$Country%in%c("South Africa","Kenya","Senegal","Sudan","Guineabissau"))|
                                  (mergedData$Project=="Carey2021")|
                                  (mergedData$Project=="Hoa1998")|
                                  (mergedData$Project=="STRAATA_Malawi")|
                                  (mergedData$Project=="Sekwadi2024")|
                                  (mergedData$Project=="Tyvac - PS - Shakya2021")|
                                  (mergedData$Project=="Tyvac - PS - Qadri2021")|
                                  (mergedData$Project=="Tyvac - MR")|
                                  (mergedData$Project=="Hendriksen2015")|
                                  (mergedData$Project=="Myat2020")|
                                  (mergedData$Project=="Yousafzai2021")|
                                  (mergedData$Project=="National Pediatric Hospital")|
                                  (mergedData$Project=="Thobani2022")|
                                  (mergedData$Project=="STRATAA")|
                                  (mergedData$Project=="Tyvac - Patel2024")|
                                  (mergedData$Project=="Umair2020")|
                                  (mergedData$Project=="Ogunkunle2022")|
                                  (mergedData$Project=="TyVOID Bangladesh")|
                                  (mergedData$Project=="Malawi Blood CSF")|
                                  (mergedData$Project=="Sinha2021")|
                                  (mergedData$Project=="Zmora2018")|
                                  (mergedData$Project=="Soedarmono2022")|
                                  (mergedData$Project=="Tyvac - Qadri2021"), "Urban")
mergedData$Setting <- replace(mergedData$Setting, (mergedData$Project=="SETA"&mergedData$Country%in%c("DRC","Ghana","Madagascar"))|
                                (mergedData$Project=="TSAP"&mergedData$Country%in%c("Tanzania","Ghana","Madagascar"))|
                                (mergedData$Project=="SEFI - Tier 1")|
                                (mergedData$Project=="SEFI - Tier 2")|
                                (mergedData$Project=="Diaz-Guevara2020")|
                                (mergedData$Project=="Das2022")|
                                (mergedData$Project=="FCCDC Surveillance")|
                                (mergedData$Project=="Malawi Blood CSF"), "Urban and Rural")
mergedData$Setting <- replace(mergedData$Setting,(mergedData$Project=="SEAP"), "Urban and Peri-Urban")
mergedData$Setting <- replace(mergedData$Setting, 
                                (mergedData$Project=="SETA"&mergedData$Country%in%c("Ethiopia"))|
                                (mergedData$Project=="TSAP"&mergedData$Country%in%c("Burkina Faso")),"Semi-Urban")
mergedData$Setting <- replace(mergedData$Setting,(mergedData$Project=="TSAP"&mergedData$Country%in%c("Ethiopia")),"Semi-Urban and Rural")
unique(mergedData$Setting)
unique(mergedData$Project[which(is.na(mergedData$Setting))])

# Non-typhoidal indicator
mergedData$iNTS <- rep(0,nrow(mergedData))
mergedData$iNTS <- replace(mergedData$iNTS,mergedData$Organism%in%c("Non-typhoidal Salmonella","Salmonella enteritidis","Salmonella typhimurium"),1)
unique(mergedData$Organism[which(mergedData$iNTS==0)])



# save merge
write_xlsx(mergedData,"../General/merged_data.xlsx")

# removed individuals with no age
filtOc <- filter(mergedData,!is.na(Calculated_age_in_years)&!is.na(Age_Accuracy)&!is.na(Calculated_age_in_months))
write_xlsx(filtOc,"../General/filtered_data.xlsx")
