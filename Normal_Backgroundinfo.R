library(dplyr)
library(bayesplot)
library(posterior)
library(cmdstanr)
library(LaplacesDemon)

# import data
setwd("~/Documents/Documents - Carlo’s MacBook Air (2)/University Work/2025S3/SummerTyphoidVaccine/Modelling/Normal")
ageOc <- readxl::read_xlsx("../../General/filtered_data.xlsx")

# # list of studies with low or moderate quality in age-representiveness
# croppedStudies <- c("TSAP", "Tyvac - PS - Qadri2021", "Tyvac - Qadri2021", "Tyvac - Patel2024", "Thobani2022",
#                     "Yousafzai2021", "Das2022", "Tyvac - PS - Shakya2021", "Myat2020", "SEFI - Tier 1",
#                     "SEFI - Tier 2", "Umair2020", "Ogunkunle2022")

#ageOc <- filter(ageOc_raw,!Project%in%croppedStudies)
unique(ageOc$Subproject)
ageOc <- arrange(ageOc,factor(UN_region, levels = c("Asia","Africa","Oceania", "Americas")))


# creat each subset used (no incidence yet)
typhOc <- filter(ageOc,Organism=="Salmonella Typhi")
typhOcHQ <- filter(ageOc,Organism=="Salmonella Typhi" & Quality=="High")
typhOcLQ <- filter(ageOc,Organism=="Salmonella Typhi" & Quality=="Low")
typhOcM <- filter(ageOc,Organism=="Salmonella Typhi" & ((Age_Accuracy=="Month"&!is.na(Birth_month))|Age_Accuracy=="Day") )
typhOcMHQ <- filter(ageOc,Organism=="Salmonella Typhi" & Quality=="High" & ((Age_Accuracy=="Month"&!is.na(Birth_month))|Age_Accuracy=="Day") )

paraOc <- filter(ageOc,Organism%in%c("Salmonella paratyphi","Salmonella paratyphi A","Salmonella paratyphi B","Salmonella paratyphi C"))
paraOcHQ <- filter(ageOc,Organism%in%c("Salmonella paratyphi","Salmonella paratyphi A","Salmonella paratyphi B","Salmonella paratyphi C") & Quality=="High")
paraOcLQ <- filter(ageOc,Organism%in%c("Salmonella paratyphi","Salmonella paratyphi A","Salmonella paratyphi B","Salmonella paratyphi C") & Quality=="Low")
paraOcM <- filter(ageOc,Organism%in%c("Salmonella paratyphi","Salmonella paratyphi A","Salmonella paratyphi B","Salmonella paratyphi C") & ((Age_Accuracy=="Month"&!is.na(Birth_month))|Age_Accuracy=="Day") )
paraOcMHQ <- filter(ageOc,Organism%in%c("Salmonella paratyphi","Salmonella paratyphi A","Salmonella paratyphi B","Salmonella paratyphi C") & Quality=="High" & ((Age_Accuracy=="Month"&!is.na(Birth_month))|Age_Accuracy=="Day") )

intsOc <- filter(ageOc, iNTS == 1)
intsOcHQ <- filter(ageOc, iNTS == 1 & Quality=="High")
intsOcLQ <- filter(ageOc, iNTS == 1 & Quality=="Low")
intsOcM <- filter(ageOc, iNTS == 1 & ((Age_Accuracy=="Month"&!is.na(Birth_month))|Age_Accuracy=="Day") )
intsOcMHQ <- filter(ageOc, iNTS == 1 & Quality=="High" & ((Age_Accuracy=="Month"&!is.na(Birth_month))|Age_Accuracy=="Day") )

incidence <- filter(ageOc,!is.na(Incidence)&Organism=="Salmonella Typhi"&!PID=="SETA82744362"&!Country=="Fiji")

dataset_names <- c("TyphiYear","TyphiYearHQ","TyphiYearLQ","TyphiMonth","TyphiMonthHQ",
                   "ParatyphiYear","ParatyphiYearHQ","ParatyphiYearLQ","ParatyphiMonth","ParatyphiMonthHQ",
                   "intsYear","intsYearHQ","intsYearLQ","intsMonth","intsMonthHQ","Incidence")

# # pulling all paratyphi where applicable if needed
# dataset_names <- c("TyphiYear","TyphiYearHQ","TyphiYearLQ","TyphiMonth","TyphiMonthHQ",
#                    "AllParatyphiYear","AllParatyphiYearHQ","AllParatyphiYearLQ","AllParatyphiMonth","ParatyphiMonthHQ",
#                    "intsYear","intsYearHQ","intsYearLQ","intsMonth","intsMonthHQ","Incidence")

dataset_times <- c(rep(c("Year","Year","Year","Month","Month"),times=3),"Year")

dataset_organism <- c(rep(c("Salmonella Typhi", "Salmonella Paratyphi A", "iNTS"),each=5),"Salmonella Typhi")

dataset_organism_formatted <- c(rep(c(expression(paste(italic("Salmonella")," Typhi")), expression(paste(italic("Salmonella")," Parayphi A")), "iNTS ~disease"),each=5),
                                expression(paste(italic("Salmonella"),"Typhi")))

dataset_quality <- c(rep(c("","(High Quality)","Low (Quality)","","(High Quality)"),times=3),"")

datasets <- list(typhOc,typhOcHQ,typhOcLQ,typhOcM,typhOcMHQ,paraOc,paraOcHQ,paraOcLQ,paraOcM,paraOcMHQ,intsOc,intsOcHQ,intsOcLQ,intsOcM,intsOcMHQ,incidence)



# create a list of key information
ancillary <- list()

for(i in 1:length(datasets)){
  subOc <- datasets[[i]]
  whichregion <- c()
  n <- c()
  for(p in 1:length(unique(subOc$Subproject))){
    whichregion[p] <- which(unique(subOc$UN_region)==unique(filter(subOc,Subproject==unique(subOc$Subproject)[p])$UN_region))
    n[p] <- sum(subOc$Subproject==unique(subOc$Subproject)[p])
  }
  
  ancillary[[i]] <- list(study_names=unique(subOc$Subproject), study_regions=whichregion, 
                         study_time=dataset_times[i], study_organism=dataset_organism[i], study_organism_formatted=dataset_organism_formatted[i],
                         study_quality=dataset_quality[i],study_n=n)
}

names(ancillary) <- dataset_names


# save list
saveRDS(ancillary,"../Model Output/ancillary_data.rds")
