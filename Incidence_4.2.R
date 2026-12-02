library(dplyr)
library(bayesplot)
library(posterior)
library(cmdstanr)
library(LaplacesDemon)

setwd("~/Documents/Documents - Carlo’s MacBook Air (2)/University Work/2025S3/SummerTyphoidVaccine/Modelling/Normal")
ageOc_raw <- filter(readxl::read_xlsx("../../General/filtered_data.xlsx"),!is.na(Incidence)&Organism=="Salmonella Typhi")

# list of studies with low or moderate quality in age-representiveness
croppedStudies <- c("TSAP", "Tyvac - PS - Qadri2021", "Tyvac - Qadri2021", "Tyvac - Patel2024", "Thobani2022",
                    "Yousafzai2021", "Das2022", "Tyvac - PS - Shakya2021", "Myat2020", "SEFI - Tier 1",
                    "SEFI - Tier 2", "Umair2020", "Ogunkunle2022")
ageOc <- filter(ageOc_raw,!(Project%in%croppedStudies|PID=="SETA82744362"))

# remove Fiji - unreliable incidence measure
ageOc <- filter(ageOc,!Country=="Fiji")

ageOc <- arrange(ageOc,factor(Incidence, levels = c("Medium","High","Very High")))

unique(ageOc$Subproject)

# global typhi 

library(knitr)
library(tidyr)

tableData <- ageOc |>
  group_by(Subproject,Incidence) |>
  summarise(Count=n(), .groups="drop") |>
  pivot_wider(names_from = Incidence,values_from = Count, values_fill = 0)
kable(tableData)


bounds <- list()
for(i in 1:max(ageOc$Calculated_age_in_years)){
  bounds[[i]] <- c(i-1,i)
}
k <- length(bounds)
bin_size <- rep(1,k)

ni <- length(unique(ageOc$Incidence)) # for fully flexible model
np <- length(unique(ageOc$Subproject))

y <- matrix(nrow=np,ncol=k)
whichincidence <- rep(NA,np) # for fully flexible model

for(p in 1:np){
  study <- unique(ageOc$Subproject)[p]
  years <- filter(ageOc,Subproject==study)$Calculated_age_in_years
  for(i in 1:k){
    y[p,i] <- sum( bounds[[i]][1]<=years & years<bounds[[i]][2] )
  }
  whichincidence[p] <- which(unique(ageOc$Incidence)==unique(filter(ageOc,Subproject==study)$Incidence))
}

incidence <- matrix(NA,np,2)
for(p in 1:np){
  if(whichincidence[p]==1){
    incidence[p,] <- c(0,0)
  }
  if(whichincidence[p]==2){
    incidence[p,] <- c(1,0)
  }
  if(whichincidence[p]==3){
    incidence[p,] <- c(0,1)
  }
}
# Medium, High, Very High
# 0,0 - 1,0 - 0,1

unique(ageOc$Subproject)
whichincidence
incidence
y

StanData <- list(
  K = k,
  Np = np,
  BinSize = bin_size,
  Incidence = incidence,
  Y = y
)

StanMod <- cmdstan_model("Incidence_4.2.stan")

StanInit <- function(){
  return(list(
    beta = rnorm(1),
    alpha = rnorm(2),
    sigma_region = rlnorm(1),
    sigma_study = rlnorm(1)
  ))
}

mfit <- StanMod$sample(
  data = StanData,
  init = StanInit,
  parallel_chains = 4,
  refresh = 400
)

draws_mfitInc <- as_draws_df(mfit)

# summary(subset_draws(draws_mfit,c("sigma_region","sigma_study")))
# mcmc_trace(subset_draws(draws_mfit,c("sigma_region","sigma_study")))

summary(subset_draws(draws_mfitInc,c("alpha","sigma_overall","sigma_study")))
mcmc_trace(subset_draws(draws_mfitInc,c("alpha","sigma_overall","sigma_study")))


# create incidence caterpillar
sum_mfit <- summary(subset_draws(draws_mfitInc,"p_incidence"))
caterpillar_incidence <- list()
for(j in 1:3){
  caterpillar_incidence[[j]] <-  list(x=1:k,y=rep(NA,k),l=rep(NA,k),u=rep(NA,k))
  sum_mfit_j <- sum_mfit[seq(j,3*k,by=3),]
  for(i in 1:k){
    caterpillar_incidence[[j]]$y[i] <- as.numeric(sum_mfit_j[i,2])
    caterpillar_incidence[[j]]$l[i] <- as.numeric(sum_mfit_j[i,6])
    caterpillar_incidence[[j]]$u[i] <- as.numeric(sum_mfit_j[i,7])
  }
}


# create study caterpillars
sum_mfit <- summary(subset_draws(draws_mfitInc,"p_study"))
caterpillar_study <- list()
for(j in 1:np){
  caterpillar_study[[j]] <-  list(x=1:k,y=rep(NA,k),l=rep(NA,k),u=rep(NA,k))
  sum_mfit_j <- sum_mfit[seq(j,np*k,by=np),]
  for(i in 1:k){
    caterpillar_study[[j]]$y[i] <- as.numeric(sum_mfit_j[i,2])
    caterpillar_study[[j]]$l[i] <- as.numeric(sum_mfit_j[i,6])
    caterpillar_study[[j]]$u[i] <- as.numeric(sum_mfit_j[i,7])
  }
}


#png("../Model Output/Model Plots/Incidence_overall.png",width=2400,height=1600,res=250)
# plot p_incidence
colours <- c("deepskyblue","gold","red")
for(j in 1:ni){
  if(j==1){
    plot(caterpillar_incidence[[j]], pch=16, ylab="Proportion", xlab="Age (years)",xaxt="n",
         main="Salmonella Typhi age-distribution by Incidence with 90% CI",ylim=c(0,0.1), col=colours[j])
  }else{
    points(caterpillar_incidence[[j]], pch=16, col=colours[j])
  }
  
  arrows(x0=caterpillar_incidence[[j]]$x,y0=caterpillar_incidence[[j]]$l,y1=caterpillar_incidence[[j]]$u,
         angle=90,code=0,length=0.1, col=colours[j])
  axis(1, caterpillar_incidence[[j]]$x, labels=caterpillar_incidence[[j]]$x)
}
legend("topright",legend=unique(ageOc$Incidence),col=colours,pch=16)
#dev.off()

#png("../Model Output/Model Plots/Incidence_study.png",width=2400,height=1600,res=250)
# plot p_study
par(mfrow=c(3,5), mar=c(4,2,3,1), oma=c(3,2,1,1))
for(j in 1:np){
  plot(caterpillar_study[[j]], pch=16, ylab="Proportion", xlab="Age (years)",xaxt="n",
       main=unique(ageOc$Subproject)[j],ylim=c(0,max(caterpillar_study[[j]]$u)), col=colours[whichincidence[j]],cex=0.75)
  
  arrows(x0=caterpillar_study[[j]]$x,y0=caterpillar_study[[j]]$l,y1=caterpillar_study[[j]]$u,
         angle=90,code=0,length=0.1, col=colours[whichincidence[j]])
  axis(1, caterpillar_study[[j]]$x, labels=caterpillar_study[[j]]$x)
  legend("topright",col=colours[whichincidence[j]],pch=16,legend=unique(ageOc$Incidence)[whichincidence[j]])
}
#dev.off()





