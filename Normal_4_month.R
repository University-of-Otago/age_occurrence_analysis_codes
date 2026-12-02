library(dplyr)
library(bayesplot)
library(posterior)
library(cmdstanr)
library(LaplacesDemon)

setwd("~/Documents/Documents - Carlo’s MacBook Air (2)/University Work/2025S3/SummerTyphoidVaccine/Modelling/Normal")
ageOc_raw <- filter(readxl::read_xlsx("../../General/filtered_data.xlsx"),Organism == "Salmonella paratyphi A")

ageOc <- filter(ageOc_raw,(Age_Accuracy=="Month"&!is.na(Birth_month))|Age_Accuracy=="Day")

ageOc <- arrange(ageOc,factor(UN_region, levels = c("Asia","Africa","Oceania", "Americas")))

unique(ageOc$Subproject)

big_name <- "paratyphoid"

bounds <- list()
monthcap <- 61

# first 5 years
for(i in 1:monthcap){
  bounds[[i]] <- c(i-1,i)
}
# remaining years
bounds[[monthcap+1]] <- c(monthcap,monthcap+11) #first period is 61-72 not 60-72
for(j in 2:95){
  bounds[[monthcap+j]] <- c(j+4,j+5)*12 # other periods are whole years
}
bounds

bin_size <- c(rep(1,monthcap),rep(12,95))

k <- length(bounds)

nr <- length(unique(ageOc$UN_region))
np <- length(unique(ageOc$Subproject))

y <- matrix(nrow=np,ncol=k)
whichregion <- rep(NA,np)

for(p in 1:np){
  study <- unique(ageOc$Subproject)[p]
  months <- filter(ageOc,Subproject==study)$Calculated_age_in_months
  for(i in 1:k){
    y[p,i] <- sum( bounds[[i]][1]<=months & months<bounds[[i]][2] )
  }
  whichregion[p] <- which(unique(ageOc$UN_region)==unique(filter(ageOc,Subproject==study)$UN_region))
}
unique(ageOc$Subproject)[1]
whichregion[1]
y[1,]

StanData <- list(
  K = k,
  Nr = nr,
  Np = np,
  BinSize = bin_size,
  Region = whichregion,
  Y = y
)

StanMod <- cmdstan_model("Normal_4.1.stan")

StanInit <- function(){
  return(list(
    beta = rnorm(1),
    sigma_overall = rlnorm(1),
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

draws_mfit <- as_draws_df(mfit)

# summary(subset_draws(draws_mfit,c("sigma_region","sigma_study")))
# mcmc_trace(subset_draws(draws_mfit,c("sigma_region","sigma_study")))

summary(subset_draws(draws_mfit,c("sigma_overall","sigma_region","sigma_study")))
mcmc_trace(subset_draws(draws_mfit,c("sigma_overall","sigma_region","sigma_study")))

saveRDS(draws_mfit,"../Model Output/Model Draws/paraAMonth")


# plots -------------------------------------------------------------------



k <- 60
# create overall caterpillar
sum_mfit <- summary(subset_draws(draws_mfit,"p_overall"))
caterpillar_overall <- list(x=1:k-1,y=rep(NA,k),l=rep(NA,k),u=rep(NA,k))
for(i in 1:k){
  caterpillar_overall$y[i] <- as.numeric(sum_mfit[i,2])
  caterpillar_overall$l[i] <- as.numeric(sum_mfit[i,6])
  caterpillar_overall$u[i] <- as.numeric(sum_mfit[i,7])
}


# create regional caterpillar
sum_mfit <- summary(subset_draws(draws_mfit,"p_region"))
caterpillar_region <- list()
for(j in 1:nr){
  caterpillar_region[[j]] <-  list(x=1:k-1,y=rep(NA,k),l=rep(NA,k),u=rep(NA,k))
  sum_mfit_j <- sum_mfit[seq(j,nr*k,by=nr),]
    for(i in 1:k){
      caterpillar_region[[j]]$y[i] <- as.numeric(sum_mfit_j[i,2])
      caterpillar_region[[j]]$l[i] <- as.numeric(sum_mfit_j[i,6])
      caterpillar_region[[j]]$u[i] <- as.numeric(sum_mfit_j[i,7])
    }
}

# create study caterpillars
sum_mfit <- summary(subset_draws(draws_mfit,"p_study"))
caterpillar_study <- list()
for(j in 1:np){
  caterpillar_study[[j]] <-  list(x=1:k-1,y=rep(NA,k),l=rep(NA,k),u=rep(NA,k))
  sum_mfit_j <- sum_mfit[seq(j,np*k,by=np),]
  for(i in 1:k){
    caterpillar_study[[j]]$y[i] <- as.numeric(sum_mfit_j[i,2])
    caterpillar_study[[j]]$l[i] <- as.numeric(sum_mfit_j[i,6])
    caterpillar_study[[j]]$u[i] <- as.numeric(sum_mfit_j[i,7])
  }
}


# plot p_overall
#png("../Model Output/Model Plots/iNTS_overall_monthHQ.png",width=2400,height=1600,res=250)
plot(caterpillar_overall, pch=16, ylab="yearly proportion", xlab="Age (months)",xaxt="n",
     main=paste(big_name,"overall curve with 90% CI"),ylim=c(0,max(caterpillar_overall$u)), xlim=c(0,60))
arrows(x0=caterpillar_overall$x,y0=caterpillar_overall$l,y1=caterpillar_overall$u,angle=90,code=0,length=0.1)
axis(1, caterpillar_overall$x, labels=caterpillar_overall$x)
#dev.off()

# plot p_region
#png("../Model Output/Model Plots/iNTS_region_monthHQ.png",width=4800,height=1600,res=250)
par(mfrow=c(1,2))
colours <- c("gold","red","deepskyblue","black")
for(j in 1:nr){
  plot(caterpillar_region[[j]]$x, caterpillar_region[[j]]$y, pch=16, ylab="Proportion", xlab="Age (years)",xaxt="n",
       main=paste(big_name, unique(ageOc$UN_region)[j], "age-distribtuon with 90% CI"),xlim=c(0,60),ylim=c(0,max(caterpillar_region[[j]]$u)), col=colours[j])
  
  arrows(x0=caterpillar_region[[j]]$x,y0=caterpillar_region[[j]]$l,y1=caterpillar_region[[j]]$u,
         angle=90,code=0,length=0.1, col=colours[j])
  axis(1, caterpillar_region[[j]]$x, labels=caterpillar_region[[j]]$x)
  legend("topleft",col=colours[j],pch=16,legend=unique(ageOc$UN_region)[j])
}
#dev.off()

# plot p_study
#png("../Model Output/Model Plots/iNTS_study_monthHQ.png",width=4800,height=2400,res=250)
par(mfrow=c(4,3), mar=c(2,2,3,2), oma=c(3,1,1,1))
for(j in 1:np){
  plot(caterpillar_study[[j]], pch=16, ylab="yearly proportion", xlab="Age (months)",xaxt="n", xlim=c(0,60),
       main=unique(ageOc$Subproject)[j],ylim=c(0,max(caterpillar_study[[j]]$u)), col=colours[whichregion[j]])
  
  arrows(x0=caterpillar_study[[j]]$x,y0=caterpillar_study[[j]]$l,y1=caterpillar_study[[j]]$u,
         angle=90,code=0,length=0.1, col=colours[whichregion[j]])
  axis(1, caterpillar_study[[j]]$x, labels=caterpillar_study[[j]]$x)
  legend("topleft",col=colours[whichregion[j]],pch=16,legend=unique(ageOc$UN_region)[whichregion[j]])
}
#dev.off()









