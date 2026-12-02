
data {
  int<lower=0> K;
  int<lower=0> Nr;
  int<lower=0> Np;
  
  row_vector[K] BinSize;
  array[Np] int Region;
  array[Np,K] int<lower=0> Y;
}

parameters {
  real beta;
  vector[K-1] epsilon_overall;
  real<lower=0> sigma_overall;
  
  array[Nr,K-1] real epsilon_region;
  real<lower=0> sigma_region;
  
  array[Np,K-1] real epsilon_study;
  real<lower=0> sigma_study;
  
}

transformed parameters {
  // overall level
  simplex[K] p_overall;
  vector[K] eta_overall;
  
  for(i in 1:(K-1)){
    eta_overall[i] = (sigma_overall*BinSize[1:i])*epsilon_overall[1:i];
  }
  eta_overall[K] = 0;//beta;
  p_overall = softmax(eta_overall);
  
  
  
  // study and regional level
  array[Np] simplex[K] p_study;
  array[Np] vector[K] eta_study;
  
  for(i in 1:Np){
    for( j in 1:(K-1) ){
      eta_study[i,j] = log(p_overall[j]/p_overall[K]) + sigma_study*epsilon_study[i,j] + sigma_region*epsilon_region[Region[i],j];
    }
    eta_study[i,K] = 0;
    
    p_study[i,] = softmax(eta_study[i,]);
  }
}

model {
  epsilon_overall[1] ~ student_t(3,0,1);
  epsilon_overall[2:(K-1)] ~ normal(0,1);
  
  for(i in 1:Nr){
    epsilon_region[i,] ~ normal(0,1);
  }
  for(i in 1:Np){
    epsilon_study[i,] ~ normal(0,1);
    Y[i,] ~ multinomial(p_study[i,]);
  }
  
  // priors
  beta ~ student_t(3,0,1);
  sigma_overall ~ student_t(3,0,1);
  sigma_region ~ student_t(3,0,1);
  sigma_study ~ student_t(3,0,1);
}

generated quantities {
  array[Nr] simplex[K] p_region;
  array[Nr] vector[K] eta_region;
  
  for(i in 1:Nr){
    for(j in 1:(K-1)){
      eta_region[i,j] = log(p_overall[j]/p_overall[K]) + sigma_region*epsilon_region[i,j];
    }
    eta_region[i,K] = 0;
    
    p_region[i,] = softmax(eta_region[i,]);
  }
}




