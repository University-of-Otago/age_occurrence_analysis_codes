
data {
  int<lower=0> K;
  int<lower=0> Np;
  
  row_vector[K] BinSize;
  array[Np] row_vector[2] Incidence;
  array[Np,K] int<lower=0> Y;
}

parameters {
  vector[K-1] epsilon_overall;
  real<lower=0> sigma_overall;
  
  array[Np,K-1] real epsilon_study;
  real<lower=0> sigma_study;
  
  vector[2] alpha;
}

transformed parameters {
  // overall regional level
  simplex[K] p_overall;
  vector[K] eta_overall;
  
  for(i in 1:(K-1)){
    eta_overall[i] = (sigma_overall*BinSize[1:i])*epsilon_overall[1:i];
  }
  eta_overall[K] = 0;
  p_overall = softmax(eta_overall);
  
  
  // study level with incidence parameter
  array[Np] simplex[K] p_study;
  array[Np] vector[K] eta_study;
  
  for(i in 1:Np){
    for( j in 1:(K-1) ){
      eta_study[i,j] = log(p_overall[j]/p_overall[K]) + sigma_study*epsilon_study[i,j] + Incidence[i,]*alpha*j;
    }
    eta_study[i,K] = 0;
    
    p_study[i,] = softmax(eta_study[i,]);
  }
}

model {
  epsilon_overall[1] ~ student_t(3,0,1);
  epsilon_overall[2:(K-1)] ~ normal(0,1);
  
  for(i in 1:Np){
    epsilon_study[i,] ~ normal(0,1);
    Y[i,] ~ multinomial(p_study[i,]);
  }
  
  // priors
  alpha ~ student_t(3,0,1);
  sigma_overall ~ student_t(3,0,1);
  sigma_study ~ student_t(3,0,1);
}

generated quantities {
  array[3] simplex[K] p_incidence;
  array[3] vector[K] eta_incidence;

  for(i in 1:3){
    for(j in 1:(K-1)){
      eta_incidence[i,j] = log(p_overall[j]/p_overall[K]) + (i==2)*alpha[1]*j + (i==3)*alpha[2]*j;
    }
    eta_incidence[i,K] = 0;

    p_incidence[i,] = softmax(eta_incidence[i,]);
  }
}




