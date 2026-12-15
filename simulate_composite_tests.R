# simulate incorporation bias 
N <- 10000

# prevalence
p <- 0.1


alpha_1 <- 0.7
beta_1 <- 0.99

alpha_2 <- 0.95
beta_2 <- 0.6

# simulate disease
D <- rbinom(N, 1, p)
# simulate test one
T1 <- (D == 1)*rbinom(N,1, alpha_1) + (D == 0)*rbinom(N,1, 1-beta_1)
T2 <- (D == 1)*rbinom(N,1, alpha_2) + (D == 0)*rbinom(N,1, 1-beta_2)

C_and <- T1*T2
C_or <- 1 - (1-T1)*(1-T2)

table(D,T1)
table(D,T2)

table(D,C_and)
table(C_and,T1)

table(D,C_or)
table(C_or,T1)


# calculate log-likelihood for a fixed prevalence sensitivity and 
# specificity
log_likelihood <- function(T1,T2,p,alpha_1,alpha_2,beta_1,beta_2){
  test_one_true <- alpha_1^T1*(1-alpha_1)^T1
  test_one_false <- (1-beta_1)^T1*(beta_1)^T1
  test_two_true <- alpha_2^T2*(1-alpha_2)^T2
  test_two_false <- (1-beta_2)^T2*(beta_2)^T2
  
  inner_log <- p*test_one_true*test_two_true + (1-p)*test_one_false*test_two_false
  
  return(sum(log(inner_log)))
}


