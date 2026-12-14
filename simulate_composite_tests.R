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
