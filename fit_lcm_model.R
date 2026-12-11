# fit lcm model

library(cmdstanr)
library(posterior)
library(here)

# data generation
set.seed(123)
# example data size
N <- 1000
# has disease
p <- 0.1

disease_state <- rbinom(N,1,p)
Se1 <- 0.95
Se2 <- 0.8
Sp1 <- 0.5
Sp2 <- 0.99

# outcome association
alpha <- -0.5 
beta <- 2.5

outcome_log_prob <- alpha + beta*disease_state
outcome_prob <- 1/(1 + exp(-outcome_log_prob))
Y <- rbinom(N,1,outcome_prob)

test_one <- (disease_state) * rbinom(N,1,Se1) + (1 - disease_state) * rbinom(N,1,Sp1)
test_two <- (disease_state) * rbinom(N,1,Se2) + (1 - disease_state) * rbinom(N,1,Sp2)

table(disease_state,test_one)

data <- data.frame(disease_state,test_one,test_two,Y)

# Stan data
stan_data <- list(
  N = N,
  T = cbind(test_one, test_two),
  Y = Y
)

# Compile and fit
mod <- cmdstan_model("lcm_example.stan")

fit <- mod$sample(
  data = stan_data,
  chains = 4,
  parallel_chains = 4,
  iter_warmup = 1000,
  iter_sampling = 2000,
  seed = 123
)

saveRDS(fit,here("fits", "example_association_fit.rds"))

# Summarise
fit$summary(
  variables = c("prev", "se", "sp", "alpha", "beta", "OR")
)
