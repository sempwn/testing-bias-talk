library(epiR)

# Number of individuals tested
n <- 10000

# Number testing positive
positive <- 1200

# Diagnostic test characteristics
se <- 0.95
sp <- 0.95

# apparent prevalence 
ap <- positive / n
jouden_index = se + sp - 1
rg_estimate <- (ap + sp - 1)/(se + sp - 1)

# Blaker's 95% CI
qu <- qbinom(0.975,n,ap)/n
ql <- qbinom(0.025,n,ap)/n
rg_l <- (ql + sp - 1)/(se + sp - 1)
rg_u <- (qu + sp - 1)/(se + sp - 1)

print(paste(
  round(rg_estimate*100,1),
  "(",round(100*rg_l,1),
  round(100*rg_u,1),")")
)


# implementation
# Calculate adjusted prevalence and 95% CI
res <- epi.prev(
  pos = positive,
  tested = n,
  method = "blaker",
  conf.level = 0.95,
  units = 100,
  tp.method = "rogan.gladen",
  se = se,
  sp = sp
)

print(res$tp)