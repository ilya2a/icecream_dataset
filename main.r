install.packages("Rdatasets")
install.packages("INLA",
                 repos="https://inla.r-inla-download.org/R/stable")
install.packages("moments")

library("Rdatasets")
library(INLA)
library(moments)

df <- rddata("Icecream")
df$cons = df$cons * 1000

rddocs("Icecream")

lrm <- inla(
  cons ~ income + temp + price,
  family = "gaussian",
  data = df,
  control.compute=list(dic=TRUE, cpo=TRUE))

lrm_2 <- inla(
  cons ~ income + temp + price,
  family = "gaussian",
  data = df,
  control.fixed = list(
    mean = list(income = 0, temp = 4, price = 0),
    prec = list(income = 4, temp = 0.01, price = 0.001)
  ),
  control.compute=list(config = TRUE),
)

gamma_model <- inla(
  cons ~ income + temp + price,
  family = "gamma",
  data = df,
  control.compute = list(dic = TRUE, cpo= TRUE) # Essential for reporting DIC
)

cpo_vals <- gamma_model$cpo$cpo

# Remove any NA values (if present)
cpo_vals <- cpo_vals[!is.na(cpo_vals)]

# Compute negative log-sum CPO
neg_log_sum_cpo <- -sum(log(cpo_vals))

print(neg_log_sum_cpo)

dic_normal <- lrm$dic$dic
print(dic_normal)

cpo_vals <- lrm$cpo$cpo

# Remove failures (CPO = NA)
cpo_vals <- cpo_vals[!is.na(cpo_vals)]

# Compute NSLCPO
NSLCPO_normal <- -sum(log(cpo_vals))

print(NSLCPO_normal)

# # 1. Extract 10,000 samples from the existing model lrm_2
# set.seed(1)
# samples <- inla.posterior.sample(n = 10000, result = lrm_2, seed = 1)
# 
# # 2. Extract the fixed effects for each sample
# # Note: The names must match the 'Fixed effects' labels in your summary
# beta0  <- sapply(samples, function(x) x$latent["(Intercept):1", 1])
# b_inc  <- sapply(samples, function(x) x$latent["income:1", 1])
# b_temp <- sapply(samples, function(x) x$latent["temp:1", 1])
# b_prec <- sapply(samples, function(x) x$latent["price:1", 1])
# 
# # 3. Define your covariate values
# x_income <- 90
# x_temp   <- 70
# x_price  <- 0.265
# 
# # 4. Calculate the linear predictor (mu) for each of the 10,000 samples
# mu_samples <- beta0 + (b_inc * x_income) + (b_temp * x_temp) + (b_prec * x_price)
# 
# # 5. Extract precision and convert to Standard Deviation (sigma)
# prec_samples <- sapply(samples, function(x) x$hyperpar["Precision for the Gaussian observations"])
# sigma_samples <- 1 / sqrt(prec_samples)
# 
# # 6. Generate the posterior predictive draws (adding observation noise)
# set.seed(1)
# y_star <- rnorm(10000, mean = mu_samples, sd = sigma_samples)
# 
# # 7. Calculate the probability
# prob_above_500 <- mean(y_star > 500)
# print(prob_above_500)