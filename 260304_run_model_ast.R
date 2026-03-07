# data input
W_iso <- matrix(0, nrow = 288, ncol = 288)
for (x in 0:23) {
  for (y in 1:12) {
    if (x > 0)  W_iso[x * 12 + y, (x - 1) * 12 + y] <- 1
    if (x < 23) W_iso[x * 12 + y, (x + 1) * 12 + y] <- 1
    if (y > 1)  W_iso[x * 12 + y, x * 12 + y - 1] <- 1
    if (y < 12) W_iso[x * 12 + y, x * 12 + y + 1] <- 1
  }
}

W_anix <- matrix(0, nrow = 288, ncol = 288)
for (x in 0:23) {
  for (y in 1:12) {
    if (y > 1)  W_anix[x * 12 + y, x * 12 + y - 1] <- 1
    if (y < 12) W_anix[x * 12 + y, x * 12 + y + 1] <- 1
  }
}
W_aniy <- matrix(0, nrow = 288, ncol = 288)
for (x in 0:23) {
  for (y in 1:12) {
    if (x > 0)  W_aniy[x * 12 + y, (x - 1) * 12 + y] <- 1
    if (x < 23) W_aniy[x * 12 + y, (x + 1) * 12 + y] <- 1
  }
}

a_24_3 <- array(data3$ratio24, dim = c(288, 3))
data.list_24_3_a <- list(I = 288, X = data3$X[1:288], Y = data3$Y[1:288], T = 2, 
                         A_init = a_24_3[ , 1], A = a_24_3[ , -1], 
                         W_x = W_anix, W_y = W_aniy)

# initial values
inits1 <- list(r = rep(0, 288),
               tau = 0,
               alpha =0, 
               a = 1,
               r_mean = 0,
               s_A = 0)
inits.list <- list(inits1)
inits.list[[1]]$.RNG.name <- "base::Mersenne-Twister"
inits.list[[1]]$.RNG.seed <- 1
inits.list[[2]]$.RNG.name <- "base::Mersenne-Twister"
inits.list[[2]]$.RNG.seed <- 12
inits.list[[3]]$.RNG.name <- "base::Mersenne-Twister"
inits.list[[3]]$.RNG.seed <- 123
inits.list[[4]]$.RNG.name <- "base::Mersenne-Twister"
inits.list[[4]]$.RNG.seed <- 1234

data.list_24_1$A[170, 1] = 1.000000
data.list_24_1$A[182, 1] = 1.000000

# model run
library(rstan)
rstan_options(auto_write=TRUE)
options(mc.cores=parallel::detectCores())

fit_ast_24_3 <- stan(file = '260304_model_ast.stan', 
                      data = data.list_24_3_a, 
                      iter = 9500, 
                      warmup = 500, 
                      thin = 5, 
                      chains = 4,
                      seed = 123)
summary(fit_ast_24_3)$summary
print(fit_ast_24_3, pars=c("tau", "alpha", "a", "r_mean", "s_A", "lp__"), probs=c(.25, .50, .75))

# result visualization
library(ggplot2)
library(ggfortify)
traceplot(fit_ast_24_3, pars=("r"))
stan_hist(fit_ast_24_3, pars=("r[1]"))
stan_hist(fit_ast_24_3, pars=("r[2]"))
