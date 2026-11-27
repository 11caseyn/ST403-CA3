#Excercise 3

#1
df <- with(mtcars, data.frame(y = mpg, x1 = disp, x2 = hp, x3 = wt))
#2
nll_lm <- function(data, par) {
  
  beta0 <- par[1]
  beta1 <- par[2]
  beta2 <- par[3]
  beta3 <- par[4]
  sigma <- par[5]
  yhat <- beta0 + beta1 * data$x1 +
    beta2 * data$x2 +
    beta3 * data$x3
  residuals <- data$y - yhat
  -sum(dnorm(residuals, mean = 0, sd = sigma, log = TRUE))
}

#3
fit <- optim(par = c(mean(df$y), 0, 0, 0, sd(df$y)),
             fn = nll_lm,
             data = df,
             method = "L-BFGS-B",
             lower = c(-Inf, -Inf, -Inf, -Inf, 0.001),
             upper = c(Inf, Inf, Inf, Inf, Inf),
             control = list(parscale = c(10, 0.01, 0.01, 1, 1),
                            maxit = 10000))
fit$par
fit$convergence

#4
# It was necessary because optim() minimises the function, implementing the negative log-likelihood gives the same estimates as maximum likelihood estimates.

#5
X <- model.matrix(y ~ x1 + x2 + x3, data = df)
y <- df$y

beta_hat <- solve(t(X) %*% X) %*% t(X) %*% y
beta_hat
#compoare
cbind(optim = fit$par[1:4], Matrix = beta_hat)

#6
yhat <- X %*% beta_hat
residuals <- y - yhat
n <- nrow(X)
p <- ncol(X)

sigma_hat <- sqrt(sum(residuals^2) / (n - p))
sigma_hat

c(optim = fit$par[5], Matrix = sigma_hat)

#8
fit <- optim(par = c(mean(df$y), 0, 0, 0, sd(df$y)),
             fn = nll_lm,
             data = df,
             method = "L-BFGS-B",
             lower = c(-Inf, -Inf, -Inf, -Inf, 0.001),
             upper = c(Inf, Inf, Inf, Inf, Inf),
             control = list(parscale = c(10, 0.01, 0.01, 1, 1),
                            maxit = 10000),
             hessian = TRUE)

SE <- sqrt(diag(solve(fit$hessian)))

SE[1:4]

#Exercise 4
model <- lm(y ~ x1 + x2 + x3, data = df)

coef(model)
sigma(model)