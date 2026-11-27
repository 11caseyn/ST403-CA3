install.packages("IMIFA")
library(IMIFA)

#Excersise 1
#1
class(olive)
attributes(olive)
class(olive) <- c("mydf", class(olive))
class(olive)

#2
print.mydf <- function(x, n = 5,...) {
  rows <- min(n,nrow(x))
  coll <- min(n, ncol(x))
  print.data.frame(x[1:rows, 1:coll], ...)
}
print(olive)
#3
print(olive[-1, ])
class(olive[-1, ])
#the first row is removed from the data frame, the classes remain  the same

#4
print.mydf <- function(x, n = 5, ...) {
  rows <- min(n, nrow(x))
  coll <- min(n, ncol(x))
  if (n > nrow(x) || n > ncol(x)) {
    warning("n exceeds the dimensions of the input")
  }
  message("Printing the first ", rows, " rows and ", coll, " columns")
  print.data.frame(x[1:rows, 1:coll, drop = FALSE], ...)
}
print(olive, n = 20)

#5
?density
#function
max_dens <- function(x, ...) {
  UseMethod("max_dens")
}
#method
max_dens.density <- function(x, ...) {
  i <- which.max(x$y)
  
  c(x = x$x[i], y = x$y[i])
}
den <- density(olive$palmitic)
max_dens(den)

#6
olive_num <- olive[sapply(olive, is.numeric)]
#density peak
den_peak <- vapply(olive_num, function(x) {
  max_dens(density(x, kernel = "epanechnikov"))
}, FUN.VALUE = numeric(2))

rownames(den_peak) <- c("x", "y")
den_peak

#7
d <- density(olive$stearic, kernel = "epanechnikov")
peak <- max_dens(d)
plot(d, main = "Density of Stearic", xlab = "Stearic")
segments(x0 = peak["x"], y0 = 0,
         x1 = peak["x"], y1 = peak["y"],
         col = "red")

#Excercise 2
#1
f <- function(x) {
  x + 3
}
g <- function(x) {
  x^2 - 4
}

#2
curve(f, from = -4, to = 4, ylim = c(-6, 12),
      col = "purple", xlab = "x", ylab = "y",
      main = "Plot of f(x) and g(x)")
curve(g, from = -4, to = 4, col = "red", add = TRUE)

#3
r1 <- uniroot(function(x) f(x) - g(x),
              interval = c(-4, 0), tol = 1e-08)

r2 <- uniroot(function(x) f(x) - g(x),
              interval = c(0, 4), tol = 1e-08)

r1$root
r2$root

#4
area_f <- integrate(f, lower = r1$root, upper = r2$root)
area_g <- integrate(g, lower = r1$root, upper = r2$root)
total_area <- area_f$value - area_g$value

total_area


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