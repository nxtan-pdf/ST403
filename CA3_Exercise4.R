#1.
df <- with(mtcars, data.frame(y=mpg, x1=disp, x2=hp, x3=wt))

#2.
nll_lm <- function(data, par) {
  beta0 <- par[1]
  beta1 <- par[2]
  beta2 <- par[3]
  beta3 <- par[4]
  sigma <- par[5]
  
  mu <- beta0 + beta1*data$x1 + beta2*data$x2 + beta3*data$x3
  residuals <- data$y - mu
  
  llik <- dnorm(residuals, mean = 0, sd = sigma, log = TRUE)
  return(-sum(llik))
}

#3.
#?optim
inits <- c(mean(df$y), 0, 0, 0, sd(df$y))

fit <- optim(inits, nll_lm, data = df, 
             method = "L-BFGS-B", lower = c(-Inf, -Inf, -Inf, -Inf, 1e-08), upper = rep(Inf, 5))
fit$par[1:4]
fit$par[5] 

#4.
# It is necessary to implement the negative log-likelihood function because optim() minimises by default. Minimising the negative log-likelihood gives the same parameter estimates as masximising the log-likelihood.

#5. 
X <- cbind(1, as.matrix(df[, c("x1", "x2", "x3")]))
y <- df$y

beta <- solve(t(X) %*% X) %*% t(X) %*% y
cbind(matrix = as.vector(beta), optim = fit$par[1:4])

#6.
residuals <- y - X %*% beta
sigma <- sqrt(sum(residuals^2) / (nrow(X) - ncol(X)))
c(matrix = sigma, optim = fit$par[5])

#7.
# In part 6, the answers are different because the matrix divides the residual sum of squares by n-p while maximum likelihood divides by n giving it a smaller estimate.  

#8.
fit <- optim(inits, nll_lm, data = df,
             method = "L-BFGS-B",
             lower = c(-Inf, -Inf, -Inf, -Inf, 1e-08),
             upper = rep(Inf, 5),
             hessian = TRUE)

sqrt(diag(solve(fit$hessian)))[1:4]

## 3.4 Exercise 4
mod <- lm(y ~ x1 + x2 + x3, data = df)
coef(mod)
summary(mod)$sigma