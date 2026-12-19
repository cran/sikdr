## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## -----------------------------------------------------------------------------
library(sikdr)
set.seed(1)
n <- 200
b0 <- c(1, 1, 0) / sqrt(2)
x <- matrix(rnorm(n * 3), n, 3)
e <- ifelse(runif(n) < 0.7, rnorm(n, -0.9, 0.5), rnorm(n, 2.1, 0.3))  # skewed, bimodal
y <- sin(2 * drop(x %*% b0)) + e
fit <- sikdr(x, y)
fit

## -----------------------------------------------------------------------------
acos(abs(sum(fit$beta * b0))) * 180 / pi

## -----------------------------------------------------------------------------
round(vcov(fit), 5)

## -----------------------------------------------------------------------------
sikdr_test(fit, beta = rbind(truth = b0, wrong = c(1, 0, 0)))

## -----------------------------------------------------------------------------
cs <- sikdr_confset(fit, draws = 50)
nrow(cs$accepted)
cs$max_angle * 180 / pi

## -----------------------------------------------------------------------------
set.seed(2)
P <- 200
xh <- matrix(rnorm(n * P), n, P)
yh <- sin(2 * drop(xh[, 1:2] %*% c(1, 1)) / sqrt(2)) + e
sh <- sikdr_screen(xh, yh, size = 5, tuning = "reference", covariance = FALSE)
sh$selected
round(sh$beta[sh$selected], 3)

## ----eval = FALSE-------------------------------------------------------------
# data(energy)
# X <- as.matrix(energy[, c("relative_compactness", "surface_area", "wall_area",
#                           "overall_height", "orientation", "glazing_area",
#                           "glazing_area_distribution")])
# Y <- energy$heating_load
# nmse <- function(fit_dir, xtr, ytr, xte, yte) {
#   pred <- index_predict(xtr, ytr, xte, fit_dir)$pred
#   mean((yte - pred)^2) / var(ytr)
# }
# set.seed(20261124)
# splits <- lapply(1:30, function(i) sample.int(768, 576))  # all splits drawn before fitting
# res <- t(sapply(splits, function(tr) {
#   mu <- colMeans(X[tr, ])
#   e <- eigen(crossprod(sweep(X[tr, ], 2, mu)) / 576, symmetric = TRUE)
#   W <- e$vectors %*% (t(e$vectors) / sqrt(e$values))
#   ztr <- sweep(X[tr, ], 2, mu) %*% W
#   zte <- sweep(X[-tr, ], 2, mu) %*% W
#   ys <- (Y[tr] - mean(Y[tr])) / sqrt(mean((Y[tr] - mean(Y[tr]))^2))
#   mave <- drop(MAVE::mave.compute(ztr, ys, method = "MEANMAVE", max.dim = 1,
#                                   screen = ncol(ztr))$dir[[1]])
#   c(sikdr = nmse(sikdr(ztr, Y[tr], covariance = FALSE)$beta, ztr, Y[tr], zte, Y[-tr]),
#     sikdr_r = nmse(sikdr(ztr, Y[tr], "reference", FALSE)$beta, ztr, Y[tr], zte, Y[-tr]),
#     mave = nmse(mave, ztr, Y[tr], zte, Y[-tr]))
# }))
# colMeans(res)

## -----------------------------------------------------------------------------
b <- read.csv(system.file("extdata", "energy_benchmark.csv", package = "sikdr"))
round(colMeans(b[, c("sikdr", "sikdr_r", "mave")]), 5)

