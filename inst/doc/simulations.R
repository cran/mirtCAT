## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6, fig.height = 4)

## ----message = FALSE----------------------------------------------------------
library(mirtCAT)

## -----------------------------------------------------------------------------
set.seed(2024)
nitems <- 100
pars <- data.frame(a1 = rlnorm(nitems, .2, .3),
                   d = rnorm(nitems, 0, 1.25),
                   g = rbeta(nitems, 5, 30))
mo <- generate.mirt_object(pars, itemtype = '3PL')

N <- 100
Theta <- matrix(rnorm(N))
pats <- generate_pattern(mo, Theta = Theta)
dim(pats)

## -----------------------------------------------------------------------------
res <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI', start_item = 'MI',
               method = 'EAP', design = list(min_SEM = 0.3, max_items = 40),
               progress = FALSE)
length(res)
res[[1]]

## -----------------------------------------------------------------------------
est <- sapply(res, function(x) x$thetas)
SEs <- sapply(res, function(x) x$SE_thetas)
len <- sapply(res, function(x) length(x$items_answered))
true <- sapply(res, function(x) x$true_thetas)

c(bias = mean(est - true),
  RMSE = sqrt(mean((est - true)^2)),
  cor = cor(est, true),
  mean_length = mean(len),
  prop_max_length = mean(len == 40))

## -----------------------------------------------------------------------------
bins <- cut(true, breaks = c(-Inf, -1, 1, Inf))
cond <- data.frame(
    n = as.vector(table(bins)),
    bias = tapply(est - true, bins, mean),
    RMSE = tapply(est - true, bins, function(e) sqrt(mean(e^2))),
    length = tapply(len, bins, mean))
round(cond, 3)

## -----------------------------------------------------------------------------
plot(true, est, xlab = expression(theta), ylab = expression(hat(theta)),
     main = 'True vs estimated'); abline(0, 1, lty = 2)
plot(true, len, xlab = expression(theta), ylab = 'Number of items',
     main = 'Test length')

## -----------------------------------------------------------------------------
plot(mo, type = 'info', theta_lim = c(-3, 3))

## -----------------------------------------------------------------------------
used <- unlist(lapply(res, function(x) x$items_answered))
exposure <- tabulate(used, nbins = nitems) / N
summary(exposure)
mean(exposure == 0)   # proportion of bank never used
head(sort(exposure, decreasing = TRUE))

## -----------------------------------------------------------------------------
evaluate <- function(res){
    est <- sapply(res, function(x) x$thetas)
    true <- sapply(res, function(x) x$true_thetas)
    used <- unlist(lapply(res, function(x) x$items_answered))
    c(RMSE = sqrt(mean((est - true)^2)),
      bias = mean(est - true),
      length = mean(sapply(res, function(x) length(x$items_answered))),
      max_exposure = max(tabulate(used, nbins = nitems)) / length(res))
}

designs <- list(
    random_20 = list(criteria = 'random', design = list(min_items = 20, max_items = 20)),
    MI_20 = list(criteria = 'MI', design = list(min_items = 20, max_items = 20)),
    MI_SE.3 = list(criteria = 'MI', design = list(min_SEM = 0.3, max_items = 40)),
    KL_SE.3 = list(criteria = 'KL', design = list(min_SEM = 0.3, max_items = 40))
)

out <- t(sapply(designs, function(d){
    r <- mirtCAT(mo = mo, local_pattern = pats, criteria = d$criteria,
                 start_item = 'random', method = 'EAP', design = d$design,
                 progress = FALSE)
    evaluate(r)
}))
round(out, 3)

## -----------------------------------------------------------------------------
set.seed(1)
start_vals <- matrix(Theta[1:20] + rnorm(20, 0, 0.5))  # noisy prior information
res_start <- mirtCAT(mo = mo, local_pattern = pats[1:20, ], criteria = 'MI',
                     method = 'EAP',
                     start_item = sample(1:nitems, 20),
                     design = list(min_SEM = 0.3, max_items = 40,
                                   thetas.start = start_vals),
                     progress = FALSE)
sapply(res_start, function(x) x$items_answered[1])

## ----eval = FALSE-------------------------------------------------------------
# library(parallel)
# cl <- makeCluster(detectCores() - 1)
# res <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI', cl = cl)
# stopCluster(cl)

## ----eval = FALSE-------------------------------------------------------------
# library(SimDesign)
# Design <- createDesign(criteria = c('MI', 'MEPV'), min_SEM = c(0.3, 0.4))
# 
# Generate <- function(condition, fixed_objects){
#     Theta <- matrix(rnorm(500))
#     generate_pattern(fixed_objects$mo, Theta = Theta)
# }
# 
# Analyse <- function(condition, dat, fixed_objects){
#     res <- mirtCAT(mo = fixed_objects$mo, local_pattern = dat,
#                    criteria = condition$criteria,
#                    design = list(min_SEM = condition$min_SEM),
#                    progress = FALSE)
#     est <- sapply(res, function(x) x$thetas)
#     true <- attr(dat, 'Theta')[,1]
#     c(RMSE = sqrt(mean((est - true)^2)),
#       length = mean(sapply(res, function(x) length(x$items_answered))))
# }
# 
# Summarise <- function(condition, results, fixed_objects) colMeans(results)
# 
# out <- runSimulation(Design, replications = 50, generate = Generate,
#                      analyse = Analyse, summarise = Summarise,
#                      fixed_objects = list(mo = mo), parallel = TRUE)

