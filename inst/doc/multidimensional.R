## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6, fig.height = 4)

## ----message = FALSE----------------------------------------------------------
library(mirtCAT)

## -----------------------------------------------------------------------------
set.seed(5)
nitems <- 80
a <- matrix(0, nitems, 2)
a[1:40, 1] <- rlnorm(40, .2, .3)
a[41:80, 2] <- rlnorm(40, .2, .3)
a[c(1:10, 41:50), ] <- rlnorm(40, .2, .3)   # within-item multidimensional
pars <- data.frame(a1 = a[,1], a2 = a[,2], d = rnorm(nitems))

sigma <- matrix(c(1, .5, .5, 1), 2)
mo <- generate.mirt_object(pars, itemtype = '2PL', latent_covariance = sigma)
coef(mo, simplify = TRUE)$cov

## -----------------------------------------------------------------------------
N <- 50
Theta <- matrix(rnorm(N * 2), N) %*% chol(sigma)
pats <- generate_pattern(mo, Theta = Theta)

## -----------------------------------------------------------------------------
res <- mirtCAT(mo = mo, local_pattern = pats[1, ], criteria = 'DPrule',
               design = list(min_SEM = c(0.4, 0.4), max_items = 40))
print(res)
plot(res)

## -----------------------------------------------------------------------------
crits <- c('Drule', 'DPrule', 'Trule', 'Arule', 'Erule')
out <- t(sapply(crits, function(cr){
    r <- mirtCAT(mo = mo, local_pattern = pats, criteria = cr,
                 design = list(min_SEM = 0.4, max_items = 40), progress = FALSE)
    est <- t(sapply(r, function(x) x$thetas))
    c(length = mean(sapply(r, function(x) length(x$items_answered))),
      RMSE_1 = sqrt(mean((est[,1] - Theta[,1])^2)),
      RMSE_2 = sqrt(mean((est[,2] - Theta[,2])^2)))
}))
round(out, 3)

## -----------------------------------------------------------------------------
res_w <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'Trule',
                 design = list(weights = c(0.8, 0.2), min_SEM = c(0.3, 0.5),
                               max_items = 40), progress = FALSE)
items <- unlist(lapply(res_w, function(x) x$items_answered))
prop.table(table(factor(items > 40, labels = c('trait 1 items', 'trait 2 items'))))
round(colMeans(t(sapply(res_w, function(x) x$SE_thetas))), 3)

## -----------------------------------------------------------------------------
block1 <- 1:40
block2 <- 41:80

blocked <- function(design, person, test){
    answered <- na.omit(extract.mirtCAT(person, 'items_answered'))
    n1 <- sum(answered %in% block1)
    n2 <- sum(answered %in% block2)
    if(n1 < 12L)
        return(findNextItem(person = person, design = design, test = test,
                            criteria = 'DPrule', subset = block1))
    if(n2 < 12L)
        return(findNextItem(person = person, design = design, test = test,
                            criteria = 'DPrule', subset = block2))
    NA
}

res_b <- mirtCAT(mo = mo, local_pattern = pats[1, ],
                 design = list(customNextItem = blocked))
res_b$items_answered
print(res_b)

## -----------------------------------------------------------------------------
round(head(res_b$thetas_SE_history, 14), 3)

## -----------------------------------------------------------------------------
CATdesign <- mirtCAT(mo = mo, criteria = 'Drule', design_elements = TRUE)
head(round(computeCriteria(CATdesign, criteria = 'Drule'), 3))
computeCriteria(CATdesign, criteria = 'Drule', info_mats = TRUE)[[1]]

