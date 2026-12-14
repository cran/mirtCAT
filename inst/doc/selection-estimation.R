## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6, fig.height = 4)

## ----message = FALSE----------------------------------------------------------
library(mirtCAT)

set.seed(1)
nitems <- 40
pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems))
mo <- generate.mirt_object(pars, itemtype = '2PL')

# a single simulee with true theta = 1
pat <- generate_pattern(mo, Theta = 1)

## -----------------------------------------------------------------------------
crits <- c('seq', 'random', 'MI', 'MEPV', 'MLWI', 'MPWI', 'MEI', 'KL')
out <- t(sapply(crits, function(cr){
    res <- mirtCAT(mo = mo, local_pattern = pat, criteria = cr,
                   design = list(min_SEM = 0.4))
    c(n_items = length(res$items_answered), theta = res$thetas,
      SE = res$SE_thetas)
}))
round(out, 3)

## -----------------------------------------------------------------------------
methods <- c('MAP', 'EAP', 'ML', 'WLE')
hist <- lapply(methods, function(m){
    res <- mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI', method = m,
                   design = list(min_SEM = 0.4))
    data.frame(method = m, item = seq_len(nrow(res$thetas_history)) - 1,
               theta = res$thetas_history[,1])
})
hist <- do.call(rbind, hist)
lattice::xyplot(theta ~ item, groups = method, data = hist, type = 'b',
                auto.key = list(space = 'right'), abline = list(h = 1, lty = 2),
                xlab = 'Items administered', ylab = expression(hat(theta)))

## -----------------------------------------------------------------------------
res1 <- mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI', start_item = 'MI',
                design = list(min_SEM = 0.4))
res2 <- mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI', start_item = 'MI',
                design = list(min_SEM = 0.4, thetas.start = 1.5))
head(res1$items_answered)
head(res2$items_answered)

## -----------------------------------------------------------------------------
res_pre <- mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI', method = 'ML',
                   preCAT = list(min_items = 2, max_items = 5, criteria = 'random',
                                 method = 'EAP', response_variance = TRUE),
                   design = list(min_SEM = 0.4))
print(res_pre)
head(res_pre$items_answered)

## -----------------------------------------------------------------------------
CATdesign <- mirtCAT(mo = mo, criteria = 'MI', start_item = 'MI',
                     design_elements = TRUE)
crit <- computeCriteria(CATdesign, criteria = 'MI')
head(round(crit, 3))
(item <- findNextItem(CATdesign))
which.max(crit)

## -----------------------------------------------------------------------------
CATdesign <- updateDesign(CATdesign, new_item = item, new_response = 1)
extract.mirtCAT(CATdesign$person, 'thetas')
findNextItem(CATdesign)

## -----------------------------------------------------------------------------
head(findNextItem(CATdesign, all_index = TRUE))
findNextItem(CATdesign, criteria = 'MEPV')

## -----------------------------------------------------------------------------
CATdesign <- updateDesign(CATdesign, new_item = findNextItem(CATdesign),
                          new_response = 0)
na.omit(extract.mirtCAT(CATdesign$person, 'items_answered'))
extract.mirtCAT(CATdesign$person, 'thetas_history')
extract.mirtCAT(CATdesign$person, 'thetas_SE_history')

## -----------------------------------------------------------------------------
set.seed(2)
nitems_gr <- 20
d <- t(apply(matrix(rnorm(nitems_gr * 3), nitems_gr), 1, sort, decreasing = TRUE))
gpars <- data.frame(a1 = rlnorm(nitems_gr, .2, .3), d1 = d[,1] + 1,
                    d2 = d[,2], d3 = d[,3] - 1)
mo_gr <- generate.mirt_object(gpars, itemtype = 'graded')
pat_gr <- generate_pattern(mo_gr, Theta = -0.5)
pat_gr[1:10]

res_gr <- mirtCAT(mo = mo_gr, local_pattern = pat_gr, criteria = 'MEPV',
                  start_item = 'MI', method = 'EAP', design = list(min_SEM = 0.4))
print(res_gr)

