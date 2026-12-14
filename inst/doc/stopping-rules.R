## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6, fig.height = 4)

## ----message = FALSE----------------------------------------------------------
library(mirtCAT)

set.seed(10)
nitems <- 100
pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems, 0, 1.25))
mo <- generate.mirt_object(pars, itemtype = '2PL')
pat <- generate_pattern(mo, Theta = 0.8)

# helper to summarise a session
show <- function(res) c(n_items = length(res$items_answered),
                        theta = round(res$thetas[1], 3),
                        SE = round(res$SE_thetas[1], 3))

## -----------------------------------------------------------------------------
rbind(SE_0.4 = show(mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI',
                            design = list(min_SEM = 0.4))),
      SE_0.3 = show(mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI')),
      SE_0.25 = show(mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI',
                             design = list(min_SEM = 0.25))))

## -----------------------------------------------------------------------------
rbind(min_15 = show(mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI',
                            design = list(min_SEM = 0.4, min_items = 15))),
      max_20 = show(mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI',
                            design = list(min_SEM = 0.2, max_items = 20))))

## -----------------------------------------------------------------------------
show(mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI',
             design = list(min_items = 25, max_items = 25)))

## -----------------------------------------------------------------------------
show(mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI',
             design = list(min_SEM = 0.1, delta_thetas = 0.03, min_items = 10)))

## ----eval = FALSE-------------------------------------------------------------
# # end the GUI session after 20 minutes
# res <- mirtCAT(df, mo, criteria = 'MI', design = list(max_time = 20 * 60))

## -----------------------------------------------------------------------------
pats <- generate_pattern(mo, Theta = matrix(c(-1.5, 0.1, 1.5)))
res_ci <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI',
                  design = list(classify = 0, classify_CI = 0.95, min_SEM = 0.2))
t(sapply(res_ci, show))
sapply(res_ci, function(x) x$classification)

## -----------------------------------------------------------------------------
pat_cut <- generate_pattern(mo, Theta = 0)
res_cut <- mirtCAT(mo = mo, local_pattern = pat_cut, criteria = 'MI',
                   design = list(classify = 0, classify_CI = 0.95, max_items = 10))
res_cut$classification

## -----------------------------------------------------------------------------
res_sprt <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI',
                    design = list(sprt_lower = -0.3, sprt_upper = 0.3,
                                  min_SEM = 0.2))
t(sapply(res_sprt, show))
sapply(res_sprt, function(x) x$classification)

## -----------------------------------------------------------------------------
myStop <- function(design, person, test){
    SE <- extract.mirtCAT(person, 'thetas_SE')
    resp <- extract.mirtCAT(person, 'responses')
    answered <- na.omit(extract.mirtCAT(person, 'items_answered'))
    last5 <- tail(resp[answered], 5)
    narrow <- 2 * qnorm(.95) * SE[1] < 1
    struggling <- length(last5) == 5 && all(last5 == 0)
    narrow || struggling
}

res_cs <- mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI',
                  design = list(customStop = myStop, min_items = 5, min_SEM = 0.1))
show(res_cs)
res_cs$terminated_early

## -----------------------------------------------------------------------------
stableStop <- function(design, person, test){
    hist <- extract.mirtCAT(person, 'thetas_history')
    if(nrow(hist) < 4) return(FALSE)
    all(abs(diff(tail(hist[,1], 4))) < 0.05)
}
res_only <- mirtCAT(mo = mo, local_pattern = pat, criteria = 'MI',
                    design = list(customStop = stableStop, customStop_only = TRUE))
show(res_only)

