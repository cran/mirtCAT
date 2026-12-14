## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6, fig.height = 4)

## ----message = FALSE----------------------------------------------------------
library(mirtCAT)

set.seed(321)
nitems <- 60
pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems, 0, 1.25))
mo <- generate.mirt_object(pars, itemtype = '2PL')
pats <- generate_pattern(mo, Theta = matrix(c(-1, 0.4, 1.2)))

## ----eval = FALSE-------------------------------------------------------------
# explore <- function(design, person, test){
#     browser()
#     findNextItem(person = person, design = design, test = test)
# }
# res <- mirtCAT(mo = mo, local_pattern = pats[1, ], criteria = 'MI',
#                design = list(customNextItem = explore))

## -----------------------------------------------------------------------------
myMI <- function(design, person, test){
    mo <- extract.mirtCAT(test, 'mo')
    theta <- extract.mirtCAT(person, 'thetas')
    available <- extract.mirtCAT(person, 'items_in_bank')
    info <- sapply(available, function(i) iteminfo(extract.item(mo, i), Theta = theta))
    available[which.max(info)]   # map back to the item's location in the bank
}

res_custom <- mirtCAT(mo = mo, local_pattern = pats[2, ],
                      design = list(customNextItem = myMI, min_SEM = 0.35))
res_MI <- mirtCAT(mo = mo, local_pattern = pats[2, ], criteria = 'MI',
                  design = list(min_SEM = 0.35))
rbind(custom = head(res_custom$items_answered, 10),
      MI = head(res_MI$items_answered, 10))

## -----------------------------------------------------------------------------
cutMI <- function(design, person, test){
    mo <- extract.mirtCAT(test, 'mo')
    available <- extract.mirtCAT(person, 'items_in_bank')
    info <- sapply(available, function(i) iteminfo(extract.item(mo, i), Theta = 0))
    available[which.max(info)]
}

cls <- function(customNextItem = NULL, criteria = 'seq')
    mirtCAT(mo = mo, local_pattern = pats, criteria = criteria,
            design = list(classify = 0, classify_CI = 0.95, min_SEM = 0.1,
                          customNextItem = customNextItem), progress = FALSE)
res_cut <- cls(cutMI)
res_est <- cls(criteria = 'MI')
rbind(cut_score = sapply(res_cut, function(x) length(x$items_answered)),
      estimate = sapply(res_est, function(x) length(x$items_answered)))

## -----------------------------------------------------------------------------
b <- -pars$d / pars$a1
routing <- which(abs(b) < 0.5)

multistage <- function(design, person, test){
    n <- sum(!is.na(extract.mirtCAT(person, 'items_answered')))
    if(n >= 15L) return(NA)
    if(n < 5L){
        available <- intersect(routing, extract.mirtCAT(person, 'items_in_bank'))
        return(available[sample.int(length(available), 1L)])
    }
    findNextItem(person = person, design = design, test = test, criteria = 'MI')
}

res_ms <- mirtCAT(mo = mo, local_pattern = pats, start_item = sample(routing, 1),
                  design = list(customNextItem = multistage), progress = FALSE)
res_ms[[1]]$items_answered

## -----------------------------------------------------------------------------
test_properties <- data.frame(min_age = sample(c(8, 10, 12), nitems, replace = TRUE))
test_properties$min_age[1] <- 8   # the common first item suits everyone
person_properties <- data.frame(age = c(9, 11, 13))

ageAppropriate <- function(design, person, test){
    tp <- extract.mirtCAT(design, 'test_properties')
    pp <- extract.mirtCAT(design, 'person_properties')
    age <- pp$age[extract.mirtCAT(person, 'ID')]
    available <- extract.mirtCAT(person, 'items_in_bank')
    ok <- available[tp$min_age[available] <= age]
    if(!length(ok)) return(NA)
    findNextItem(person = person, design = design, test = test, criteria = 'MI',
                 subset = ok)
}

res_age <- mirtCAT(mo = mo, local_pattern = pats, start_item = 1,
                   design = list(customNextItem = ageAppropriate, min_SEM = 0.4,
                                 test_properties = test_properties,
                                 person_properties = person_properties),
                   progress = FALSE)
# oldest minimum age among administered items, per respondent
sapply(res_age, function(x) max(test_properties$min_age[x$items_answered]))

## -----------------------------------------------------------------------------
extendIfNeeded <- function(design, person, test){
    n <- sum(!is.na(extract.mirtCAT(person, 'items_answered')))
    SE <- extract.mirtCAT(person, 'thetas_SE')
    item <- findNextItem(person = person, design = design, test = test,
                         criteria = 'MI')
    if(n == 9L && SE[1] > 0.4){
        design@max_items <- 20L
        attr(item, 'design') <- design
    }
    item
}

res_ext <- mirtCAT(mo = mo, local_pattern = pats,
                   design = list(customNextItem = extendIfNeeded, max_items = 10,
                                 min_SEM = 0.1),
                   progress = FALSE)
sapply(res_ext, function(x) length(x$items_answered))

## -----------------------------------------------------------------------------
Theta_grid <- matrix(seq(-6, 6, length.out = 121))
prior <- dnorm(Theta_grid, mean = 0.5, sd = 1.2)

bayesUpdate <- function(design, person, test){
    mo <- extract.mirtCAT(test, 'mo')
    resp <- extract.mirtCAT(person, 'responses')
    answered <- which(!is.na(resp))
    like <- rep(1, nrow(Theta_grid))
    for(i in answered){
        P <- probtrace(extract.item(mo, i), Theta_grid)
        like <- like * P[, resp[i] + 1L]
    }
    post <- like * prior / sum(like * prior)
    EAP <- sum(Theta_grid * post)
    SE <- sqrt(sum((Theta_grid - EAP)^2 * post))
    person$Update_thetas(EAP, matrix(SE, 1L))
    list(P_above = sum(post[Theta_grid > 0]))
}

bayesStop <- function(design, person, test){
    p <- extract.mirtCAT(person, 'state')$P_above
    !is.null(p) && (p > 0.95 || p < 0.05)
}

res_bayes <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI',
                     design = list(customUpdateThetas = bayesUpdate,
                                   customStop = bayesStop, min_SEM = 0.1),
                     progress = FALSE)
t(sapply(res_bayes, function(x)
    c(n_items = length(x$items_answered), EAP = x$thetas[1],
      P_above = x$state$P_above)))

