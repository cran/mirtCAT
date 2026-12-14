## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6, fig.height = 4)

## ----message = FALSE----------------------------------------------------------
library(mirtCAT)

set.seed(99)
nitems <- 90
pars <- data.frame(a1 = rlnorm(nitems, .2, .3), d = rnorm(nitems, 0, 1.25))
mo <- generate.mirt_object(pars, itemtype = '2PL')

N <- 50
Theta <- matrix(rnorm(N))
pats <- generate_pattern(mo, Theta = Theta)

# exposure rates from a list of results
exposure_rates <- function(res)
    tabulate(unlist(lapply(res, function(x) x$items_answered)), nbins = nitems) / length(res)

## -----------------------------------------------------------------------------
content <- rep(c('algebra', 'geometry', 'statistics'), each = nitems / 3)
content_prop <- c(algebra = 0.5, geometry = 0.3, statistics = 0.2)

res_cb <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI', start_item = 'MI',
                  design = list(min_items = 20, max_items = 20, content = content,
                                content_prop = content_prop),
                  progress = FALSE)

# content distribution of the first simulee's test
table(content[res_cb[[1]]$items_answered])

## -----------------------------------------------------------------------------
res_nocb <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI', start_item = 'MI',
                    design = list(min_items = 20, max_items = 20), progress = FALSE)
prop <- function(res) prop.table(table(factor(content[unlist(lapply(res,
                          function(x) x$items_answered))], levels = names(content_prop))))
rbind(balanced = prop(res_cb), unbalanced = prop(res_nocb))

## -----------------------------------------------------------------------------
exposure <- rep(3, nitems)
exposure[1:5] <- 8

res_rq <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI', start_item = 'MI',
                  design = list(min_items = 20, max_items = 20, exposure = exposure),
                  progress = FALSE)

## -----------------------------------------------------------------------------
res_sh <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI', start_item = 'MI',
                  design = list(min_items = 20, max_items = 20,
                                exposure = rep(0.6, nitems)),
                  progress = FALSE)

## -----------------------------------------------------------------------------
rates <- cbind(none = exposure_rates(res_nocb), randomesque = exposure_rates(res_rq),
               sympson_hetter = exposure_rates(res_sh))
rbind(max = apply(rates, 2, max),
      unused = colMeans(rates == 0),
      sd = apply(rates, 2, sd))
boxplot(rates, ylab = 'Exposure rate')

## -----------------------------------------------------------------------------
constraints <- list(
    excluded = 1:2,                   # previously seen
    independent = c(10, 11, 12),      # enemy items: at most one of these
    independent = c(20, 21),
    ordered = c(30, 31, 32),          # a testlet presented in order
    unordered = c(40, 41, 42, 43)     # a testlet presented in any order
)

res_con <- mirtCAT(mo = mo, local_pattern = pats, criteria = 'MI', start_item = 'MI',
                   design = list(min_SEM = 0.35, constraints = constraints),
                   progress = FALSE)

# check the constraints across all simulees
items <- lapply(res_con, function(x) x$items_answered)
c(any_excluded = any(sapply(items, function(x) any(x %in% 1:2))),
  max_enemies_10_12 = max(sapply(items, function(x) sum(x %in% 10:12))),
  max_enemies_20_21 = max(sapply(items, function(x) sum(x %in% 20:21))))

# a session in which the ordered testlet was selected
with_testlet <- Filter(function(x) any(x %in% 30:32), items)
if(length(with_testlet)) with_testlet[[1]]

## ----eval = FALSE-------------------------------------------------------------
# res <- mirtCAT(df, mo, criteria = 'MI',
#                design = list(constraints = list(not_scored = c(85:90))))

## -----------------------------------------------------------------------------
b <- -pars$d / pars$a1   # item difficulties
constr_fun <- function(design, person, test){
    mo <- extract.mirtCAT(test, 'mo')
    nitems <- extract.mirt(mo, 'nitems')
    lhs <- rbind(
        total = rep(1, nitems),
        algebra = content == 'algebra',
        geometry = content == 'geometry',
        statistics = content == 'statistics',
        enemies = 1:nitems %in% 10:12,
        hard = b > 1.5
    ) * 1
    data.frame(lhs,
               dirs = c('==', '==', '==', '==', '<=', '<='),
               rhs = c(15, 7, 5, 3, 1, 4))
}

## -----------------------------------------------------------------------------
shadowCAT <- function(design, person, test){
    n_answered <- sum(!is.na(extract.mirtCAT(person, 'items_answered')))
    if(n_answered == 15L) return(NA)
    objective <- computeCriteria(person = person, design = design, test = test,
                                 criteria = 'MI')
    findNextItem(person = person, design = design, test = test,
                 objective = objective)
}

res_shadow <- mirtCAT(mo = mo, local_pattern = pats[1:10, ],
                      design = list(constr_fun = constr_fun,
                                    customNextItem = shadowCAT),
                      progress = FALSE)

## -----------------------------------------------------------------------------
check <- t(sapply(res_shadow, function(x){
    it <- x$items_answered
    c(n = length(it), table(factor(content[it], levels = names(content_prop))),
      enemies = sum(it %in% 10:12), hard = sum(b[it] > 1.5))
}))
check

## -----------------------------------------------------------------------------
CATdesign <- mirtCAT(mo = mo, design_elements = TRUE,
                     design = list(constr_fun = constr_fun))
objective <- computeCriteria(CATdesign, criteria = 'MI')
form <- findNextItem(CATdesign, objective = objective, all_index = TRUE)
sort(form)
table(content[form])

