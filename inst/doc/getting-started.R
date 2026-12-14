## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6, fig.height = 4)

## ----message = FALSE----------------------------------------------------------
library(mirtCAT)

## -----------------------------------------------------------------------------
set.seed(1234)
nitems <- 30
pars <- data.frame(a1 = rlnorm(nitems, meanlog = .2, sdlog = .3),
                   d = rnorm(nitems))
mo <- generate.mirt_object(pars, itemtype = '2PL')
coef(mo, simplify = TRUE, IRTpars = TRUE)$items[1:5, ]

## -----------------------------------------------------------------------------
plot(mo, type = 'info', theta_lim = c(-4, 4))

## ----eval = FALSE-------------------------------------------------------------
# mod <- mirt(data, model = 1, itemtype = '2PL')

## -----------------------------------------------------------------------------
questions <- answers <- character(nitems)
choices <- matrix(NA_character_, nitems, 4)
for(i in seq_len(nitems)){
    n1 <- sample(10:50, 1)
    n2 <- sample(10:50, 1)
    ans <- n1 + n2
    questions[i] <- paste0('What is ', n1, ' + ', n2, '?')
    answers[i] <- as.character(ans)
    distractors <- ans + sample(c(-10:-1, 1:10), 3)
    choices[i, ] <- as.character(sample(c(ans, distractors)))
}

df <- data.frame(Question = questions, Option = choices, Answer = answers,
                 Type = 'radio')
head(df, 3)

## ----eval = FALSE-------------------------------------------------------------
# # non-adaptive questionnaire (no scoring)
# res <- mirtCAT(df)
# 
# # fixed-order test, scored with the IRT model
# res <- mirtCAT(df, mo)
# 
# # adaptive test: maximum-information item selection, starting with
# # the most informative item at theta = 0
# res <- mirtCAT(df, mo, criteria = 'MI', start_item = 'MI')

## -----------------------------------------------------------------------------
set.seed(42)
pat <- generate_pattern(mo, Theta = 0.5, df = df)
pat[1:6]

res <- mirtCAT(df, mo, criteria = 'MI', start_item = 'MI', local_pattern = pat,
               design = list(min_SEM = 0.4))

## -----------------------------------------------------------------------------
pat_int <- generate_pattern(mo, Theta = 0.5)
res_int <- mirtCAT(mo = mo, criteria = 'MI', start_item = 'MI',
                   local_pattern = pat_int, design = list(min_SEM = 0.4))
print(res_int)

## -----------------------------------------------------------------------------
print(res)

## -----------------------------------------------------------------------------
summary(res)

## -----------------------------------------------------------------------------
plot(res)
plot(res, SE = 1.96)  # 95% confidence intervals

## -----------------------------------------------------------------------------
res$items_answered
res$thetas

