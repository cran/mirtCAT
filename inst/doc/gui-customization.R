## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----message = FALSE----------------------------------------------------------
library(mirtCAT)

## -----------------------------------------------------------------------------
df <- data.frame(
    Question = c('How would you rate your overall health?',
                 'Which of the following do you do at least weekly?',
                 'How many hours do you sleep on a typical night?',
                 'In what year were you born?',
                 'Select your highest completed level of education.'),
    Option.1 = c('Poor', 'Walk', NA, NA, 'Primary'),
    Option.2 = c('Fair', 'Run', NA, NA, 'Secondary'),
    Option.3 = c('Good', 'Cycle', NA, NA, 'Post-secondary'),
    Option.4 = c('Excellent', 'Swim', NA, NA, 'Graduate'),
    Type = c('radio', 'checkbox', 'slider', 'text', 'select'),
    min = c(NA, NA, 0, NA, NA),
    max = c(NA, NA, 14, NA, NA),
    step = c(NA, NA, 0.5, NA, NA),
    value = c(NA, NA, 7, NA, NA),
    Forced = c(TRUE, FALSE, TRUE, FALSE, TRUE)
)
df[, c('Type', 'min', 'max', 'Forced')]

## ----eval = FALSE-------------------------------------------------------------
# res <- mirtCAT(df)
# summary(res)

## -----------------------------------------------------------------------------
stems <- sapply(list(
    'Solve for \\(x\\): \\(2x + 3 = 11\\)',
    div('Which word is', strong('closest'), 'in meaning to', em('ephemeral'), '?'),
    div(p('Consider the table below.'),
        tags$table(tags$tr(tags$th('Year'), tags$th('Sales')),
                   tags$tr(tags$td('2023'), tags$td('120')),
                   tags$tr(tags$td('2024'), tags$td('150'))),
        p('By what percentage did sales increase?'))
), as.character)
substr(stems[3], 1, 80)

## ----eval = FALSE-------------------------------------------------------------
# df$Stem <- c(NA, 'stems/item2.md', 'stems/item3.html', NA, NA)

## -----------------------------------------------------------------------------
AnswerFuns <- as.list(rep(NA, 3))
AnswerFuns[[1]] <- function(input) input == '4'
AnswerFuns[[2]] <- function(input) tolower(trimws(input)) %in% c('paris', 'paris, france')
AnswerFuns[[3]] <- function(input) setequal(input, c('2', '3', '5'))

## ----eval = FALSE-------------------------------------------------------------
# df_scored <- data.frame(
#     Question = c('Solve for \\(x\\): \\(2x + 3 = 11\\)', 'What is the capital of France?',
#                  'Select all prime numbers.'),
#     Option.1 = c('3', NA, '1'), Option.2 = c('4', NA, '2'),
#     Option.3 = c('5', NA, '3'), Option.4 = c('7', NA, '4'), Option.5 = c(NA, NA, '5'),
#     Type = c('radio', 'text', 'checkbox'),
#     Mastery = c(TRUE, FALSE, FALSE),
#     Timer = c(NA, 30, 60))
# res <- mirtCAT(df_scored, AnswerFuns = AnswerFuns)

## -----------------------------------------------------------------------------
mo <- generate.mirt_object(data.frame(a1 = c(1, 1.5, 0.8), d = c(0, -0.5, 0.5)), '2PL')

## ----eval = FALSE-------------------------------------------------------------
# shinyGUI <- list(
#     title = 'Numeracy Assessment',
#     authors = '',                             # '' hides the author box
#     instructions = c('Select an answer and click the button to continue.', 'Continue'),
#     firstpage = list(h2('Welcome'),
#                      p('This assessment takes about 15 minutes.'),
#                      p('Your responses are confidential.')),
#     begin_message = 'Click Continue to begin the assessment.',
#     lastpage = function(person){
#         list(h3('Thank you!'),
#              p(sprintf('You answered %i questions.',
#                        sum(!is.na(person$items_answered)))))
#     },
#     response_msg = 'Please answer this question before continuing.'
# )
# res <- mirtCAT(df_scored, mo, criteria = 'MI', AnswerFuns = AnswerFuns, shinyGUI = shinyGUI)

## ----eval = FALSE-------------------------------------------------------------
# shinyGUI <- list(
#     demographics = list(
#         textInput('participant', 'Participant ID'),
#         numericInput('age', 'Age', value = NA, min = 5, max = 100),
#         selectInput('language', 'Preferred language',
#                     choices = c('', 'English', 'French', 'Spanish'))),
#     demographics_inputIDs = c('participant', 'age', 'language'))
# res <- mirtCAT(df_scored, mo, AnswerFuns = AnswerFuns, shinyGUI = shinyGUI)
# res$demographics

## ----eval = FALSE-------------------------------------------------------------
# shinyGUI <- list(
#     password = data.frame(user = c('alice', 'bob'), password = c('1234', '5678')),
#     temp_file = 'session_backup.rds')
# res <- mirtCAT(df_scored, mo, criteria = 'MI', AnswerFuns = AnswerFuns, shinyGUI = shinyGUI)

## ----eval = FALSE-------------------------------------------------------------
# shinyGUI <- list(
#     title = 'Évaluation',
#     instructions = c('Cliquez sur le bouton pour continuer.', 'Suivant'),
#     begin_message = 'Cliquez sur Suivant pour commencer.',
#     response_msg = 'Veuillez fournir une réponse.',
#     itemtimer = 'Temps restant : ',
#     timemsg = c('heure ', 'minutes ', 'secondes ', 'et '),
#     incorrect = 'Réponse incorrecte. Veuillez réessayer.',
#     lastpage = function(person) list(h4('Merci, vous avez terminé.')))

## ----eval = FALSE-------------------------------------------------------------
# res <- mirtCAT(df, shinyGUI = list(theme = 'classic'))
# res <- mirtCAT(df, shinyGUI = list(theme = 'flatly'))

## ----eval = FALSE-------------------------------------------------------------
# css <- '
# .mirtcat-app {
#     --mc-accent: #7a1f3d;        /* header, buttons, and selected options */
#     --mc-accent-dark: #5c1730;
#     --mc-accent-soft: #f6e9ee;
#     --mc-bg: #faf7f8;
#     font-size: 18px;              /* larger text for accessibility */
# }
# .mirtcat-app .mirtcat-card { max-width: 800px; }
# '
# res <- mirtCAT(df, shinyGUI = list(css = css))

## -----------------------------------------------------------------------------
# a horizontal visual analogue scale with labelled end points
VAS <- function(inputId, df_row){
    list(div(style = 'display:flex; justify-content:space-between;',
             span(df_row$Option.1), span(df_row$Option.2)),
         sliderInput(inputId = inputId, label = '', min = 0, max = 100, value = 50,
                     ticks = FALSE, width = '100%'))
}

# a radio-button item with an image placed above the options
imageItem <- function(inputId, df_row){
    list(img(src = df_row$image, width = '60%'),
         radioButtons(inputId = inputId, label = '',
                      choices = c('A', 'B', 'C', 'D'), selected = ''))
}

df_dogs <- data.frame(
    Question = c('How much pain are you feeling right now?',
                 'How anxious do you feel right now?',
                 'Which figure completes the pattern?'),
    Option.1 = c('No pain', 'Not at all', NA),
    Option.2 = c('Worst imaginable', 'Extremely', NA),
    image = c(NA, NA, 'https://example.org/matrix-item-1.png'),
    Type = c('VAS1', 'VAS2', 'Image1'))
customTypes <- list(VAS1 = VAS, VAS2 = VAS, Image1 = imageItem)

# the functions return ordinary shiny content
VAS('test', df_dogs[1, ])[[1]]

## ----eval = FALSE-------------------------------------------------------------
# res <- mirtCAT(df_dogs, customTypes = customTypes)

## ----eval = FALSE-------------------------------------------------------------
# print(mirtCAT:::default_UI)
# 
# myUI <- function(){
#     fluidPage(
#         titlePanel('A minimal layout'),
#         htmlOutput('item_stem_html'),
#         uiOutput('Main'),
#         actionButton('Next', 'Next'),
#         textOutput('currentTime'), textOutput('itemTime')
#     )
# }
# res <- mirtCAT(df, shinyGUI = list(ui = myUI))

## ----eval = FALSE-------------------------------------------------------------
# # app.R
# library(mirtCAT)
# mo <- readRDS('mo.rds')
# df <- readRDS('df.rds')
# 
# final_fun <- function(person){
#     file <- sprintf('results/%s.rds', format(Sys.time(), '%Y%m%d-%H%M%OS3'))
#     saveRDS(person, file)
# }
# 
# mirtCAT_preamble(df = df, mo = mo, criteria = 'MI', final_fun = final_fun,
#                  shinyGUI = list(title = 'Numeracy Assessment'))
# createShinyGUI(host_server = TRUE)

## ----eval = FALSE-------------------------------------------------------------
# mirtCAT_preamble(df = df, mo = mo, criteria = 'MI')
# runApp(createShinyGUI(host_server = FALSE), port = 8000)
# person <- getPerson()
# summary(person)

