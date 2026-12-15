#' I commented out some lines of code, which can be uncommented if one ever wants to run the tests manually
#'
#'
context("Relational Event Modeling")

fixturePath <- function(file) normalizePath(testthat::test_path(file), winslash = "/", mustWork = TRUE)


# ----  baseline test tie model directed ----
options <- jaspTools::analysisOptions("relationalEventModeling")
options$timeVariable <- "time"
options$actorVariableSender <- "actor1"
options$actorVariableReceiver <- "actor2"
options$weightVariable <- "duration"
options$typeVariable <- "sensor"
options$syncAnalysisBox <- TRUE
options$timepointInputUpper <- "Inf"
options$regularization <- ""

set.seed(1)
results <- jaspTools::runAnalysis("relationalEventModeling", fixturePath("team4_events.csv"), options)

test_that("Coefficient estimates tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_coefficientsContainer"]][["collection"]][["mainContainer_coefficientsContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "coefficient-estimates-tie-model")
})

test_that("Model fit tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_modelFitContainer"]][["collection"]][["mainContainer_modelFitContainer_modelFitTable"]]
  jaspTools::expect_snapshot_table(table, "model-fit-tie-model")
})

# ---- standard tie modeling ----
# tie model directed with effects
options <- jaspTools::analysisOptions("relationalEventModeling")
options$timeVariable <- "time"
options$actorVariableSender <- "actor1"
options$actorVariableReceiver <- "actor2"
options$weightVariable <- "duration"
options$typeVariable <- "sensor"
options$timepointInputUpper <- "Inf"
options$regularization <- ""

options$actorDataList <- list(list(actorData = fixturePath("team4_attributes_actor1.csv"), value = "#"),
                              list(actorData = fixturePath("team4_attributes_actor2.csv"), value = "#2"))
options$dyadDataList <- list(list(dyadData = fixturePath("team4_social_dyadic.csv"), value = "#"),
                             list(dyadData = fixturePath("team4_advice_dyadic.csv"), value = "#2"))

options$syncAnalysisBox <- TRUE
options$exogenousEffectsTableActors <- list(
  list(maximum = TRUE, minimum = TRUE, value = "gender"),
  list(difference = TRUE, value = "age")
)

options$exogenousEffectsTableDyads <- list(
  list(tie = TRUE, value = "team4_advice_dyadic"),
  list(tie = TRUE, value = "team4_social_dyadic")
)

options$specifiedExogenousEffects <- list(
  list(exogenousEffectsAbsolute = FALSE, exogenousEffectsScaling = "none", value = "maximum('gender')"),
  list(exogenousEffectsAbsolute = FALSE, exogenousEffectsScaling = "std", value = "minimum('gender')"),
  list(exogenousEffectsAbsolute = TRUE, exogenousEffectsScaling = "none", value = "difference('age')"),
  list(exogenousEffectsAbsolute = FALSE, exogenousEffectsScaling = "none", value = "tie('team4_advice_dyadic')"),
  list(exogenousEffectsAbsolute = FALSE, exogenousEffectsScaling = "none", value = "tie('team4_social_dyadic')")
)

options$endogenousEffects <- list(list(value = "inertia", translatedName = "Inertia", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = FALSE, endogenousEffectsScaling = "prop",
                                       endogenousEffectsConsiderType = "yes"),
                                  list(value = "isp", translatedName = "Incoming shared partners", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = FALSE, endogenousEffectsScaling = "none",
                                       endogenousEffectsConsiderType = "yes"),
                                  list(value = "otp", translatedName = "Outgoing two-path", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = TRUE, endogenousEffectsScaling = "std",
                                       endogenousEffectsConsiderType = "no"))

options$interactionEffects <- list(
  list(includeInteractionEffect = TRUE, value = "minimum('gender') : Incoming shared partners(type)"),
  list(includeInteractionEffect = TRUE, value = "difference('age') : Inertia(type)"),
  list(includeInteractionEffect = TRUE, value = "tie('team4_advice_dyadic') : Inertia(type)")
)

set.seed(1)
results <- jaspTools::runAnalysis("relationalEventModeling", fixturePath("team4_events.csv"), options, makeTests = FALSE)

test_that("Coefficient estimates tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_coefficientsContainer"]][["collection"]][["mainContainer_coefficientsContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "coefficient-estimates-tie-model-2")
})

test_that("Model fit tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_modelFitContainer"]][["collection"]][["mainContainer_modelFitContainer_modelFitTable"]]
  jaspTools::expect_snapshot_table(table, "model-fit-tie-model-2")
})



#### tie model directed changed estimation options ####
options <- jaspTools::analysisOptions("relationalEventModeling")
options$timeVariable <- "time"
options$actorVariableSender <- "actor1"
options$actorVariableReceiver <- "actor2"
options$syncAnalysisBox <- TRUE
options$eventHistory <- "window"
options$eventHistorySingleInput <- 100
options$timepointInputLower <- 1
options$timepointInputUpper <- "200"
options$regularization <- ""

set.seed(1)
results <- jaspTools::runAnalysis("relationalEventModeling", fixturePath("team4_events.csv"), options)

test_that("Coefficient estimates tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_coefficientsContainer"]][["collection"]][["mainContainer_coefficientsContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "coefficient-estimates-tie-model-3")
})

test_that("Model fit tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_modelFitContainer"]][["collection"]][["mainContainer_modelFitContainer_modelFitTable"]]
  jaspTools::expect_snapshot_table(table, "model-fit-tie-model-3")
})


# ---- model options ----
##### tie undirected #####
options <- jaspTools::analysisOptions("relationalEventModeling")
options$timeVariable <- "time"
options$actorVariableSender <- "actor1"
options$actorVariableReceiver <- "actor2"
options$timepointInputUpper <- "Inf"
options$eventHistory <- "decay"
options$eventHistorySingleInput <- 100
options$eventDirection <- "undirected"
options$syncAnalysisBox <- TRUE
options$regularization <- ""

options$actorDataList <- list(list(actorData = fixturePath("team4_attributes_actor2.csv"), value = "#"))
options$dyadDataList <- list(list(dyadData = fixturePath("team4_social_dyadic.csv"), value = "#"))

options$syncAnalysisBox <- TRUE
options$exogenousEffectsTableActors <- list(
  list(difference = TRUE, value = "age")
)
options$exogenousEffectsTableDyads <- list(
  list(tie = TRUE, value = "team4_social_dyadic")
)
options$specifiedExogenousEffects <- list(
  list(exogenousEffectsAbsolute = TRUE, exogenousEffectsScaling = "none", value = "difference('age')"),
  list(exogenousEffectsAbsolute = FALSE, exogenousEffectsScaling = "none", value = "tie('team4_social_dyadic')")
)

options$endogenousEffects <- list(list(value = "inertia", translatedName = "Inertia", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = FALSE, endogenousEffectsScaling = "none",
                                       endogenousEffectsConsiderType = "no"))

options$interactionEffects <- list(
  list(includeInteractionEffect = TRUE, value = "difference('age') : Inertia")
)

set.seed(1)
results <- jaspTools::runAnalysis("relationalEventModeling", fixturePath("team4_events.csv"), options)

test_that("Coefficient estimates tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_coefficientsContainer"]][["collection"]][["mainContainer_coefficientsContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "coefficient-estimates-tie-model-4")
})

test_that("Model fit tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_modelFitContainer"]][["collection"]][["mainContainer_modelFitContainer_modelFitTable"]]
  jaspTools::expect_snapshot_table(table, "model-fit-tie-model-4")
})


# tie undirected, active riskset
options <- jaspTools::analysisOptions("relationalEventModeling")
options$timeVariable <- "time"
options$actorVariableSender <- "actor1"
options$actorVariableReceiver <- "actor2"
options$timepointInputUpper <- "Inf"
options$eventHistory <- "decay"
options$eventHistorySingleInput <- 100
options$eventDirection <- "undirected"
options$syncAnalysisBox <- TRUE
options$regularization <- ""

options$actorDataList <- list(list(actorData = fixturePath("team4_attributes_actor2.csv"), value = "#"))
options$dyadDataList <- list(list(dyadData = fixturePath("team4_social_dyadic.csv"), value = "#"))

options$syncAnalysisBox <- TRUE
options$exogenousEffectsTableActors <- list(
  list(difference = TRUE, value = "age")
)
options$exogenousEffectsTableDyads <- list(
  list(tie = TRUE, value = "social")
)
options$specifiedExogenousEffects <- list(
  list(exogenousEffectsAbsolute = TRUE, exogenousEffectsScaling = "none", value = "difference('age')"),
  list(exogenousEffectsAbsolute = FALSE, exogenousEffectsScaling = "none", value = "tie('team4_social_dyadic')")
)

options$endogenousEffects <- list(list(value = "inertia", translatedName = "Inertia", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = FALSE, endogenousEffectsScaling = "none",
                                       endogenousEffectsConsiderType = "no"))

options$interactionEffects <- list(
  list(includeInteractionEffect = TRUE, value = "difference('age') : Inertia")
)
options$timepointInputUpper <- "Inf"
options$eventHistory <- "full"
options$eventDirection <- "directed"
options$riskset <- "active"

set.seed(1)
results <- jaspTools::runAnalysis("relationalEventModeling", fixturePath("team4_events.csv"), options)

test_that("Coefficient estimates tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_coefficientsContainer"]][["collection"]][["mainContainer_coefficientsContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "coefficient-estimates-tie-model-5")
})

test_that("Model fit tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_modelFitContainer"]][["collection"]][["mainContainer_modelFitContainer_modelFitTable"]]
  jaspTools::expect_snapshot_table(table, "model-fit-tie-model-5")
})

# tie directed, ordinal
options <- jaspTools::analysisOptions("relationalEventModeling")
options$timeVariable <- "time"
options$actorVariableSender <- "actor1"
options$actorVariableReceiver <- "actor2"
options$timepointInputUpper <- "Inf"
options$eventDirection <- "directed"
options$syncAnalysisBox <- TRUE
options$eventSequence <- "orderOnly"
options$regularization <- ""

options$exogenousEffectsTableActors <- list(
  list(difference = TRUE, value = "gender")
)
options$specifiedExogenousEffects <- list(
  list(exogenousEffectsAbsolute = TRUE, exogenousEffectsScaling = "none", value = "difference('gender')")
)
options$endogenousEffects <- list(list(value = "indegreeSender", translatedName = "Indegree sender", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = FALSE, endogenousEffectsScaling = "none",
                                       endogenousEffectsConsiderType = "no"),
                                  list(value = "inertia", translatedName = "Inertia", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = FALSE, endogenousEffectsScaling = "std",
                                       endogenousEffectsConsiderType = "no"),
                                  list(value = "osp", translatedName = "Outgoing shared partners", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = TRUE, endogenousEffectsScaling = "none",
                                       endogenousEffectsConsiderType = "no")
                                  )

options$actorDataList <- list(list(actorData = fixturePath("team4_attributes_actor1.csv"), value = "#"))

set.seed(1)
results <- jaspTools::runAnalysis("relationalEventModeling", fixturePath("team4_events.csv"), options)

test_that("Coefficient estimates tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_coefficientsContainer"]][["collection"]][["mainContainer_coefficientsContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "coefficient-estimates-tie-model-6")
})

test_that("Model fit tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_modelFitContainer"]][["collection"]][["mainContainer_modelFitContainer_modelFitTable"]]
  jaspTools::expect_snapshot_table(table, "model-fit-tie-model-6")
})


# tie undirected, active riskset, ordinal
options <- jaspTools::analysisOptions("relationalEventModeling")
options$timeVariable <- "time"
options$actorVariableSender <- "actor1"
options$actorVariableReceiver <- "actor2"
options$timepointInputUpper <- "Inf"
options$eventHistory <- "decay"
options$eventHistorySingleInput <- 100
options$eventDirection <- "undirected"
options$syncAnalysisBox <- TRUE
options$regularization <- ""

options$actorDataList <- list(list(actorData = fixturePath("team4_attributes_actor2.csv"), value = "#"))
options$dyadDataList <- list(list(dyadData = fixturePath("team4_social_dyadic.csv"), value = "#"))

options$syncAnalysisBox <- TRUE
options$exogenousEffectsTableActors <- list(
  list(difference = TRUE, value = "age")
)
options$exogenousEffectsTableDyads <- list(
  list(tie = TRUE, value = "social")
)
options$specifiedExogenousEffects <- list(
  list(exogenousEffectsAbsolute = TRUE, exogenousEffectsScaling = "none", value = "difference('age')"),
  list(exogenousEffectsAbsolute = FALSE, exogenousEffectsScaling = "none", value = "tie('team4_social_dyadic')")
)

options$endogenousEffects <- list(list(value = "inertia", translatedName = "Inertia", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = FALSE, endogenousEffectsScaling = "none",
                                       endogenousEffectsConsiderType = "no"))

options$interactionEffects <- list(
  list(includeInteractionEffect = TRUE, value = "difference('age') : Inertia")
)
options$timepointInputUpper <- "Inf"
options$eventHistory <- "full"
options$eventDirection <- "directed"
options$riskset <- "active"
options$eventSequence <- "timeSensitive"

set.seed(1)
results <- jaspTools::runAnalysis("relationalEventModeling", fixturePath("team4_events.csv"), options)

test_that("Coefficient estimates tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_coefficientsContainer"]][["collection"]][["mainContainer_coefficientsContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "coefficient-estimates-tie-model-7")
})

test_that("Model fit tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_modelFitContainer"]][["collection"]][["mainContainer_modelFitContainer_modelFitTable"]]
  jaspTools::expect_snapshot_table(table, "model-fit-tie-model-7")
})



#### actor model ####
# basic input
options <- jaspTools::analysisOptions("relationalEventModeling")
options$timeVariable <- "time"
options$actorVariableSender <- "actor1"
options$actorVariableReceiver <- "actor2"
options$syncAnalysisBox <- TRUE
options$timepointInputUpper <- "Inf"
options$orientation <- "actor"
options$regularization <- ""

set.seed(1)
results <- jaspTools::runAnalysis("relationalEventModeling", fixturePath("history_events.csv"), options)

test_that("Coefficient estimates sender model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_coefficientsContainer"]][["collection"]][["mainContainer_coefficientsContainer_coefficientsTableSender"]]
  jaspTools::expect_snapshot_table(table, "coefficient-estimates-sender-model")
})

test_that("Model fit sender model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_modelFitContainer"]][["collection"]][["mainContainer_modelFitContainer_modelFitTableSender"]]
  jaspTools::expect_snapshot_table(table, "model-fit-sender-model")
})

# actor model with effects
options <- jaspTools::analysisOptions("relationalEventModeling")
options$timeVariable <- "time"
options$actorVariableSender <- "actor1"
options$actorVariableReceiver <- "actor2"
options$weightVariable <- "weight"
options$typeVariable <- "setting"
options$syncAnalysisBox <- TRUE
options$timepointInputUpper <- "Inf"
options$orientation <- "actor"
options$regularization <- "horseshoe"
options$regularizationCiLevel <- .95
options$regularizationIterations <- 1000
options$regularizationSetSeed <- TRUE
options$regularizationSeed <- 1234

options$exogenousEffectsTableActors <- list(
  list(average = TRUE, value = "age"),
  list(difference = TRUE, value = "age")
)
options$specifiedExogenousEffects <- list(
  list(exogenousEffectsAbsolute = FALSE, exogenousEffectsScaling = "std", value = "average('age')"),
  list(exogenousEffectsAbsolute = TRUE, exogenousEffectsScaling = "none", value = "difference('age')")
)
options$exogenousEffectsTableSender <- list(
  list(send = TRUE, value = "extraversion"),
  list( send = TRUE, value = "sex")
  )

options$specifiedExogenousEffectsSender <- list(
  list(exogenousEffectsAbsoluteSender = FALSE, exogenousEffectsScalingSender = "none", value = "send('sex')"),
  list(exogenousEffectsAbsoluteSender = FALSE, exogenousEffectsScalingSender = "std", value = "send('extraversion')")
)

options$endogenousEffects <- list(list(value = "inertia", translatedName = "Inertia", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = FALSE, endogenousEffectsScaling = "none",
                                       endogenousEffectsConsiderType = "no"))
options$endogenousEffectsSender <- list(list(value = "indegreeSender", translatedNameSender = "Indegree sender", includeEndoEffectSender = TRUE,
                                             endogenousEffectsUniqueSender = FALSE, endogenousEffectsScalingSender = "none",
                                             endogenousEffectsConsiderTypeSender = FALSE),
                                        list(value = "outdegreeSender", translatedNameSender = "Outdegree sender", includeEndoEffectSender = TRUE,
                                            endogenousEffectsUniqueSender = FALSE, endogenousEffectsScalingSender = "prop",
                                            endogenousEffectsConsiderTypeSender = FALSE)
                                       )
options$interactionEffects <- list(
  list(includeInteractionEffect = TRUE, value = "average('age') : Inertia"),
  list(includeInteractionEffect = TRUE, value = "difference('age') : Inertia")
)
options$interactionEffectsSender <- list(
  list(includeInteractionEffectSender = TRUE, value = "send('extraversion') : Indegree sender")
)

options$actorDataList <- list(list(actorData = fixturePath("history_info_actor.csv"), value = "#"))

set.seed(1)
results <- jaspTools::runAnalysis("relationalEventModeling", fixturePath("history_events.csv"), options, makeTests = F)

test_that("Coefficient Estimates Receiver Model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_coefficientsContainer"]][["collection"]][["mainContainer_coefficientsContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "coefficient-estimates-receiver-model")
})

test_that("Coefficient Estimates Sender Model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_coefficientsContainer"]][["collection"]][["mainContainer_coefficientsContainer_coefficientsTableSender"]]
  jaspTools::expect_snapshot_table(table, "coefficient-estimates-sender-model-2")
})

test_that("Model Fit Receiver Model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_modelFitContainer"]][["collection"]][["mainContainer_modelFitContainer_modelFitTable"]]
  jaspTools::expect_snapshot_table(table, "model-fit-receiver-model")
})

test_that("Model Fit Sender Model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_modelFitContainer"]][["collection"]][["mainContainer_modelFitContainer_modelFitTableSender"]]
  jaspTools::expect_snapshot_table(table, "model-fit-sender-model-2")
})

test_that("Regularization Results Receiver Model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_regContainer"]][["collection"]][["mainContainer_regContainer_regTableReceiver"]]
  jaspTools::expect_snapshot_table(table, "regularization-results-receiver-model")
})

test_that("Regularization Results Sender Model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_regContainer"]][["collection"]][["mainContainer_regContainer_regTableSender"]]
  jaspTools::expect_snapshot_table(table, "regularization-results-sender-model")
})


# actor model, risket active, simultaneous events split
# just use the same effects as before, plus:
options$riskset <- "active"
options$simultaneousEvents <- "split"
set.seed(1)
results <- jaspTools::runAnalysis("relationalEventModeling", fixturePath("history_events.csv"), options, makeTests = F)

test_that("Model Fit Receiver Model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_modelFitContainer"]][["collection"]][["mainContainer_modelFitContainer_modelFitTable"]]
  jaspTools::expect_snapshot_table(table, "model-fit-receiver-model-2")
})

test_that("Model Fit Sender Model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_modelFitContainer"]][["collection"]][["mainContainer_modelFitContainer_modelFitTableSender"]]
  jaspTools::expect_snapshot_table(table, "model-fit-sender-model-3")
})


# actor model, ordinal, simultaneous events split

options <- jaspTools::analysisOptions("relationalEventModeling")
options$orientation <- "actor"
options$timeVariable <- "time"
options$actorVariableSender <- "actor1"
options$actorVariableReceiver <- "actor2"
options$timepointInputUpper <- "Inf"
options$syncAnalysisBox <- TRUE
options$eventSequence <- "orderOnly"
options$regularization <- ""

options$exogenousEffectsTableActors <- list(
  list(difference = TRUE, value = "age")
)
options$specifiedExogenousEffects <- list(
  list(exogenousEffectsAbsolute = TRUE, exogenousEffectsScaling = "none", value = "difference('age')")
)
options$exogenousEffectsTableSender <- list(
  list(send = TRUE, value = "age")
)

options$specifiedExogenousEffectsSender <- list(
  list(exogenousEffectsAbsoluteSender = FALSE, exogenousEffectsScalingSender = "none", value = "send('age')")
)

options$endogenousEffects <- list(list(value = "inertia", translatedName = "Inertia", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = FALSE, endogenousEffectsScaling = "none",
                                       endogenousEffectsConsiderType = "no"))
options$endogenousEffectsSender <- list(list(value = "indegreeSender", translatedNameSender = "Indegree sender", includeEndoEffectSender = TRUE,
                                             endogenousEffectsUniqueSender = FALSE, endogenousEffectsScalingSender = "none",
                                             endogenousEffectsConsiderTypeSender = FALSE)
)

options$actorDataList <- list(list(actorData = fixturePath("team4_attributes_actor2.csv"), value = "#"))

set.seed(1)
results <- jaspTools::runAnalysis("relationalEventModeling", fixturePath("team4_events.csv"), options)

test_that("Coefficient estimates sender model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_coefficientsContainer"]][["collection"]][["mainContainer_coefficientsContainer_coefficientsTableSender"]]
  jaspTools::expect_snapshot_table(table, "coefficient-estimates-sender-model-3")
})

test_that("Model fit receiver model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_modelFitContainer"]][["collection"]][["mainContainer_modelFitContainer_modelFitTable"]]
  jaspTools::expect_snapshot_table(table, "model-fit-receiver-model-3")
})

test_that("Model fit sender model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_modelFitContainer"]][["collection"]][["mainContainer_modelFitContainer_modelFitTableSender"]]
  jaspTools::expect_snapshot_table(table, "model-fit-sender-model-4")
})



# ---- input ----
# dyadic attributes format test
options <- jaspTools::analysisOptions("relationalEventModeling")
options$timeVariable <- "time"
options$actorVariableSender <- "actor1"
options$actorVariableReceiver <- "actor2"
options$syncAnalysisBox <- TRUE
options$timepointInputUpper <- "Inf"
options$regularization <- ""

options$actorDataList <- list(list(actorData = fixturePath("history_info_actor.csv"), value = "#"))
options$dyadDataList <- list(list(dyadData = fixturePath("history_wide_dyadic.csv"), value = "#"),
                             list(dyadData = fixturePath("history_long_dyadic1.csv"), value = "#2"),
                             list(dyadData = fixturePath("history_long_dyadic2.csv"), value = "#4"))
options$exogenousEffectsTableActors <- list(
  list(difference = TRUE, value = "age"),
  list(average = TRUE, value = "extraversion"))
options$exogenousEffectsTableDyads <- list(
  list(tie = TRUE, value = "dy1")
)
options$specifiedExogenousEffects <- list(list(exogenousEffectsAbsolute = TRUE, exogenousEffectsScaling = "none",
                                               value = "difference('age')"),
                                          list(exogenousEffectsAbsolute = FALSE, exogenousEffectsScaling = "std",
                                               value = "average('extraversion')"),
                                          list(exogenousEffectsAbsolute = FALSE, exogenousEffectsScaling = "std",
                                               value = "tie('dy1')"))

set.seed(1)
results <- jaspTools::runAnalysis("relationalEventModeling", fixturePath("history_events.csv"), options, makeTests = F)

test_that("Coefficient Estimates Tie Model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_coefficientsContainer"]][["collection"]][["mainContainer_coefficientsContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "coefficient-estimates-tie-model-8")
})

test_that("Model Fit Tie Model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_modelFitContainer"]][["collection"]][["mainContainer_modelFitContainer_modelFitTable"]]
  jaspTools::expect_snapshot_table(table, "model-fit-tie-model-8")
})



# .txt actor attributes data
options <- jaspTools::analysisOptions("relationalEventModeling")
options$timeVariable <- "time"
options$actorVariableSender <- "actor1"
options$actorVariableReceiver <- "actor2"
options$syncAnalysisBox <- TRUE
options$timepointInputUpper <- "Inf"
options$regularization <- ""

options$exogenousEffectsTableActors <- list(
  list(difference = TRUE, value = "age")
)
options$specifiedExogenousEffects <- list(
  list(exogenousEffectsAbsolute = TRUE, exogenousEffectsScaling = "none", value = "difference('age')")
)
options$actorDataList <- list(list(actorData = fixturePath("team4_attributes_actor2.txt"), value = "#"))
set.seed(1)
results <- jaspTools::runAnalysis("relationalEventModeling", fixturePath("team4_events.csv"), options)

test_that("Coefficient estimates tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_coefficientsContainer"]][["collection"]][["mainContainer_coefficientsContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "coefficient-estimates-tie-model-9")
})

test_that("Model fit tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_modelFitContainer"]][["collection"]][["mainContainer_modelFitContainer_modelFitTable"]]
  jaspTools::expect_snapshot_table(table, "model-fit-tie-model-9")
})



# ---- plots ----
# tie model
options <- jaspTools::analysisOptions("relationalEventModeling")
options$timeVariable <- "time"
options$actorVariableSender <- "actor1"
options$actorVariableReceiver <- "actor2"
options$syncAnalysisBox <- TRUE
options$timepointInputUpper <- "Inf"
options$regularization <- ""
options$endogenousEffects <- list(list(value = "inertia", translatedName = "Inertia", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = FALSE, endogenousEffectsScaling = "none",
                                       endogenousEffectsConsiderType = "no"),
                                  list(value = "indegreeSender", translatedName = "Indegree sender", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = FALSE, endogenousEffectsScaling = "none",
                                       endogenousEffectsConsiderType = "no"))
options$diagnosticPlots <- TRUE
options$diagnosticPlotWaitTime <- TRUE
options$residualPlotSelect <- list(list(includePlotEffect = TRUE, value = "Indegree sender"),
                                   list(includePlotEffect = TRUE, value = "Inertia"))

set.seed(1)
results <- jaspTools::runAnalysis("relationalEventModeling", fixturePath("team4_events.csv"), options)


test_that("Indegree sender plot matches", {
  plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_plotContainer"]][["collection"]][["mainContainer_plotContainer_residualsContainer"]][["collection"]][["mainContainer_plotContainer_residualsContainer_indegreeSender"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "indegree-sender")
})

test_that("Inertia plot matches", {
  plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_plotContainer"]][["collection"]][["mainContainer_plotContainer_residualsContainer"]][["collection"]][["mainContainer_plotContainer_residualsContainer_inertia"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "inertia")
})

test_that("Waiting times fit plot matches", {
  plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_plotContainer"]][["collection"]][["mainContainer_plotContainer_waitingTimePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "waiting-times-fit-tie")
})



# actor model
options <- jaspTools::analysisOptions("relationalEventModeling")
options$timeVariable <- "time"
options$actorVariableSender <- "actor1"
options$actorVariableReceiver <- "actor2"
options$orientation <- "actor"
options$syncAnalysisBox <- TRUE
options$timepointInputUpper <- "Inf"
options$regularization <- ""
options$endogenousEffects <- list(list(value = "inertia", translatedName = "Inertia", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = FALSE, endogenousEffectsScaling = "none",
                                       endogenousEffectsConsiderType = "no"),
                                  list(value = "indegreeReceiver", translatedName = "Indegree receiver", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = FALSE, endogenousEffectsScaling = "none",
                                       endogenousEffectsConsiderType = "no"))

options$endogenousEffectsSender <- list(list(value = "indegreeSender", translatedNameSender = "Indegree sender", includeEndoEffectSender = TRUE,
                                       endogenousEffectsUniqueSender = FALSE, endogenousEffectsScalingSender = "none",
                                             endogenousEffectsConsiderTypeSender = FALSE),
                                  list(value = "outdegreeSender", translatedNameSender = "Outdegree sender", includeEndoEffectSender = TRUE,
                                       endogenousEffectsUniqueSender = FALSE, endogenousEffectsScalingSender = "none",
                                             endogenousEffectsConsiderTypeSender = FALSE))
options$diagnosticPlots <- TRUE
options$diagnosticPlotWaitTime <- TRUE
options$residualPlotSelect <- list(list(includePlotEffect = TRUE, value = "Indegree receiver"),
                                   list(includePlotEffect = TRUE, value = "Inertia"),
                                   list(includePlotEffect = TRUE, value = "Indegree sender"),
                                   list(includePlotEffect = TRUE, value = "Outdegree sender"))

set.seed(1)
results <- jaspTools::runAnalysis("relationalEventModeling", fixturePath("team4_events.csv"), options, makeTests = FALSE)

test_that("titleless-plot-4 matches", {
  plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_plotContainer"]][["collection"]][["mainContainer_plotContainer_residualsContainerReceiver"]][["collection"]][["mainContainer_plotContainer_residualsContainerReceiver_indegreeReceiver"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "titleless-plot-4")
})

test_that("titleless-plot-5 matches", {
  plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_plotContainer"]][["collection"]][["mainContainer_plotContainer_residualsContainerReceiver"]][["collection"]][["mainContainer_plotContainer_residualsContainerReceiver_inertia"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "titleless-plot-5")
})

test_that("titleless-plot-6 matches", {
  plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_plotContainer"]][["collection"]][["mainContainer_plotContainer_residualsContainerSender"]][["collection"]][["mainContainer_plotContainer_residualsContainerSender_indegreeSender"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "titleless-plot-6")
})

test_that("titleless-plot-7 matches", {
  plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_plotContainer"]][["collection"]][["mainContainer_plotContainer_residualsContainerSender"]][["collection"]][["mainContainer_plotContainer_residualsContainerSender_outdegreeSender"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "titleless-plot-7")
})

test_that("Waiting Times Fit plot matches", {
  plotName <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_plotContainer"]][["collection"]][["mainContainer_plotContainer_waitingTimePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "waiting-times-fit-actor")
})


# regularization and manual riskset
options <- jaspTools::analysisOptions("relationalEventModeling")
options$timeVariable <- "time"
options$actorVariableSender <- "actor1"
options$actorVariableReceiver <- "actor2"
options$syncAnalysisBox <- TRUE
options$timepointInputUpper <- "Inf"
options$orientation <- "tie"
options$endogenousEffects <- list(list(value = "inertia", translatedName = "Inertia", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = FALSE, endogenousEffectsScaling = "none",
                                       endogenousEffectsConsiderType = "no"),
                                  list(value = "indegreeSender", translatedName = "Indegree sender", includeEndoEffect = TRUE,
                                       endogenousEffectsUnique = FALSE, endogenousEffectsScaling = "none",
                                       endogenousEffectsConsiderType = "no"))
options$regularization <- "horseshoe"
options$regularizationSetSeed <- TRUE
options$regularizationSeed <- 1234
options$regularizationIterations <- 2000
options$regularizationCiLevel <- .95
options$riskset <- "manual"
options$dyadExclude <- fixturePath("history_dyads_exclude.csv")

set.seed(1)
results <- jaspTools::runAnalysis("relationalEventModeling", fixturePath("history_events.csv"), options, makeTests = FALSE)


test_that("Regularization results tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_regContainer"]][["collection"]][["mainContainer_regContainer_regTable"]]
  jaspTools::expect_snapshot_table(table, "regularization-results-tie-model")
})

test_that("Coefficient estimates tie model table results match", {
  table <- results[["results"]][["mainContainer"]][["collection"]][["mainContainer_coefficientsContainer"]][["collection"]][["mainContainer_coefficientsContainer_coefficientsTable"]]
  jaspTools::expect_snapshot_table(table, "coefficient-estimates-tie-model-10")
})

