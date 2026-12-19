context("Deep Learning")

data(adult.2000, package = "flipExampleData")
# create some missing data
adult.2000[["relationship"]][1:200] <- NA
set.seed(1234)
adult.2000[["wgt"]] <- runif(2000) * 10
adult.2000[["subset"]] <- rep(c(TRUE, TRUE, TRUE, FALSE), 500)

test_that("Print Deep Learning: outcome types", {

    # binary outcome, confusion output
    (dl <- DeepLearning(
        sex ~ occupation + relationship + race + workclass + hrs_per_week, data = adult.2000,
        hidden.nodes = 15, max.epochs = 10, output = "Prediction-Accuracy Table"
    )) |>
        expect_warning("Cross validation loss is still decreasing.")
    expect_error(capture.output(print(dl)), NA)
    expect_equal(attr(dl, "ChartData"), ExtractChartData(dl$confusion))

    # multiclass outcoume, xval output, 2 layer
    (dl <- DeepLearning(
        workclass ~ occupation + relationship + race + sex + hrs_per_week, data = adult.2000,
        hidden.nodes = c(20, 10), max.epochs = 10, output = "Cross Validation"
    )) |>
        expect_warning("Cross validation loss is still decreasing.")
    expect_error(capture.output(print(dl)), NA)
    expect_equal(attr(dl, "ChartData"), dl$cross.validation$metrics, check.attributes = FALSE)

    # numeric outcome, accuracy output, no normalization
    (dl <- DeepLearning(
        hrs_per_week ~ occupation + relationship + race + workclass + sex, data = adult.2000,
        hidden.nodes = 8, max.epochs = 10, output = "Accuracy", normalize = FALSE
    )) |>
        expect_warning("Cross validation loss is still decreasing.")
    expect_error(capture.output(print(dl)), NA)
    expect_equal(names(attr(dl, "ChartData")), c("Root Mean Squared Error", "R-squared"))

    # imbalanced multiclass (90% of country is USA), layers output, 3 layer
    (dl <- DeepLearning(
        country ~ ., data = adult.2000,
        hidden.nodes = c(50, 35, 20), max.epochs = 10, output = "Network Layers"
    )) |>
        expect_warning("Cross validation loss is still decreasing.")
    expect_error(capture.output(print(dl)), NA)
    expect_true(startsWith(attr(dl, "ChartData")[1], "Model"))

    # single predictor
    (dl <- DeepLearning(
        occupation ~ age, data = adult.2000,
        hidden.nodes = 5, max.epochs = 10, output = "Detail"
    )) |>
        expect_warning("Cross validation loss is still decreasing.")
    expect_error(capture.output(print(dl)), NA)
    expect_true(startsWith(attr(dl, "ChartData")[1], "Model"))
})

test_that("Deep Learning: Weights and Filters", {
    DeepLearning(
        hrs_per_week ~ ., data = adult.2000,
        hidden.nodes = 15, max.epochs = 10, subset = subset
    ) |>
        expect_warning("Cross validation loss is still decreasing.")
    DeepLearning(
        income ~ ., data = adult.2000,
        hidden.nodes = 15, max.epochs = 10, weights = wgt
    ) |>
        expect_warning("Cross validation loss is still decreasing.")
    DeepLearning(
        occupation ~ ., data = adult.2000,
        hidden.nodes = 15, max.epochs = 10, subset = subset, weights = wgt
    ) |>
        expect_warning("Cross validation loss is still decreasing.")
})


test_that("Deep Learning: predictions and probabilities", {
    (dl <- DeepLearning(
        age ~ ., data = adult.2000,
        hidden.nodes = 20, max.epochs = 10, subset = subset, weights = wgt
    )) |>
        expect_warning("Cross validation loss is still decreasing.")
    predict(dl) |> expect_length(2000)
    Probabilities(dl) |> expect_error("Probabilities are only applicable to models with categorical outcome variables.")

    (dl <- DeepLearning(
        marital ~ ., data = adult.2000,
        hidden.nodes = 20, max.epochs = 10, subset = subset, weights = wgt
    )) |>
        expect_warning("Cross validation loss is still decreasing.")
    predictions <- predict(dl)
    predictions |> expect_length(2000)
    prob <- Probabilities(dl)
    dim(prob) |> expect_equal(c(2000L, 6L))
    # The network can't score cases with missing predictors, so they have no probabilities or class
    all(is.na(predictions[1:200])) |> expect_true()
    scored <- complete.cases(prob)
    is.na(predictions) |> expect_equal(!scored)
    as.character(predictions[scored]) |>
        expect_equal(colnames(prob)[max.col(prob[scored, ], ties.method = "first")])

    # A reloaded output has a null Python pointer, so the model must be rebuilt from original.serial.
    rds <- tempfile(fileext = ".rds")
    saveRDS(dl, rds)
    reloaded <- readRDS(rds)
    expect_equal(predict(reloaded), predict(dl))
    expect_equal(Probabilities(reloaded), prob)
})

test_that("Deep Learning: output saved with Keras 2.12 can be printed and predicted", {
    # Created with the keras package (Keras 2), which saved the model as the raw bytes of an HDF5 file
    keras2.12.dl.output <- test_path("old-deeplearning-keras-2.12-output.rds") |> readRDS()
    keras2.12.dl.output[["original.serial"]][2:4] |> rawToChar() |> expect_equal("HDF")

    # Recomputing the accuracy reloads the model, which must give the accuracy saved by Keras 2
    prepareDLChartData(keras2.12.dl.output) |> expect_equal(attr(keras2.12.dl.output, "ChartData"))
    capture.output(print(keras2.12.dl.output)) |> expect_no_error()

    prob <- Probabilities(keras2.12.dl.output)
    dim(prob) |> expect_equal(c(2000L, 2L))
    colnames(prob) |> expect_equal(keras2.12.dl.output[["outcome.levels"]])
    predict(keras2.12.dl.output) |>
        as.character() |>
        expect_equal(colnames(prob)[max.col(prob, ties.method = "first")])
})

test_that("Deep Learning: output saved with Keras 2.2 can be predicted", {
    # Keras 2.2 saved the input shape on the first Dense layer, with no InputLayer
    keras2.2.dl.output <- test_path("old-deeplearning-keras-2.2-output.rds") |> readRDS()

    prob <- Probabilities(keras2.2.dl.output)
    dim(prob) |> expect_equal(c(2000L, 13L))
    colnames(prob) |> expect_equal(keras2.2.dl.output[["outcome.levels"]])

    # Predictions for the estimation cases must reproduce the confusion matrix saved by Keras 2.2
    predictions <- predict(keras2.2.dl.output)
    scored <- !is.na(predictions)
    observed <- keras2.2.dl.output[["model"]][[keras2.2.dl.output[["outcome.name"]]]]
    table(observed[scored], predictions[scored]) |>
        as.vector() |>
        expect_equal(as.vector(unclass(keras2.2.dl.output[["confusion"]])))
})

test_that("Deep Learning: errors", {
    DeepLearning(
        income ~ ., data = adult.2000,
        hidden.nodes = "10, hello"
    ) |>
        expect_error("Nodes of hidden layers.")
    DeepLearning(
        income ~ ., data = adult.2000,
        hidden.nodes = "20, -5"
    ) |>
        expect_error("Nodes of hidden layers.")
})

test_that("Deep Learning: missing data", {
    DeepLearning(
        sex ~ occupation + relationship + race + workclass + hrs_per_week, data = adult.2000,
        hidden.nodes = 15, max.epochs = 10, output = "Prediction-Accuracy Table",
        missing = "Imputation (replace missing values with estimates)"
    ) |>
        expect_warning("Cross validation loss is still decreasing.")
    DeepLearning(
        sex ~ occupation + relationship + race + workclass + hrs_per_week, data = adult.2000,
        hidden.nodes = 15, max.epochs = 10, output = "Prediction-Accuracy Table",
        missing = "Error if missing data"
    ) |>
        expect_error("The data contains missing values.")
})
