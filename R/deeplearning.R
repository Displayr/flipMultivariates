#' Fit a neural network model
#'
#' @param formula A formula of the form \code{groups ~ x1 + x2 + ...}
#' That is, the response is the grouping factor and the right hand side
#' specifies the (non-factor) discriminators, and any transformations, interactions,
#' or other non-additive operators apart from \code{.} will be ignored.
#' @param data A \code{\link{data.frame}} from which variables specified
#' in formula are preferentially to be taken.
#' @param subset An optional vector specifying a subset of observations to be
#'   used in the fitting process, or, the name of a variable in \code{data}. It
#'   may not be an expression.
#' @param weights An optional vector of sampling weights, or the
#'   name of a variable in \code{data}. It may not be an expression.
#' @param normalize Logical; if \code{TRUE} all predictor variables are normalized to have zero mean
#'   and unit variance.
#' @param output One of \code{"Accuracy"}, \code{"Prediction-Accuracy Table"}, \code{"Cross Validation"}
#'   or \code{"Network Layers"}.
#' @param missing How missing data is to be treated. Options:
#'   \code{"Error if missing data"},
#'   \code{"Exclude cases with missing data"}, or
#'   \code{"Imputation (replace missing values with estimates)"}.
#' @param seed The random number seed.
#' @param show.labels Shows the variable labels, as opposed to the labels, in the outputs, where a
#' variables label is an attribute (e.g., attr(foo, "label")).
#' @param hidden.nodes A \code{\link{vector}} that specifies the number of hidden nodes in each
#' hidden layer (and hence implicitly the number of hidden layers). Alternatively, a comma-delimited
#' string of integers may be provided.
#' @param max.epochs Integer; the maximum number of epochs for which to train the network.
#' @param rand.verbose Prints extra info for checking the random number generation
#' @details Categorical predictor variables are converted to binary (dummy) variables.
#' @details The model is trained first using a random 70% of the data (after any subset) while measuring the
#' cross-validation loss on the remaining 30% of the data. Training is stopped at the sooner of
#' \code{max.epochs} and 3 epochs of no improvement in cross-validation loss. The final model
#' is then retrained on all data (after any \code{"subset"}).
#'
#' @importFrom stats sd
#' @importFrom flipU ConvertCommaSeparatedStringToVector StopForUserError
#' @export
DeepLearning <- function(formula,
                         data = NULL,
                         subset = NULL,
                         weights = NULL,
                         output = "Accuracy",
                         missing  = "Exclude cases with missing data",
                         normalize = TRUE,
                         seed = 12321,
                         rand.verbose = FALSE,
                         show.labels = FALSE,
                         hidden.nodes = 10,
                         max.epochs = 100)
{
    ####################################################################
    ##### Error checking specific to this function                ######
    ####################################################################

    if (!is.numeric(hidden.nodes))
    {
        hidden.nodes <- ConvertCommaSeparatedStringToVector(hidden.nodes)
        hidden.nodes <- suppressWarnings(as.integer(hidden.nodes))
        if (any(is.na(hidden.nodes)) || any(hidden.nodes <= 0))
            StopForUserError("Nodes of hidden layers must be specified as comma separated positive integers.")
    }

    ####################################################################
    ##### Reading in the data and doing some basic tidying        ######
    ####################################################################

    # Identify whether subset and weights are variables in the environment or in data.
    subset.description <- try(deparse(substitute(subset)), silent = TRUE)
    subset <- eval(substitute(subset), data, parent.frame())
    weights.description <- try(deparse(substitute(weights)), silent = TRUE)
    weights <- eval(substitute(weights), data, parent.frame())

    prepared.data <- prepareMachineLearningData(formula, data, subset, subset.description,
                                                weights, weights.description, missing, seed,
                                                bootstrap.weights = FALSE)

    unweighted.training.data <- prepared.data$unweighted.training.data

    ####################################################################
    ##### Processing specific to this function                    ######
    ####################################################################

    # No need to resample weights because keras uses sample_weight for each sample's loss
    cleaned.weights <- prepared.data$cleaned.weights

    # X is a normalized numeric matrix with dummy encoding of factors
    X <- as.matrix(AsNumeric(unweighted.training.data[, -prepared.data$outcome.i]))
    if (normalize)
    {
        means <- colMeans(X)
        stdevs <- apply(X, 2, sd)
        X[, stdevs != 0] <- scale(X[, stdevs != 0], center = means[stdevs != 0], scale = stdevs[stdevs != 0])
    }

    Y <- unweighted.training.data[[prepared.data$outcome.i]]
    # Binary factor encoded as a vector of 0s and 1s, multiclass is dummy encoded
    if (!prepared.data$numeric.outcome)
        if (nlevels(Y) > 2)
            Y <- AsNumeric(unweighted.training.data[[prepared.data$outcome.i]],
                           name = prepared.data$outcome.name)
    else
        Y <- as.numeric(Y) - 1
    Y <- as.matrix(Y)

    ####################################################################
    ##### Fitting the model. Ideally, this should be a call to     #####
    ##### another function, with the output of that function       #####
    ##### called 'original'.                                       #####
    ####################################################################

    set.seed(seed)
    nn <- neuralNetwork(X,
                        Y,
                        numeric.outcome = prepared.data$numeric.outcome,
                        hidden.nodes = hidden.nodes,
                        max.epochs = max.epochs,
                        seed = seed,
                        rand.verbose = rand.verbose,
                        weights = cleaned.weights)
    result <- list(original = nn$original,
                   original.serial = nn$original.serial,
                   cross.validation = nn$cross.validation)

    ####################################################################
    ##### Saving direct input parameters                           #####
    ####################################################################

    result$hidden.nodes <- hidden.nodes
    result$output <- output
    result$missing <- missing
    result$normalize <- normalize
    result$training.means <- if (normalize) means else NULL
    result$training.stdevs <- if (normalize) stdevs else NULL
    class(result) <- c("DeepLearning", class(result))

    ####################################################################
    ##### Saving processed information                             #####
    ####################################################################

    result <- saveMachineLearningResults(result, prepared.data, show.labels)
    result[["estimation.data.template"]] <- prepared.data[["estimation.data.template"]]
    attr(result, "ChartData") <- prepareDLChartData(result)
    result
}

#' @importFrom reticulate py_is_null_xptr
#' @importFrom stats setNames
prepareDLChartData <- function(x, ...)
{
    if (py_is_null_xptr(x[["original"]])) {
        x[["original"]] <- loadSerializedModel(x[["original.serial"]])
    }
    output.type <- x[["output"]]
    if (output.type == "Accuracy") {
        calcAccuracy(x)
    } else if (output.type == "Prediction-Accuracy Table") {
        ExtractChartData(x[["confusion"]])
    } else if (output.type == "Cross Validation") {
        data.frame(x[["cross.validation"]][["metrics"]]) |>
            setNames(c("Training accuracy", "Training loss", "Validation accuracy", "Validation loss"))
    } else {
        as.matrix(capture.output(print(x[["original"]])))
    }
}

#' @importFrom keras3 keras_model_sequential optimizer_rmsprop layer_dense layer_dropout to_categorical
#' @importFrom keras3 compile fit callback_early_stopping set_random_seed save_model
#' @importFrom utils tail
neuralNetwork <- function(X,
                          Y,
                          hidden.nodes = c(256, 128),
                          max.epochs = 100,
                          activation.functions = "relu",
                          dropout.rates = c(),
                          batch.size = 128,
                          numeric.outcome = TRUE,
                          seed = 12321,
                          rand.verbose = FALSE,
                          weights = NULL) {

    set_random_seed(seed)
    if (rand.verbose) {
        cat("Seed:", seed, "\n")
    }

    if (length(activation.functions) < length(hidden.nodes)) {
        last.activation.function <- tail(activation.functions, 1L)
        activation.functions <- c(
            activation.functions,
            rep(last.activation.function, length(hidden.nodes) - length(activation.functions))
        )
    }

    # defaults for numeric outcome
    output.shape <- 1
    output.activation <- NULL
    cost.function <- "mse"
    metrics <- "mae"
    if (!numeric.outcome) {
        metrics <- "accuracy"
        if (NCOL(Y) > 1) {
            output.shape <- NCOL(Y)
            output.activation <- "softmax"
            cost.function <- "categorical_crossentropy"
        } else {
            output.activation <- "sigmoid"
            cost.function <- "binary_crossentropy"
        }
    }
    # create a function that builds the model one layer at a time.
    # called for cross-validation then again for the final model
    build.model <- function() {
        model <- keras_model_sequential(input_shape = ncol(X))
        # hidden layers
        for (i in seq_along(hidden.nodes)) {
            model <- layer_dense(
                model,
                units = hidden.nodes[i],
                activation = activation.functions[i]
            )
            if (i <= length(dropout.rates)) {
                model <- layer_dropout(model, rate = dropout.rates[i])
            }
        }
        # output layer
        model <- layer_dense(model, output.shape, activation = output.activation)

        model |> compile(
            loss = cost.function,
            optimizer = optimizer_rmsprop(),
            metrics = metrics
        )
        model
    }

    # randomly shuffle the data
    shuffle <- sample(NROW(X))
    X <- X[shuffle, , drop = FALSE]
    Y <- Y[shuffle, ]

    # train until no improvement in validation loss for 3 epochs
    model <- build.model()
    fit.args <- list(
        model, X, Y,
        epochs = max.epochs,
        batch_size = batch.size,
        validation_split = 0.3,   # last 30% of samples are used for validation
        callbacks = c(callback_early_stopping(patience = 3)),
        verbose = 0
    )
    if (!is.null(weights)) {
        fit.args[["sample_weight"]] <- weights
    }
    history <- do.call(fit, fit.args)
    history[["metrics"]] <- history[["metrics"]][sort(names(history[["metrics"]]))]    # fix unstable ordering
    history[["params"]] <- history[["params"]][sort(names(history[["params"]]))]

    optimal.epochs <- length(history[["metrics"]][["val_loss"]])
    if (optimal.epochs == max.epochs) {
        warning("Cross validation loss is still decreasing after maximum number of epochs.",
                " Model may not have converged, consider increasing the maximum number of epochs.")
    } else {
        optimal.epochs <- max(1L, optimal.epochs - 3L)
    }

    # retrain on all data for optimal number of epochs
    model <- build.model()
    fit(
        model,
        X,
        Y,
        epochs = optimal.epochs,
        batch_size = batch.size,
        verbose = 0
    )

    list(
        original = model,
        original.serial = save_model(model, filepath = NULL),
        cross.validation = padMetrics(history)
    )
}

# This function fixes up a bug in keras::plot.keras_training_history
# which started occurring after tensorflow updated to version 2.2.0
padMetrics <- function(cv)
{
    epochs <- cv$params$epochs
    for (i in 1:4)
    {
        tmp <- cv$metrics[[i]]
        len <- length(tmp)
        if (len < epochs)
            cv$metrics[[i]] <- c(tmp, rep(NA, epochs - len))
    }
    return(cv)
}



#' @importFrom flipFormat DeepLearningTable ExtractCommonPrefix
#' @importFrom flipData Observed
#' @importFrom flipU IsCount
#' @importFrom utils read.table
#' @importFrom reticulate py_is_null_xptr
#' @importFrom graphics plot
#' @export
#' @method print DeepLearning
print.DeepLearning <- function(x, ...)
{
    if (py_is_null_xptr(x[["original"]])) {
        x[["original"]] <- loadSerializedModel(x[["original.serial"]])
    }

    if (x[["output"]] == "Accuracy") {
        print(formatAccuracy(x, "Deep Learning"))
    } else if (x[["output"]] == "Prediction-Accuracy Table") {
        print(x[["confusion"]])
    } else if (x[["output"]] == "Cross Validation") {
        print(plot(x[["cross.validation"]]))
    } else {
        print(x[["original"]])
        invisible(x)
    }
}


#' \code{predict.DeepLearning}
#'
#' Predicts values for numeric outcomes and group membership for categories based on \code{newdata}
#' and a fitted DeepLearning \code{object}.  A value (which may be NA) is returned for every instance
#' including those with missing data and for the fitted \code{data} before filtering in the case
#' that \code{newdata} is not specified.  NA is returned for cases with unfitted factor levels.
#' @param object A \code{DeepLearning} object.
#' @param newdata Optionally, a data frame including the variables used to fit the model.
#' If omitted, the \code{data} supplied to \code{DeepLearning()} is used before any filtering.
#' @param ... Additional arguments to pass to predict.DeepLearning.
#' @importFrom flipData CheckPredictionVariables ValidateNewData
#' @importFrom keras3 op_argmax
#' @importFrom reticulate py_is_null_xptr
#' @importFrom stats complete.cases
#' @export
predict.DeepLearning <- function(object, newdata = NULL, ...)
{
    if (py_is_null_xptr(object[["original"]])) {
        object[["original"]] <- loadSerializedModel(object[["original.serial"]])
    }

    newdata <- ValidateNewData(object, newdata)

    X <- as.matrix(AsNumeric(newdata))
    # R's NA is a NaN that numpy warns about when keras casts it to float32; a plain NaN casts silently
    X[is.na(X)] <- NaN
    constants <- object[["training.stdevs"]] == 0
    if (object[["normalize"]]) {
        X[, !constants] <- scale(
            X[, !constants, drop = FALSE],
            center = object[["training.means"]][!constants],
            scale = object[["training.stdevs"]][!constants]
        )
    }
    if (!object[["numeric.outcome"]]) {
        output <- predict(object[["original"]], X)
        predictions <- if (length(object[["outcome.levels"]]) > 2L) {
            as.numeric(op_argmax(output, axis = -1L, zero_indexed = TRUE))
        } else {
            output > 0.5
        }
        # The network outputs NaN for cases with missing predictors, which op_argmax maps to the first class
        predictions[!complete.cases(output)] <- NA

        predictions <- factor(
            predictions + 1L,
            levels = seq_along(object[["outcome.levels"]]),
            labels = object[["outcome.levels"]]
        )
    } else {
        predictions <- predict(object[["original"]], X)
    }
    predictions
}

#' @importFrom flipData ValidateNewData
#' @importFrom reticulate py_is_null_xptr
#' @export
Probabilities.DeepLearning <- function(object, newdata = NULL, ...)
{
    requireCategoricalOutcome(object)
    newdata <- ValidateNewData(object, newdata)

    if (py_is_null_xptr(object[["original"]])) {
        object[["original"]] <- loadSerializedModel(object[["original.serial"]])
    }

    X <- as.matrix(AsNumeric(newdata))
    # R's NA is a NaN that numpy warns about when keras casts it to float32; a plain NaN casts silently
    X[is.na(X)] <- NaN
    constants <- object[["training.stdevs"]] == 0
    if (object[["normalize"]]) {
        X[, !constants] <- scale(
            X[, !constants, drop = FALSE],
            center = object[["training.means"]][!constants],
            scale = object[["training.stdevs"]][!constants]
        )
    }

    probabilities <- predict(object[["original"]], X)
    if (length(object[["outcome.levels"]]) == 2) {
        probabilities <- cbind(1 - probabilities, probabilities)
    }
    colnames(probabilities) <- object[["outcome.levels"]]
    probabilities
}

# Outputs created with the keras package (Keras 2) store the model as the raw bytes of an HDF5 file.
# keras3::load_model() writes raw bytes to a .keras file, which Keras 3 only reads as a zip archive,
# so HDF5 bytes are written to a .h5 file and loaded with the legacy HDF5 loader instead.
#' @importFrom keras3 load_model
#' @noRd
loadSerializedModel <- function(serialized.model)
{
    hdf5.signature <- as.raw(c(0x89, 0x48, 0x44, 0x46, 0x0d, 0x0a, 0x1a, 0x0a))
    if (!identical(serialized.model[seq_along(hdf5.signature)], hdf5.signature)) {
        return(load_model(serialized.model))
    }
    filepath <- tempfile(pattern = "keras_model-", fileext = ".h5")
    on.exit(unlink(filepath), add = TRUE)
    writeBin(serialized.model, filepath)
    fixKeras2InputShape(filepath)
    # The model is only used for prediction, so the Keras 2 optimizer and loss aren't restored
    load_model(filepath, compile = FALSE)
}

# Keras 2.2 saved the input shape on the first layer as batch_input_shape, with no InputLayer.
# Keras 3's legacy loader copies batch_input_shape to input_shape without dropping the batch
# dimension, so the model expects an extra dimension. The saved configuration is rewritten to give
# input_shape without the batch dimension. Configurations with an InputLayer already load correctly.
#' @importFrom reticulate import py_set_item
#' @noRd
fixKeras2InputShape <- function(filepath)
{
    h5.file <- import("h5py")[["File"]](filepath, "r+")
    on.exit(h5.file[["close"]](), add = TRUE)
    config <- h5.file[["attrs"]][["model_config"]]
    if (grepl(pattern = r"("class_name":\s*"InputLayer")", x = config)) {
        return(invisible(NULL))
    }
    config <- gsub(pattern = r"("batch_input_shape":\s*\[null,\s*)", replacement = r"("input_shape": [)", x = config)
    py_set_item(h5.file[["attrs"]], key = "model_config", value = config)
    invisible(NULL)
}
