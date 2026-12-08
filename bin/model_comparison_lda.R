prepare_model_comparison <- function(training, obs) {
	predictors <- training[-1L]
	if (!identical(names(predictors), names(obs))) {
		stop("Training and observed model-comparison predictors must match in name and order.")
	}
	if (any(!is.finite(as.matrix(predictors)))) {
		stop("Model-comparison training predictors must be finite.")
	}
	keep <- vapply(predictors, function(x) any(x != x[1L]), logical(1))
	if (!any(keep)) {
		stop("No variable predictors remain for model comparison.")
	}

	obs <- obs[, keep, drop = FALSE]
	predictors <- predictors[, keep, drop = FALSE]
	grouping <- training$modIndexes
	training <- data.frame(modIndexes = grouping, predictors, check.names = FALSE)
	result <- list(training = training, obs = obs)

	# MASS tests the pooled SD after centering within each class.
	tol <- 1e-4
	lda_keep <- vapply(predictors, function(x) {
		stats::sd(x - ave(x, grouping)) >= tol
	}, logical(1))
	if (!any(lda_keep)) {
		message("LDA augmentation unavailable: no predictors have sufficient within-class variation.")
		return(result)
	}

	lda_training <- training[, c(TRUE, lda_keep), drop = FALSE]
	lda_fit <- tryCatch(
		MASS::lda(modIndexes ~ ., data = lda_training, tol = tol),
		error = function(e) {
			reason <- conditionMessage(e)
			if (!reason %in% c("rank = 0: variables are numerically constant",
			                  "group means are numerically identical")) {
				stop(e)
			}
			message("LDA augmentation unavailable: ", reason)
			NULL
		}
	)
	if (!is.null(lda_fit)) {
		result$training <- cbind(training, stats::predict(lda_fit, training)$x)
		result$obs <- cbind(obs, stats::predict(lda_fit, obs)$x)
	}
	result
}
