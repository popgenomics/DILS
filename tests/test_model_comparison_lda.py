from pathlib import Path
import subprocess
import unittest


HELPER = Path(__file__).resolve().parents[1] / "bin" / "model_comparison_lda.R"

CHECKS = r"""
library(abcrf)
source(commandArgs(trailingOnly = TRUE)[1])
labels <- factor(rep(c("A", "B"), each = 40))
g <- as.integer(labels) - 1
t <- rep(seq(-1, 1, length.out = 40), 2)
train <- data.frame(modIndexes = labels, weak = t + 0.23 * g, noise = cos(7 * t))
set.seed(2302)
target_t <- runif(80, -1, 1)
obs <- data.frame(weak = target_t + 0.23 * g, noise = cos(7 * target_t))

classify <- function(training, observation, lda) {
    set.seed(2301)
    fit <- abcrf(modIndexes ~ ., data = training, lda = lda, ntree = 250, ncores = 1)
    result <- predict(fit, observation, training, ntree = 250, ncores = 1)
    stopifnot(all(is.finite(result$post.prob)), all(result$post.prob >= 0),
              all(result$post.prob <= 1), all(rowSums(result$vote) == 250))
    list(oob = fit$prior.err, allocation = result$allocation, vote = result$vote,
         posterior = result$post.prob, names = fit$model.rf$forest$independent.variable.names)
}

ordinary <- prepare_model_comparison(train, obs)
reference <- MASS::lda(modIndexes ~ ., data = train)
stopifnot(identical(ordinary$training$LD1, as.numeric(predict(reference, train)$x)),
          identical(ordinary$obs$LD1, as.numeric(predict(reference, obs)$x)),
          identical(names(ordinary$training)[-1], names(ordinary$obs)),
          identical(classify(train, obs, TRUE), classify(ordinary$training, ordinary$obs, FALSE)))
cat("Ordinary input: exact axes, OOB, allocations, votes and posterior probabilities\n")

target <- list(exact = g, near = g + 5e-5 * t,
               small = (g + 0.5 * t) * 5e-5, one_class = g * (1 + t / 10))
target_obs <- list(exact = g, near = g + 5e-5 * target_t,
                   small = (g + 0.5 * target_t) * 5e-5, one_class = g * (1 + target_t / 10))
for (case in names(target)) {
    training <- cbind(train, constant = 4, target = target[[case]])
    observation <- cbind(obs, constant = 4, target = target_obs[[case]])
    inputs <- prepare_model_comparison(training, observation)
    stopifnot(identical(names(inputs$training), c("modIndexes", "weak", "noise", "target", "LD1")),
              identical(names(inputs$training)[-1], names(inputs$obs)))
    if (case != "one_class") {
        stopifnot(identical(inputs$training$LD1, ordinary$training$LD1),
                  identical(inputs$obs$LD1, ordinary$obs$LD1))
    }
    fit <- classify(inputs$training, inputs$obs, FALSE)
    stopifnot("target" %in% fit$names, sum(fit$allocation == labels) == 80)
    cat(case, "80/80, OOB", fit$oob, "\n")
}

for (delta in c(0, 1e-7)) {
    warning_seen <- FALSE
    inputs <- withCallingHandlers(
        prepare_model_comparison(cbind(train, duplicate = 2 * train$weak + delta * train$noise),
                                 cbind(obs, duplicate = 2 * obs$weak + delta * obs$noise)),
        warning = function(w) {
            stopifnot(grepl("collinear", conditionMessage(w)))
            warning_seen <<- TRUE
            invokeRestart("muffleWarning")
        }
    )
    stopifnot(warning_seen, identical(names(inputs$obs), c("weak", "noise", "duplicate", "LD1")))
    fit <- classify(inputs$training, inputs$obs, FALSE)
    stopifnot("duplicate" %in% fit$names)
}

check_unavailable <- function(training, observation) {
    reported <- FALSE
    result <- withCallingHandlers(prepare_model_comparison(training, observation),
        message = function(m) {
            reported <<- grepl("LDA augmentation unavailable", conditionMessage(m))
            invokeRestart("muffleMessage")
        })
    stopifnot(reported, identical(result$training, training), identical(result$obs, observation))
    classify(result$training, result$obs, FALSE)
}
no_axis <- check_unavailable(data.frame(modIndexes = labels, target = g), data.frame(target = g))
stopifnot(all(no_axis$allocation == labels))
check_unavailable(data.frame(modIndexes = labels, same_mean = rep(seq_len(40), 2)),
                  data.frame(same_mean = seq_len(80)))

bad <- tryCatch(prepare_model_comparison(train, obs[2:1]), error = conditionMessage)
stopifnot(is.character(bad), grepl("name and order", bad))
train$weak[1] <- NA
bad <- tryCatch(prepare_model_comparison(train, obs), error = conditionMessage)
stopifnot(is.character(bad), grepl("finite", bad))
"""


class ModelComparisonLdaTests(unittest.TestCase):
    def test_explicit_lda_retains_forest_predictors_and_matches_internal_lda(self):
        result = subprocess.run(
            ["Rscript", "-e", CHECKS, str(HELPER)],
            capture_output=True, text=True, timeout=60,
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
