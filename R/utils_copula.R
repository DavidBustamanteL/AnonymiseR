######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Gaussian Copula Configuration ####

.anon_copula_config = function(
    min_complete = 10L,
    matrix_use = "pairwise.complete.obs",
    min_eigenvalue = 1e-6,
    regularise = TRUE,
    on_failure = "omit"
) {

    .anon_validate_numeric(
        value = min_complete,
        argument = "min_complete",
        minimum = 3,
        integer = TRUE
    )

    .anon_validate_choice(
        value = matrix_use,
        choices = c(
            "pairwise.complete.obs",
            "complete.obs"
        ),
        argument = "matrix_use"
    )

    .anon_validate_numeric(
        value = min_eigenvalue,
        argument = "min_eigenvalue",
        minimum = .Machine$double.eps,
        maximum = 0.1
    )

    .anon_validate_logical(
        value = regularise,
        argument = "regularise"
    )

    .anon_validate_choice(
        value = on_failure,
        choices = c(
            "omit",
            "error"
        ),
        argument = "on_failure"
    )

    list(
        min_complete = min_complete,
        matrix_use = matrix_use,
        min_eigenvalue = min_eigenvalue,
        regularise = regularise,
        on_failure = on_failure
    )
}


#### 2. Copula Variable Preparation ####

###### 2.1. Supported Variable Types ####

.anon_copula_supported_types = function() {

    c(
        .anon_dependence_numeric_types(),
        "binary",
        "ordinal"
    )
}


###### 2.2. Rank-Based Pseudo-Observations ####

.anon_copula_pseudo_observations = function(x) {

    result = rep(
        NA_real_,
        length(x)
    )

    valid = is.finite(x)

    n = sum(valid)

    if (n == 0L) {

        return(result)
    }

    ranks = rank(
        x[valid],
        ties.method = "average"
    )

    result[valid] = (
        ranks - 0.5
    ) / n

    result
}


###### 2.3. Gaussian Rank Transformation ####

.anon_copula_normal_scores = function(x) {

    probabilities =
        .anon_copula_pseudo_observations(x)

    stats::qnorm(probabilities)
}


###### 2.4. Categorical Rank Encoding ####

.anon_copula_categorical_scores = function(
    x,
    fitted
) {

    if (
        !isTRUE(fitted$fitted) ||
        length(fitted$labels) < 2L
    ) {

        return(NULL)
    }

    if (is.factor(x)) {

        x = as.character(x)
    }

    as.numeric(
        match(
            x,
            fitted$labels
        )
    )
}


#### 3. Copula Data Matrix Preparation ####

.anon_copula_matrix = function(
    data,
    config = .anon_copula_config()
) {

    if (is.data.frame(data)) {

        valid = vapply(
            data,
            is.numeric,
            logical(1)
        )

        if (!all(valid)) {

            stop(
                "Copula input must contain numerical encodings.",
                call. = FALSE
            )
        }

        data = as.matrix(data)
    }

    if (
        !is.matrix(data) ||
        !is.numeric(data) ||
        ncol(data) == 0L
    ) {

        stop(
            "Copula input must be a non-empty numerical matrix.",
            call. = FALSE
        )
    }

    if (is.null(colnames(data))) {

        colnames(data) = paste0(
            "V",
            seq_len(ncol(data))
        )
    }

    if (
        anyNA(colnames(data)) ||
        any(colnames(data) == "") ||
        anyDuplicated(colnames(data))
    ) {

        stop(
            "Copula variables must have valid unique names.",
            call. = FALSE
        )
    }

    data[!is.finite(data)] = NA_real_

    n_total = nrow(data)

    complete = rowSums(
        is.na(data)
    ) == 0L

    n_complete = sum(complete)

    if (
        identical(
            config$matrix_use,
            "complete.obs"
        )
    ) {

        data = data[
            complete,
            ,
            drop = FALSE
        ]
    }

    scores = matrix(
        NA_real_,
        nrow = nrow(data),
        ncol = ncol(data),
        dimnames = list(
            NULL,
            colnames(data)
        )
    )

    for (j in seq_len(ncol(data))) {

        scores[, j] =
            .anon_copula_normal_scores(
                data[, j]
            )
    }

    list(
        scores = scores,
        variables = colnames(data),
        n_total = n_total,
        n_complete = n_complete,
        matrix_use = config$matrix_use
    )
}


#### 4. Latent Dependence Estimation ####

.anon_copula_correlation = function(
    scores,
    min_complete = 10L
) {

    variables = colnames(scores)

    p = ncol(scores)

    correlation = matrix(
        NA_real_,
        nrow = p,
        ncol = p,
        dimnames = list(
            variables,
            variables
        )
    )

    sample_sizes = matrix(
        0L,
        nrow = p,
        ncol = p,
        dimnames = list(
            variables,
            variables
        )
    )

    for (i in seq_len(p)) {

        for (j in seq.int(i, p)) {

            complete = is.finite(
                scores[, i]
            ) & is.finite(
                scores[, j]
            )

            n = sum(complete)

            sample_sizes[i, j] = n

            sample_sizes[j, i] = n

            if (n < min_complete) {

                next
            }

            x = scores[
                complete,
                i
            ]

            y = scores[
                complete,
                j
            ]

            value = .anon_dependence_pearson(
                x = x,
                y = y,
                min_complete = min_complete
            )

            correlation[i, j] = value

            correlation[j, i] = value
        }
    }

    list(
        correlation = correlation,
        sample_sizes = sample_sizes
    )
}


#### 5. Correlation Matrix Regularisation ####

###### 5.1. Empty Regularisation Result ####

.anon_copula_empty_regularisation = function() {

    list(
        status = "not_assessed",
        available = FALSE,
        regularised = FALSE,
        correlation = NULL,
        shrinkage = NA_real_,
        minimum_eigenvalue_before = NA_real_,
        minimum_eigenvalue_after = NA_real_,
        maximum_adjustment = NA_real_
    )
}


###### 5.2. Positive-Definite Correlation Adjustment ####

.anon_copula_regularise = function(
    correlation,
    config = .anon_copula_config()
) {

    result =
        .anon_copula_empty_regularisation()

    if (
        !is.matrix(correlation) ||
        nrow(correlation) == 0L ||
        nrow(correlation) != ncol(correlation)
    ) {

        result$status = "invalid_matrix"

        return(result)
    }

    if (
        any(!is.finite(correlation))
    ) {

        result$status = "undefined_correlations"

        return(result)
    }

    if (
        !isSymmetric(
            correlation,
            tol = 1e-8
        )
    ) {

        result$status = "non_symmetric_matrix"

        return(result)
    }

    if (
        any(
            abs(
                diag(correlation) - 1
            ) > 1e-8
        ) ||
        any(
            abs(correlation) > 1 + 1e-8
        )
    ) {

        result$status = "invalid_correlation_matrix"

        return(result)
    }

    original = correlation

    correlation = (
        correlation +
            t(correlation)
    ) / 2

    diag(correlation) = 1

    eigenvalues = eigen(
        correlation,
        symmetric = TRUE,
        only.values = TRUE
    )$values

    minimum = min(eigenvalues)

    result$minimum_eigenvalue_before =
        minimum

    shrinkage = 0

    if (
        minimum < config$min_eigenvalue
    ) {

        if (!config$regularise) {

            result$status =
                "regularisation_required"

            return(result)
        }

        target = config$min_eigenvalue +
            1e-10

        shrinkage = (
            target - minimum
        ) / (
            1 - minimum
        )

        shrinkage = max(
            0,
            min(1, shrinkage)
        )

        identity = diag(
            nrow(correlation)
        )

        correlation = (
            1 - shrinkage
        ) * correlation +
            shrinkage * identity

        diag(correlation) = 1
    }

    decomposition = tryCatch(

        chol(correlation),

        error = function(e) NULL
    )

    if (is.null(decomposition)) {

        result$status =
            "decomposition_failed"

        return(result)
    }

    result$minimum_eigenvalue_after = min(

        eigen(
            correlation,
            symmetric = TRUE,
            only.values = TRUE
        )$values
    )

    result$maximum_adjustment = max(
        abs(
            correlation - original
        )
    )

    result$correlation = correlation

    result$shrinkage = shrinkage

    result$regularised = shrinkage > 0

    result$available = TRUE

    result$status = if (result$regularised) {

        "regularised"

    } else {

        "unchanged"
    }

    result
}


#### 6. Gaussian Copula Model Fitting ####

.anon_fit_copula = function(
    data,
    config = .anon_copula_config()
) {

    config = do.call(
        .anon_copula_config,
        config
    )

    prepared = .anon_copula_matrix(
        data = data,
        config = config
    )

    dependence = .anon_copula_correlation(
        scores = prepared$scores,
        min_complete = config$min_complete
    )

    regularisation = .anon_copula_regularise(
        correlation = dependence$correlation,
        config = config
    )

    result = list(

        model = "gaussian_copula",

        estimator = "normal_scores_correlation",

        status = if (
            regularisation$available
        ) {

            "fitted"

        } else {

            regularisation$status
        },

        fitted = regularisation$available,

        variables = prepared$variables,

        n_total = prepared$n_total,

        n_complete = prepared$n_complete,

        sample_sizes =
            dependence$sample_sizes,

        correlation_raw =
            dependence$correlation,

        correlation =
            regularisation$correlation,

        regularisation = regularisation,

        configuration = config,

        privacy = list(
            local_only = TRUE,
            raw_observations_retained = FALSE,
            latent_observations_retained = FALSE,
            differential_privacy = FALSE,
            safe_for_external_release = FALSE
        )
    )

    structure(
        result,
        class = "anonymiser_gaussian_copula"
    )
}


#### 7. Multivariate Gaussian Generation ####

.anon_copula_draw_latent = function(
    n,
    correlation,
    seed = NULL
) {

    .anon_univariate_validate_n(n)

    validated = .anon_copula_regularise(
        correlation = correlation,
        config = .anon_copula_config(
            regularise = FALSE
        )
    )

    if (!validated$available) {

        return(NULL)
    }

    correlation = validated$correlation

    p = ncol(correlation)

    if (
        as.double(n) * p >
            .Machine$integer.max
    ) {

        stop(
            "Requested latent matrix is too large.",
            call. = FALSE
        )
    }

    .anon_univariate_with_seed(
        seed = seed,

        fun = function() {

            independent = matrix(
                stats::rnorm(n * p),
                nrow = n,
                ncol = p
            )

            result = independent %*%
                chol(correlation)

            colnames(result) =
                colnames(correlation)

            result
        }
    )
}


#### 8. Copula Probability Transformation ####

.anon_copula_latent_to_uniform = function(z) {

    result = stats::pnorm(z)

    epsilon = .Machine$double.eps

    result[result < epsilon] =
        epsilon

    result[result > 1 - epsilon] =
        1 - epsilon

    result
}


#### 9. Joint Copula Probability Generation ####

.anon_generate_copula = function(
    fitted,
    n,
    seed = NULL
) {

    .anon_univariate_validate_n(n)

    .anon_validate_seed(seed)

    result = list(
        status = "not_generated",
        generated = FALSE,
        n_requested = n,
        n_generated = 0L,
        probabilities = NULL
    )

    if (
        !is.list(fitted) ||
        !isTRUE(fitted$fitted)
    ) {

        result$status = "copula_not_fitted"

        return(result)
    }

    latent = .anon_copula_draw_latent(
        n = n,
        correlation = fitted$correlation,
        seed = seed
    )

    if (
        is.null(latent) ||
        any(!is.finite(latent))
    ) {

        result$status = "latent_generation_failed"

        return(result)
    }

    probabilities =
        .anon_copula_latent_to_uniform(latent)

    if (
        any(!is.finite(probabilities)) ||
        any(probabilities <= 0) ||
        any(probabilities >= 1)
    ) {

        result$status = "invalid_probabilities"

        return(result)
    }

    result$probabilities = probabilities

    result$n_generated = nrow(probabilities)

    result$status = "generated"

    result$generated = TRUE

    result
}