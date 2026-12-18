######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Categorical Generation Configuration ####

.anon_categorical_config = function(
    prior = 1,
    min_count = 5L,
    max_categories = 50L,
    probabilities = "posterior_draw",
    allow_constant = FALSE,
    on_failure = "omit"
) {

    .anon_validate_numeric(
        value = prior,
        argument = "prior",
        minimum = .Machine$double.eps
    )

    .anon_validate_numeric(
        value = min_count,
        argument = "min_count",
        minimum = 1,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = max_categories,
        argument = "max_categories",
        minimum = 2,
        integer = TRUE
    )

    .anon_validate_choice(
        value = probabilities,
        choices = c(
            "posterior_draw",
            "posterior_mean"
        ),
        argument = "probabilities"
    )

    .anon_validate_logical(
        value = allow_constant,
        argument = "allow_constant"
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
        prior = prior,
        min_count = min_count,
        max_categories = max_categories,
        probabilities = probabilities,
        allow_constant = allow_constant,
        on_failure = on_failure
    )
}


#### 2. Dirichlet Distribution Utilities ####

###### 2.1. Concentration Parameter Validation ####

.anon_dirichlet_validate_alpha = function(alpha) {

    if (
        !is.numeric(alpha) ||
        length(alpha) == 0L ||
        any(!is.finite(alpha)) ||
        any(alpha <= 0) ||
        !is.finite(sum(alpha))
    ) {

        stop(
            paste0(
                "Dirichlet concentration parameters ",
                "must be finite and strictly positive."
            ),
            call. = FALSE
        )
    }

    invisible(TRUE)
}


###### 2.2. Dirichlet Prior Preparation ####

.anon_dirichlet_prior = function(
    prior,
    k
) {

    .anon_validate_numeric(
        value = k,
        argument = "k",
        minimum = 1,
        integer = TRUE
    )

    .anon_dirichlet_validate_alpha(prior)

    if (length(prior) == 1L) {

        return(
            rep(
                prior,
                times = k
            )
        )
    }

    if (length(prior) != k) {

        stop(
            "The prior must contain one value or k values.",
            call. = FALSE
        )
    }

    as.numeric(prior)
}


###### 2.3. Dirichlet Posterior Updating ####

.anon_dirichlet_posterior = function(
    counts,
    prior = 1
) {

    if (
        !is.numeric(counts) ||
        length(counts) == 0L ||
        any(!is.finite(counts)) ||
        any(counts < 0) ||
        any(counts != floor(counts))
    ) {

        stop(
            "Category counts must be non-negative integers.",
            call. = FALSE
        )
    }

    prior = .anon_dirichlet_prior(
        prior = prior,
        k = length(counts)
    )

    posterior = prior + counts

    .anon_dirichlet_validate_alpha(
        posterior
    )

    posterior
}


###### 2.4. Dirichlet Expected Probabilities ####

.anon_dirichlet_mean = function(alpha) {

    .anon_dirichlet_validate_alpha(alpha)

    alpha / sum(alpha)
}


###### 2.5. Dirichlet Variance ####

.anon_dirichlet_variance = function(alpha) {

    .anon_dirichlet_validate_alpha(alpha)

    total = sum(alpha)

    probabilities = alpha / total

    probabilities *
        (1 - probabilities) /
        (total + 1)
}


###### 2.6. Dirichlet Covariance Matrix ####

.anon_dirichlet_covariance = function(alpha) {

    .anon_dirichlet_validate_alpha(alpha)

    total = sum(alpha)

    probabilities = alpha / total

    result = -outer(
        probabilities,
        probabilities
    ) / (total + 1)

    diag(result) =
        .anon_dirichlet_variance(alpha)

    result
}


###### 2.7. Dirichlet Random Generation ####

.anon_dirichlet_draw = function(
    n,
    alpha,
    seed = NULL
) {

    .anon_univariate_validate_n(n)

    .anon_dirichlet_validate_alpha(alpha)

    .anon_validate_seed(seed)

    k = length(alpha)

    if (k == 1L) {

        return(
            matrix(
                1,
                nrow = n,
                ncol = 1L
            )
        )
    }

    if (
        as.double(n) * k >
            .Machine$integer.max
    ) {

        stop(
            "Requested Dirichlet matrix is too large.",
            call. = FALSE
        )
    }

    .anon_univariate_with_seed(
        seed = seed,

        fun = function() {

            draws = tryCatch(

                withCallingHandlers(

                    matrix(
                        stats::rgamma(
                            n = n * k,
                            shape = rep(
                                alpha,
                                each = n
                            ),
                            rate = 1
                        ),

                        nrow = n,
                        ncol = k
                    ),

                    warning = function(w) {

                        stop(
                            "Dirichlet generation failed.",
                            call. = FALSE
                        )
                    }
                ),

                error = function(e) NULL
            )

            if (
                is.null(draws) ||
                any(!is.finite(draws)) ||
                any(draws <= 0)
            ) {

                return(NULL)
            }

            # Row scaling protects against overflow
            # during the normalisation of gamma draws.

            maximum = apply(
                draws,
                1L,
                max
            )

            draws = sweep(
                draws,
                1L,
                maximum,
                "/"
            )

            result = sweep(
                draws,
                1L,
                rowSums(draws),
                "/"
            )

            if (
                any(!is.finite(result)) ||
                any(result <= 0) ||
                any(
                    abs(
                        rowSums(result) - 1
                    ) > 1e-10
                )
            ) {

                return(NULL)
            }

            result
        }
    )
}


#### 3. Supported Categorical Variable Types ####

.anon_categorical_supported_types = function() {

    c(
        "binary",
        "nominal",
        "ordinal"
    )
}


#### 4. Categorical Data Preparation ####

###### 4.1. Category Extraction ####

.anon_categorical_extract = function(
    x,
    type
) {

    if (
        !type %in%
            .anon_categorical_supported_types()
    ) {

        return(NULL)
    }

    if (is.factor(x)) {

        labels = levels(x)

        index = match(
            as.character(x),
            labels
        )

    } else if (is.logical(x)) {

        labels = c(
            FALSE,
            TRUE
        )

        index = match(
            x,
            labels
        )

    } else if (is.numeric(x)) {

        labels = sort(
            unique(
                x[is.finite(x)]
            )
        )

        index = rep(
            NA_integer_,
            length(x)
        )

        valid = is.finite(x)

        index[valid] = match(
            x[valid],
            labels
        )

    } else if (is.character(x)) {

        if (identical(type, "ordinal")) {

            return(NULL)
        }

        labels = sort(
            unique(
                x[!is.na(x)]
            ),
            method = "radix"
        )

        index = match(
            x,
            labels
        )

    } else {

        return(NULL)
    }

    counts = tabulate(
        index[!is.na(index)],
        nbins = length(labels)
    )

    observed = counts > 0L

    list(
        labels = labels[observed],
        counts = counts[observed],
        n_observed = sum(counts),
        n_missing = length(x) - sum(counts),
        original_class = class(x),
        original_storage = typeof(x),
        factor = is.factor(x),
        ordered = is.ordered(x)
    )
}


###### 4.2. Rare Category Suppression ####

.anon_categorical_suppress = function(
    prepared,
    min_count = 5L
) {

    retained = prepared$counts >= min_count

    list(
        labels = prepared$labels[retained],
        counts = prepared$counts[retained],
        n_categories = length(prepared$counts),
        n_retained = sum(retained),
        n_categories_suppressed = sum(!retained),
        n_observations_suppressed =
            sum(prepared$counts[!retained])
    )
}


#### 5. Categorical Model Estimation ####

###### 5.1. Empty Categorical Model ####

.anon_categorical_empty_model = function(
    variable,
    type,
    n
) {

    list(
        variable = variable,
        type = type,
        model = NA_character_,
        status = "not_fitted",
        fitted = FALSE,

        n_total = n,
        n_observed = NA_integer_,
        n_missing = NA_integer_,

        n_categories = NA_integer_,
        n_retained = NA_integer_,
        n_categories_suppressed = NA_integer_,
        n_observations_suppressed = NA_integer_,

        labels = NULL,
        counts = NULL,
        prior = NULL,
        posterior = NULL,
        posterior_mean = NULL,
        posterior_variance = NULL,
        posterior_covariance = NULL,

        original_class = NULL,
        original_storage = NULL,
        factor = FALSE,
        ordered = FALSE
    )
}


###### 5.2. Individual Categorical Model Fitting ####

.anon_fit_categorical = function(
    x,
    variable,
    type,
    potential_identifier = FALSE,
    config = .anon_categorical_config()
) {

    config = do.call(
        .anon_categorical_config,
        config
    )

    result = .anon_categorical_empty_model(
        variable = variable,
        type = type,
        n = length(x)
    )

    if (
        isTRUE(potential_identifier) ||
        identical(type, "identifier")
    ) {

        result$status = "identifier_excluded"

        return(result)
    }

    prepared = .anon_categorical_extract(
        x = x,
        type = type
    )

    if (is.null(prepared)) {

        result$status = "unsupported_type_or_encoding"

        return(result)
    }

    result$n_observed = prepared$n_observed

    result$n_missing = prepared$n_missing

    result$n_categories =
        length(prepared$labels)

    if (prepared$n_observed == 0L) {

        result$status = "no_observed_categories"

        return(result)
    }

    if (
        identical(type, "binary") &&
        length(prepared$labels) > 2L
    ) {

        result$status = "invalid_binary_support"

        return(result)
    }

    if (
        length(prepared$labels) >
            config$max_categories
    ) {

        result$status = "too_many_categories"

        return(result)
    }

    restricted = .anon_categorical_suppress(
        prepared = prepared,
        min_count = config$min_count
    )

    result$n_retained =
        restricted$n_retained

    result$n_categories_suppressed =
        restricted$n_categories_suppressed

    result$n_observations_suppressed =
        restricted$n_observations_suppressed

    if (restricted$n_retained == 0L) {

        result$status = "all_categories_suppressed"

        return(result)
    }

    if (
        restricted$n_retained == 1L &&
        !config$allow_constant
    ) {

        result$status = "single_category_protected"

        return(result)
    }

    prior = .anon_dirichlet_prior(
        prior = config$prior,
        k = restricted$n_retained
    )

    posterior = .anon_dirichlet_posterior(
        counts = restricted$counts,
        prior = prior
    )

    result$model = if (
        restricted$n_retained == 1L
    ) {

        "constant_category"

    } else if (
        identical(type, "binary")
    ) {

        "beta_bernoulli"

    } else {

        "dirichlet_categorical"
    }

    result$labels = restricted$labels

    result$counts = restricted$counts

    result$prior = prior

    result$posterior = posterior

    result$posterior_mean =
        .anon_dirichlet_mean(posterior)

    result$posterior_variance =
        .anon_dirichlet_variance(posterior)

    result$posterior_covariance =
        .anon_dirichlet_covariance(posterior)

    result$original_class =
        prepared$original_class

    result$original_storage =
        prepared$original_storage

    result$factor = prepared$factor

    result$ordered = prepared$ordered

    result$status = "fitted"

    result$fitted = TRUE

    result
}


#### 6. Posterior Probability Generation ####

.anon_categorical_probabilities = function(
    fitted,
    method = "posterior_draw",
    seed = NULL
) {

    .anon_validate_choice(
        value = method,
        choices = c(
            "posterior_draw",
            "posterior_mean"
        ),
        argument = "method"
    )

    if (!isTRUE(fitted$fitted)) {

        return(NULL)
    }

    if (method == "posterior_mean") {

        return(
            .anon_dirichlet_mean(
                fitted$posterior
            )
        )
    }

    result = .anon_dirichlet_draw(
        n = 1L,
        alpha = fitted$posterior,
        seed = seed
    )

    if (is.null(result)) {

        return(NULL)
    }

    as.numeric(
        result[1L, ]
    )
}


#### 7. Dirichlet-Multinomial Count Generation ####

.anon_dirichlet_multinomial_draw = function(
    n,
    alpha,
    seed = NULL
) {

    .anon_univariate_validate_n(n)

    .anon_dirichlet_validate_alpha(alpha)

    .anon_univariate_with_seed(
        seed = seed,

        fun = function() {

            probabilities = .anon_dirichlet_draw(
                n = 1L,
                alpha = alpha
            )

            if (is.null(probabilities)) {

                return(NULL)
            }

            counts = stats::rmultinom(
                n = 1L,
                size = n,
                prob = as.numeric(
                    probabilities[1L, ]
                )
            )

            as.integer(
                counts[, 1L]
            )
        }
    )
}


#### 8. Categorical Observation Generation ####

###### 8.1. Categorical Class Restoration ####

.anon_categorical_restore = function(
    labels,
    fitted
) {

    if (isTRUE(fitted$factor)) {

        return(
            factor(
                labels,
                levels = fitted$labels,
                ordered = fitted$ordered
            )
        )
    }

    unname(labels)
}


###### 8.2. Empty Categorical Generation Result ####

.anon_categorical_empty_generation = function(
    variable,
    type,
    n
) {

    result = .anon_univariate_empty_variable(
        variable = variable,
        type = type,
        n = n
    )

    result$probabilities = NULL

    result$n_categories_retained = NA_integer_

    result$n_categories_suppressed = NA_integer_

    result$n_observations_suppressed = NA_integer_

    result
}


###### 8.3. Individual Categorical Generation ####

.anon_generate_categorical_variable = function(
    fitted,
    n,
    seed = NULL,
    config = .anon_categorical_config()
) {

    .anon_univariate_validate_n(n)

    .anon_validate_seed(seed)

    config = do.call(
        .anon_categorical_config,
        config
    )

    result = .anon_categorical_empty_generation(
        variable = fitted$variable,
        type = fitted$type,
        n = n
    )

    result$model = fitted$model

    result$n_categories_retained =
        fitted$n_retained

    result$n_categories_suppressed =
        fitted$n_categories_suppressed

    result$n_observations_suppressed =
        fitted$n_observations_suppressed

    if (!isTRUE(fitted$fitted)) {

        result$status = fitted$status

        return(result)
    }

    if (
        length(fitted$labels) == 1L &&
        !config$allow_constant
    ) {

        result$status = "single_category_protected"

        return(result)
    }

    generated = .anon_univariate_with_seed(
        seed = seed,

        fun = function() {

            probabilities =
                .anon_categorical_probabilities(
                    fitted = fitted,
                    method = config$probabilities
                )

            if (is.null(probabilities)) {

                return(NULL)
            }

            # Sampling category indices avoids sample()
            # interpreting a numerical category as a range.

            indices = sample.int(
                n = length(fitted$labels),
                size = n,
                replace = TRUE,
                prob = probabilities
            )

            labels = fitted$labels[indices]

            list(
                values = .anon_categorical_restore(
                    labels = labels,
                    fitted = fitted
                ),

                probabilities = probabilities
            )
        }
    )

    if (is.null(generated)) {

        result$status = "generation_failed"

        return(result)
    }

    values = generated$values

    if (
        length(values) != n ||
        anyNA(values)
    ) {

        result$status = "invalid_generated_values"

        return(result)
    }

    result$values = values

    result$probabilities =
        generated$probabilities

    result$n_generated = length(values)

    result$class_preserved = identical(
        class(values),
        fitted$original_class
    )

    result$storage_preserved = identical(
        typeof(values),
        fitted$original_storage
    )

    result$status = "generated"

    result$generated = TRUE

    result
}


#### 9. Categorical Generation Summary ####

.anon_categorical_summary = function(results) {

    result = .anon_univariate_summary(
        results
    )

    result$n_categories_retained = vapply(
        results,

        function(x) {

            as.integer(
                x$n_categories_retained
            )
        },

        integer(1)
    )

    result$n_categories_suppressed = vapply(
        results,

        function(x) {

            as.integer(
                x$n_categories_suppressed
            )
        },

        integer(1)
    )

    result$n_observations_suppressed = vapply(
        results,

        function(x) {

            as.integer(
                x$n_observations_suppressed
            )
        },

        integer(1)
    )

    result
}


#### 10. Dataset-Level Categorical Generation ####

.anon_generate_categorical = function(
    data,
    n = nrow(data),
    variables = NULL,
    types = NULL,
    seed = NULL,
    config = .anon_categorical_config()
) {

    .anon_validate_data(data)

    .anon_univariate_validate_n(n)

    .anon_validate_seed(seed)

    config = do.call(
        .anon_categorical_config,
        config
    )

    data = as.data.frame(data)

    classification = .anon_detect_types(
        data = data,
        types = types
    )

    if (is.null(variables)) {

        requested = names(data)[
            vapply(
                classification$details,

                function(detail) {

                    detail$type %in%
                        .anon_categorical_supported_types()
                },

                logical(1)
            )
        ]

    } else {

        requested = .anon_univariate_selection(
            data = data,
            variables = variables
        )
    }

    results = .anon_univariate_with_seed(
        seed = seed,

        fun = function() {

            lapply(
                names(data),

                function(variable) {

                    detail =
                        classification$details[[variable]]

                    if (!variable %in% requested) {

                        result =
                            .anon_categorical_empty_generation(
                                variable = variable,
                                type = detail$type,
                                n = 0L
                            )

                        result$status = "not_requested"

                        return(result)
                    }

                    fitted = .anon_fit_categorical(
                        x = data[[variable]],
                        variable = variable,
                        type = detail$type,
                        potential_identifier =
                            detail$potential_identifier,
                        config = config
                    )

                    .anon_generate_categorical_variable(
                        fitted = fitted,
                        n = n,
                        seed = NULL,
                        config = config
                    )
                }
            )
        }
    )

    names(results) = names(data)

    summary = .anon_categorical_summary(results)

    .anon_univariate_handle_failures(
        summary = summary,
        config = config
    )

    synthetic = .anon_univariate_assemble(
        results = results,
        n = n
    )

    structure(

        list(
            status = .anon_univariate_status(
                n_requested = length(requested),
                n_generated = ncol(synthetic)
            ),

            data = synthetic,

            summary = summary,

            counts = list(
                n_requested = n,
                n_generated = nrow(synthetic),
                n_variables_requested = length(requested),
                n_variables_generated = ncol(synthetic)
            ),

            configuration = config,

            privacy = list(
                local_only = TRUE,
                potential_identifiers_excluded = TRUE,
                rare_category_threshold = config$min_count,
                empirical_resampling_used = FALSE,
                category_labels_may_be_retained = TRUE,
                differential_privacy = FALSE,
                guaranteed_anonymous = FALSE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_categorical_generation"
    )
}