######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Inverse Marginal Distribution Functions ####

###### 1.1. Continuous Quantile Functions ####

.anon_multivariate_quantile_continuous = function(
    probabilities,
    model,
    parameters
) {

    p = parameters

    switch(
        model,

        normal = stats::qnorm(
            probabilities,
            mean = p$mean,
            sd = p$sd
        ),

        lognormal = stats::qlnorm(
            probabilities,
            meanlog = p$meanlog,
            sdlog = p$sdlog
        ),

        exponential = stats::qexp(
            probabilities,
            rate = p$rate
        ),

        gamma = stats::qgamma(
            probabilities,
            shape = p$shape,
            scale = p$scale
        ),

        weibull = stats::qweibull(
            probabilities,
            shape = p$shape,
            scale = p$scale
        ),

        logistic = stats::qlogis(
            probabilities,
            location = p$location,
            scale = p$scale
        ),

        beta = stats::qbeta(
            probabilities,
            shape1 = p$shape1,
            shape2 = p$shape2
        ),

        NULL
    )
}


###### 1.2. Discrete Quantile Functions ####

.anon_multivariate_quantile_discrete = function(
    probabilities,
    model,
    parameters
) {

    p = parameters

    switch(
        model,

        poisson = stats::qpois(
            probabilities,
            lambda = p$lambda
        ),

        negative_binomial = stats::qnbinom(
            probabilities,
            size = p$size,
            mu = p$mu
        ),

        geometric = stats::qgeom(
            probabilities,
            prob = p$prob
        ),

        binomial = stats::qbinom(
            probabilities,
            size = p$size,
            prob = p$prob
        ),

        bernoulli = stats::qbinom(
            probabilities,
            size = 1,
            prob = p$prob
        ),

        discretised_normal = floor(
            stats::qnorm(
                probabilities,
                mean = p$mean,
                sd = p$sd
            ) + 0.5
        ),

        NULL
    )
}


###### 1.3. Inverse Marginal Distribution Dispatch ####

.anon_multivariate_quantile = function(
    probabilities,
    model,
    parameters
) {

    if (
        !is.numeric(probabilities) ||
        any(!is.finite(probabilities)) ||
        any(probabilities <= 0) ||
        any(probabilities >= 1)
    ) {

        return(NULL)
    }

    if (
        !.anon_univariate_validate_parameters(
            model = model,
            parameters = parameters
        )
    ) {

        return(NULL)
    }

    if (
        model %in%
            .anon_fitting_continuous_models()
    ) {

        return(
            .anon_multivariate_quantile_continuous(
                probabilities = probabilities,
                model = model,
                parameters = parameters
            )
        )
    }

    if (
        model %in%
            .anon_fitting_discrete_models()
    ) {

        return(
            .anon_multivariate_quantile_discrete(
                probabilities = probabilities,
                model = model,
                parameters = parameters
            )
        )
    }

    NULL
}


#### 2. Categorical Threshold Transformation ####

.anon_multivariate_categorical_quantile = function(
    probabilities,
    category_probabilities
) {

    if (
        !is.numeric(probabilities) ||
        any(!is.finite(probabilities)) ||
        any(probabilities <= 0) ||
        any(probabilities >= 1)
    ) {

        return(NULL)
    }

    if (
        !is.numeric(category_probabilities) ||
        length(category_probabilities) == 0L ||
        any(!is.finite(category_probabilities)) ||
        any(category_probabilities <= 0) ||
        abs(
            sum(category_probabilities) - 1
        ) > 1e-8
    ) {

        return(NULL)
    }

    cumulative = cumsum(
        category_probabilities
    )

    cumulative[length(cumulative)] = 1

    # Inverse categorical CDF:
    # select the first cumulative probability
    # greater than or equal to the uniform draw.

    indices = findInterval(
        probabilities,
        cumulative,
        left.open = TRUE
    ) + 1L

    pmin(
        indices,
        length(category_probabilities)
    )
}


#### 3. Marginal Model Preparation ####

###### 3.1. Empty Marginal Model ####

.anon_multivariate_empty_marginal = function(
    variable,
    type
) {

    list(
        variable = variable,
        type = type,
        kind = NA_character_,
        status = "not_fitted",
        fitted = FALSE,
        model = NULL,
        encoding = NULL
    )
}


###### 3.2. Numerical Marginal Preparation ####

.anon_multivariate_numeric_marginal = function(
    x,
    variable,
    type,
    potential_identifier = FALSE,
    trials = NULL,
    fitting_config = .anon_fitting_config()
) {

    result = .anon_multivariate_empty_marginal(
        variable = variable,
        type = type
    )

    result$kind = "numerical"

    fitted = .anon_fit_variable(
        x = x,
        variable = variable,
        type = type,
        potential_identifier = potential_identifier,
        trials = trials,
        config = fitting_config
    )

    if (!fitted$fitted) {

        result$status = fitted$status

        return(result)
    }

    if (
        identical(
            fitted$selected$model,
            "constant"
        )
    ) {

        result$status =
            "constant_excluded_from_copula"

        return(result)
    }

    encoding = .anon_fitting_prepare_data(
        x = x,
        type = type
    )

    if (is.null(encoding)) {

        result$status = "unsupported_encoding"

        return(result)
    }

    result$model = fitted$selected

    result$encoding = encoding

    result$status = "fitted"

    result$fitted = TRUE

    result
}


###### 3.3. Categorical Marginal Preparation ####

.anon_multivariate_categorical_marginal = function(
    x,
    variable,
    type,
    potential_identifier = FALSE,
    categorical_config = .anon_categorical_config()
) {

    result = .anon_multivariate_empty_marginal(
        variable = variable,
        type = type
    )

    result$kind = "categorical"

    fitted = .anon_fit_categorical(
        x = x,
        variable = variable,
        type = type,
        potential_identifier = potential_identifier,
        config = categorical_config
    )

    if (!fitted$fitted) {

        result$status = fitted$status

        return(result)
    }

    encoding =
        .anon_copula_categorical_scores(
            x = x,
            fitted = fitted
        )

    if (is.null(encoding)) {

        result$status =
            "constant_or_unsupported_encoding"

        return(result)
    }

    result$model = fitted

    result$encoding = encoding

    result$status = "fitted"

    result$fitted = TRUE

    result
}


###### 3.4. Marginal Preparation Dispatch ####

.anon_multivariate_prepare_marginal = function(
    x,
    variable,
    type,
    potential_identifier = FALSE,
    trials = NULL,
    fitting_config = .anon_fitting_config(),
    categorical_config = .anon_categorical_config()
) {

    result = .anon_multivariate_empty_marginal(
        variable = variable,
        type = type
    )

    if (
        isTRUE(potential_identifier) ||
        identical(type, "identifier")
    ) {

        result$status = "identifier_excluded"

        return(result)
    }

    if (identical(type, "nominal")) {

        result$status =
            "conditional_nominal_generation_deferred"

        return(result)
    }

    if (
        type %in% c(
            "binary",
            "ordinal"
        )
    ) {

        return(
            .anon_multivariate_categorical_marginal(
                x = x,
                variable = variable,
                type = type,
                potential_identifier =
                    potential_identifier,
                categorical_config =
                    categorical_config
            )
        )
    }

    if (
        type %in%
            .anon_dependence_numeric_types()
    ) {

        return(
            .anon_multivariate_numeric_marginal(
                x = x,
                variable = variable,
                type = type,
                potential_identifier =
                    potential_identifier,
                trials = trials,
                fitting_config =
                    fitting_config
            )
        )
    }

    result$status = "unsupported_type"

    result
}


#### 4. Marginal Generation ####

###### 4.1. Numerical Inverse Transformation ####

.anon_multivariate_generate_numeric = function(
    probabilities,
    marginal,
    template
) {

    model = marginal$model

    values = tryCatch(

        withCallingHandlers(

            .anon_multivariate_quantile(
                probabilities = probabilities,
                model = model$model,
                parameters = model$parameters
            ),

            warning = function(w) {

                stop(
                    "Inverse marginal transformation failed.",
                    call. = FALSE
                )
            }
        ),

        error = function(e) NULL
    )

    if (
        !.anon_univariate_validate_output(
            values = values,
            n = length(probabilities),
            model = model$model,
            parameters = model$parameters
        )
    ) {

        return(NULL)
    }

    if (
        !.anon_fitting_variable_support(
            x = values,
            type = marginal$type
        )
    ) {

        return(NULL)
    }

    tryCatch(

        withCallingHandlers(

            .anon_univariate_restore(
                values = values,
                template = template,
                type = marginal$type
            ),

            warning = function(w) {

                stop(
                    "Marginal restoration failed.",
                    call. = FALSE
                )
            }
        ),

        error = function(e) NULL
    )
}


###### 4.2. Categorical Inverse Transformation ####

.anon_multivariate_generate_categorical = function(
    probabilities,
    marginal,
    config = .anon_categorical_config()
) {

    category_probabilities =
        .anon_categorical_probabilities(
            fitted = marginal$model,
            method = config$probabilities
        )

    if (is.null(category_probabilities)) {

        return(NULL)
    }

    indices =
        .anon_multivariate_categorical_quantile(
            probabilities = probabilities,
            category_probabilities =
                category_probabilities
        )

    if (is.null(indices)) {

        return(NULL)
    }

    labels = marginal$model$labels[indices]

    .anon_categorical_restore(
        labels = labels,
        fitted = marginal$model
    )
}


###### 4.3. Marginal Generation Dispatch ####

.anon_multivariate_generate_marginal = function(
    probabilities,
    marginal,
    template,
    categorical_config =
        .anon_categorical_config()
) {

    if (identical(marginal$kind, "numerical")) {

        return(
            .anon_multivariate_generate_numeric(
                probabilities = probabilities,
                marginal = marginal,
                template = template
            )
        )
    }

    if (identical(marginal$kind, "categorical")) {

        return(
            .anon_multivariate_generate_categorical(
                probabilities = probabilities,
                marginal = marginal,
                config = categorical_config
            )
        )
    }

    NULL
}


#### 5. Dataset Marginal Preparation ####

.anon_multivariate_prepare_data = function(
    data,
    requested,
    classification,
    trials,
    fitting_config,
    categorical_config
) {

    marginals = lapply(
        names(data),

        function(variable) {

            detail =
                classification$details[[variable]]

            if (!variable %in% requested) {

                result =
                    .anon_multivariate_empty_marginal(
                        variable = variable,
                        type = detail$type
                    )

                result$status = "not_requested"

                return(result)
            }

            variable_trials = NULL

            if (variable %in% names(trials)) {

                variable_trials =
                    trials[[variable]]
            }

            .anon_multivariate_prepare_marginal(
                x = data[[variable]],
                variable = variable,
                type = detail$type,

                potential_identifier =
                    detail$potential_identifier,

                trials = variable_trials,

                fitting_config =
                    fitting_config,

                categorical_config =
                    categorical_config
            )
        }
    )

    names(marginals) = names(data)

    marginals
}


#### 6. Multivariate Copula Model Preparation ####

.anon_multivariate_fit_dependence = function(
    marginals,
    config = .anon_copula_config()
) {

    eligible = Filter(
        function(marginal) {

            isTRUE(marginal$fitted)
        },
        marginals
    )

    if (length(eligible) == 0L) {

        return(NULL)
    }

    encoded = lapply(
        eligible,
        function(marginal) marginal$encoding
    )

    encoded = as.data.frame(
        encoded,
        optional = TRUE
    )

    .anon_fit_copula(
        data = encoded,
        config = config
    )
}


#### 7. Multivariate Generation Summary ####

.anon_multivariate_initial_results = function(
    marginals,
    n
) {

    results = lapply(
        marginals,

        function(marginal) {

            requested_n = if (
                identical(
                    marginal$status,
                    "not_requested"
                )
            ) {

                0L

            } else {

                n
            }

            result =
                .anon_univariate_empty_variable(
                    variable = marginal$variable,
                    type = marginal$type,
                    n = requested_n
                )

            result$status = marginal$status

            if (isTRUE(marginal$fitted)) {

                result$model =
                    marginal$model$model
            }

            result
        }
    )

    results
}


#### 8. Joint Marginal Generation ####

.anon_multivariate_generate_joint = function(
    data,
    marginals,
    copula,
    n,
    categorical_config
) {

    results = .anon_multivariate_initial_results(
        marginals = marginals,
        n = n
    )

    eligible = names(marginals)[
        vapply(
            marginals,
            function(x) isTRUE(x$fitted),
            logical(1)
        )
    ]

    if (length(eligible) == 0L) {

        return(results)
    }

    if (
        is.null(copula) ||
        !isTRUE(copula$fitted)
    ) {

        for (variable in eligible) {

            results[[variable]]$status =
                "dependence_fit_failed"
        }

        return(results)
    }

    generated = .anon_generate_copula(
        fitted = copula,
        n = n
    )

    if (!generated$generated) {

        for (variable in eligible) {

            results[[variable]]$status =
                "joint_generation_failed"
        }

        return(results)
    }

    for (variable in eligible) {

        values = .anon_multivariate_generate_marginal(
            probabilities =
                generated$probabilities[, variable],

            marginal = marginals[[variable]],

            template = data[[variable]],

            categorical_config =
                categorical_config
        )

        if (
            is.null(values) ||
            length(values) != n ||
            anyNA(values)
        ) {

            results[[variable]]$status =
                "inverse_transformation_failed"

            next
        }

        results[[variable]]$values =
            values

        results[[variable]]$n_generated =
            length(values)

        results[[variable]]$class_preserved =
            identical(
                class(values),
                class(data[[variable]])
            )

        results[[variable]]$storage_preserved =
            identical(
                typeof(values),
                typeof(data[[variable]])
            )

        results[[variable]]$status =
            "generated"

        results[[variable]]$generated =
            TRUE
    }

    results
}


#### 9. Main Multivariate Generation Function ####

.anon_generate_multivariate = function(
    data,
    n = nrow(data),
    variables = NULL,
    types = NULL,
    trials = NULL,
    seed = NULL,
    config = .anon_copula_config(),
    fitting_config = .anon_fitting_config(),
    categorical_config = .anon_categorical_config()
) {

    .anon_validate_data(data)

    .anon_univariate_validate_n(n)

    .anon_validate_seed(seed)

    config = do.call(
        .anon_copula_config,
        config
    )

    fitting_config = do.call(
        .anon_fitting_config,
        fitting_config
    )

    categorical_config = do.call(
        .anon_categorical_config,
        categorical_config
    )

    data = as.data.frame(data)

    requested = .anon_univariate_selection(
        data = data,
        variables = variables
    )

    trials = .anon_fitting_trials(
        trials = trials,
        variables = names(data)
    )

    classification = .anon_detect_types(
        data = data,
        types = types
    )

    marginals = .anon_multivariate_prepare_data(
        data = data,
        requested = requested,
        classification = classification,
        trials = trials,
        fitting_config = fitting_config,
        categorical_config = categorical_config
    )

    copula = .anon_multivariate_fit_dependence(
        marginals = marginals,
        config = config
    )

    results = .anon_univariate_with_seed(
        seed = seed,

        fun = function() {

            .anon_multivariate_generate_joint(
                data = data,
                marginals = marginals,
                copula = copula,
                n = n,
                categorical_config =
                    categorical_config
            )
        }
    )

    summary = .anon_univariate_summary(
        results
    )

    .anon_univariate_handle_failures(
        summary = summary,
        config = config
    )

    synthetic = .anon_univariate_assemble(
        results = results,
        n = n
    )

    dependence_modelled =
        !is.null(copula) &&
        isTRUE(copula$fitted) &&
        ncol(synthetic) >= 2L

    structure(

        list(
            status = .anon_univariate_status(
                n_requested = length(requested),
                n_generated = ncol(synthetic)
            ),

            data = synthetic,

            summary = summary,

            counts = list(
                n_original = nrow(data),
                n_requested = n,
                n_generated = nrow(synthetic),
                n_variables_requested = length(requested),
                n_variables_generated = ncol(synthetic),
                n_variables_omitted =
                    length(requested) - ncol(synthetic)
            ),

            copula = copula,

            configuration = list(
                copula = config,
                fitting = fitting_config,
                categorical = categorical_config
            ),

            generation = list(
                method = "gaussian_copula",

                structure = "multivariate",

                dependence_modelled =
                    dependence_modelled,

                dependence_preservation_assessed =
                    FALSE,

                nominal_generation_deferred =
                    TRUE,

                compositional_generation_integrated =
                    FALSE,

                missingness_generated =
                    FALSE,

                constraints_enforced =
                    FALSE,

                seed = seed
            ),

            privacy = list(
                local_only = TRUE,
                potential_identifiers_excluded = TRUE,
                original_columns_copied = FALSE,
                raw_observations_retained = FALSE,
                latent_observations_retained = FALSE,
                differential_privacy = FALSE,
                guaranteed_anonymous = FALSE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_multivariate_generation"
    )
}