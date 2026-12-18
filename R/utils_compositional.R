######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Compositional Generation Configuration ####

.anon_compositional_config = function(
    min_complete = 10L,
    maxit = 500L,
    tolerance = 1e-8,
    sum_tolerance = 1e-6,
    on_failure = "omit"
) {

    .anon_validate_numeric(
        value = min_complete,
        argument = "min_complete",
        minimum = 2,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = maxit,
        argument = "maxit",
        minimum = 1,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = tolerance,
        argument = "tolerance",
        minimum = .Machine$double.eps,
        maximum = 0.01
    )

    .anon_validate_numeric(
        value = sum_tolerance,
        argument = "sum_tolerance",
        minimum = .Machine$double.eps,
        maximum = 0.01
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
        maxit = maxit,
        tolerance = tolerance,
        sum_tolerance = sum_tolerance,
        on_failure = on_failure
    )
}


#### 2. Composition Specification ####

###### 2.1. Composition Total Validation ####

.anon_compositional_validate_total = function(total) {

    .anon_validate_numeric(
        value = total,
        argument = "total",
        minimum = .Machine$double.eps
    )

    invisible(TRUE)
}


###### 2.2. Composition Group Validation ####

.anon_compositional_validate_groups = function(
    compositions,
    available
) {

    if (!is.list(compositions)) {

        stop(
            "compositions must be a named list.",
            call. = FALSE
        )
    }

    if (length(compositions) == 0L) {

        return(list())
    }

    if (
        is.null(names(compositions)) ||
        anyNA(names(compositions)) ||
        any(names(compositions) == "") ||
        anyDuplicated(names(compositions))
    ) {

        stop(
            "Composition groups must have unique names.",
            call. = FALSE
        )
    }

    for (group in compositions) {

        if (
            !is.character(group) ||
            length(group) < 2L ||
            anyNA(group) ||
            anyDuplicated(group) ||
            !all(group %in% available)
        ) {

            stop(
                paste0(
                    "Each composition must contain at least ",
                    "two distinct existing variables."
                ),
                call. = FALSE
            )
        }
    }

    variables = unlist(
        compositions,
        use.names = FALSE
    )

    if (anyDuplicated(variables)) {

        stop(
            "Composition groups must not overlap.",
            call. = FALSE
        )
    }

    compositions
}


###### 2.3. Composition Total Preparation ####

.anon_compositional_totals = function(
    totals,
    groups
) {

    if (length(groups) == 0L) {

        return(
            stats::setNames(
                numeric(0),
                character(0)
            )
        )
    }

    if (
        is.numeric(totals) &&
        length(totals) == 1L &&
        is.null(names(totals))
    ) {

        .anon_compositional_validate_total(totals)

        return(
            stats::setNames(
                rep(
                    totals,
                    length(groups)
                ),
                groups
            )
        )
    }

    if (
        !is.numeric(totals) ||
        is.null(names(totals)) ||
        anyNA(names(totals)) ||
        anyDuplicated(names(totals)) ||
        !setequal(
            names(totals),
            groups
        )
    ) {

        stop(
            paste0(
                "totals must be a positive scalar or ",
                "a named vector matching the composition groups."
            ),
            call. = FALSE
        )
    }

    for (total in totals) {

        .anon_compositional_validate_total(total)
    }

    totals[groups]
}


#### 3. Compositional Data Preparation ####

###### 3.1. Numerical Composition Validation ####

.anon_compositional_numeric = function(data) {

    all(
        vapply(
            data,

            function(x) {

                is.numeric(x) &&
                    is.null(dim(x)) &&
                    !inherits(x, "Date") &&
                    !inherits(x, "POSIXt") &&
                    !inherits(x, "difftime")
            },

            logical(1)
        )
    )
}


###### 3.2. Composition Preparation ####

.anon_compositional_prepare = function(
    x,
    total = 1,
    config = .anon_compositional_config()
) {

    .anon_compositional_validate_total(total)

    if (
        !is.matrix(x) ||
        !is.numeric(x) ||
        ncol(x) < 2L
    ) {

        return(
            list(
                status = "invalid_composition",
                values = NULL,
                n_total = nrow(x),
                n_used = 0L,
                n_incomplete = NA_integer_
            )
        )
    }

    n_total = nrow(x)

    complete = rowSums(
        !is.finite(x)
    ) == 0L

    x = x[
        complete,
        ,
        drop = FALSE
    ]

    result = list(
        status = "not_prepared",
        values = NULL,
        n_total = n_total,
        n_used = nrow(x),
        n_incomplete = sum(!complete)
    )

    if (
        nrow(x) < config$min_complete
    ) {

        result$status = "insufficient_observations"

        return(result)
    }

    # Transform percentages or other positive
    # composition totals to proportions.

    x = x / total

    if (
        any(!is.finite(x)) ||
        any(x < 0) ||
        any(x > 1)
    ) {

        result$status = "invalid_composition_support"

        return(result)
    }

    if (
        any(
            abs(
                rowSums(x) - 1
            ) > config$sum_tolerance
        )
    ) {

        result$status = "invalid_composition_total"

        return(result)
    }

    # An ordinary Dirichlet distribution is defined
    # on the interior of the simplex.

    if (
        any(x == 0) ||
        any(x == 1)
    ) {

        result$status = "boundary_not_supported"

        return(result)
    }

    # Correct only negligible numerical differences
    # that are already within the specified tolerance.

    x = sweep(
        x,
        1L,
        rowSums(x),
        "/"
    )

    if (
        any(
            x <= 0 |
                x >= 1
        )
    ) {

        result$status = "boundary_not_supported"

        return(result)
    }

    constant = all(
        vapply(
            seq_len(ncol(x)),

            function(j) {

                length(
                    unique(x[, j])
                ) == 1L
            },

            logical(1)
        )
    )

    if (constant) {

        result$status = "constant_composition"

        return(result)
    }

    result$status = "prepared"

    result$values = x

    result
}


#### 4. Dirichlet Maximum Likelihood Estimation ####

###### 4.1. Dirichlet Log-Likelihood ####

.anon_compositional_loglik = function(
    alpha,
    n,
    sum_log
) {

    if (
        any(!is.finite(alpha)) ||
        any(alpha <= 0) ||
        !is.finite(sum(alpha))
    ) {

        return(-Inf)
    }

    n * (
        lgamma(sum(alpha)) -
            sum(lgamma(alpha))
    ) +
        sum(
            (alpha - 1) * sum_log
        )
}


###### 4.2. Dirichlet Score Function ####

.anon_compositional_score = function(
    alpha,
    n,
    sum_log
) {

    n * (
        digamma(sum(alpha)) -
            digamma(alpha)
    ) +
        sum_log
}


###### 4.3. Initial Concentration Parameters ####

.anon_compositional_initial = function(x) {

    means = colMeans(x)

    variances = apply(
        x,
        2L,
        stats::var
    )

    concentration = (
        means *
            (1 - means) /
            variances
    ) - 1

    valid = is.finite(concentration) &
        concentration > 0

    concentration = if (any(valid)) {

        stats::median(
            concentration[valid]
        )

    } else {

        10
    }

    concentration = max(
        0.01,
        min(1e5, concentration)
    )

    alpha = means * concentration

    pmax(
        1e-4,
        pmin(1e5, alpha)
    )
}


###### 4.4. Numerical Dirichlet Estimation ####

.anon_compositional_estimate = function(
    x,
    config = .anon_compositional_config()
) {

    n = nrow(x)

    k = ncol(x)

    sum_log = colSums(
        log(x)
    )

    initial = log(
        .anon_compositional_initial(x)
    )

    lower = rep(
        log(1e-6),
        k
    )

    upper = rep(
        log(1e6),
        k
    )

    objective = function(theta) {

        -.anon_compositional_loglik(
            alpha = exp(theta),
            n = n,
            sum_log = sum_log
        )
    }

    gradient = function(theta) {

        alpha = exp(theta)

        -alpha *
            .anon_compositional_score(
                alpha = alpha,
                n = n,
                sum_log = sum_log
            )
    }

    fit = tryCatch(

        stats::optim(
            par = initial,
            fn = objective,
            gr = gradient,
            method = "L-BFGS-B",
            lower = lower,
            upper = upper,

            control = list(
                maxit = config$maxit,
                factr = config$tolerance /
                    .Machine$double.eps
            )
        ),

        error = function(e) NULL
    )

    if (is.null(fit)) {

        return(
            list(
                status = "optimization_failed",
                alpha = NULL,
                loglik = NA_real_,
                convergence = NA_integer_
            )
        )
    }

    if (
        fit$convergence != 0L ||
        !is.finite(fit$value)
    ) {

        return(
            list(
                status = "optimization_failed",
                alpha = NULL,
                loglik = NA_real_,
                convergence = fit$convergence
            )
        )
    }

    if (
        any(abs(fit$par - lower) < 1e-4) ||
        any(abs(fit$par - upper) < 1e-4)
    ) {

        return(
            list(
                status = "boundary_solution",
                alpha = NULL,
                loglik = NA_real_,
                convergence = fit$convergence
            )
        )
    }

    alpha = exp(fit$par)

    if (
        any(!is.finite(alpha)) ||
        any(alpha <= 0)
    ) {

        return(
            list(
                status = "invalid_parameters",
                alpha = NULL,
                loglik = NA_real_,
                convergence = fit$convergence
            )
        )
    }

    list(
        status = "fitted",
        alpha = alpha,
        loglik = -fit$value,
        convergence = fit$convergence
    )
}


#### 5. Composition Model Fitting ####

###### 5.1. Empty Composition Model ####

.anon_compositional_empty_model = function(
    group,
    variables,
    total,
    n
) {

    list(
        group = group,
        variables = variables,
        total = total,
        model = "dirichlet",
        status = "not_fitted",
        fitted = FALSE,

        n_total = n,
        n_used = NA_integer_,
        n_incomplete = NA_integer_,

        alpha = NULL,
        concentration = NA_real_,
        expected_shares = NULL,
        variance = NULL,
        covariance = NULL,

        loglik = NA_real_,
        convergence = NA_integer_
    )
}


###### 5.2. Individual Composition Fitting ####

.anon_fit_composition = function(
    data,
    variables,
    group = "composition",
    total = 1,
    types = NULL,
    classification = NULL,
    config = .anon_compositional_config()
) {

    .anon_validate_data(data)

    .anon_compositional_validate_total(total)

    config = do.call(
        .anon_compositional_config,
        config
    )

    data = as.data.frame(data)

    specification = list(variables)

    names(specification) = group

    .anon_compositional_validate_groups(
        compositions = specification,
        available = names(data)
    )

    result = .anon_compositional_empty_model(
        group = group,
        variables = variables,
        total = total,
        n = nrow(data)
    )

    if (is.null(classification)) {

        classification = .anon_detect_types(
            data = data,
            types = types
        )
    }

    protected = vapply(
        variables,

        function(variable) {

            detail =
                classification$details[[variable]]

            isTRUE(detail$potential_identifier) ||
                identical(
                    detail$type,
                    "identifier"
                )
        },

        logical(1)
    )

    if (any(protected)) {

        result$status = "identifier_excluded"

        return(result)
    }

    selected = data[
        ,
        variables,
        drop = FALSE
    ]

    if (
        !.anon_compositional_numeric(selected)
    ) {

        result$status = "non_numeric_composition"

        return(result)
    }

    prepared = .anon_compositional_prepare(
        x = as.matrix(selected),
        total = total,
        config = config
    )

    result$n_used = prepared$n_used

    result$n_incomplete =
        prepared$n_incomplete

    if (prepared$status != "prepared") {

        result$status = prepared$status

        return(result)
    }

    fit = .anon_compositional_estimate(
        x = prepared$values,
        config = config
    )

    result$convergence = fit$convergence

    if (fit$status != "fitted") {

        result$status = fit$status

        return(result)
    }

    alpha = stats::setNames(
        fit$alpha,
        variables
    )

    result$alpha = alpha

    result$concentration = sum(alpha)

    result$expected_shares =
        .anon_dirichlet_mean(alpha) *
            total

    result$variance =
        .anon_dirichlet_variance(alpha) *
            total^2

    result$covariance =
        .anon_dirichlet_covariance(alpha) *
            total^2

    dimnames(result$covariance) = list(
        variables,
        variables
    )

    result$loglik = fit$loglik

    result$status = "fitted"

    result$fitted = TRUE

    result
}


#### 6. Composition Generation ####

###### 6.1. Empty Composition Generation Result ####

.anon_compositional_empty_generation = function(
    fitted,
    n
) {

    list(
        group = fitted$group,
        variables = fitted$variables,
        total = fitted$total,
        status = "not_generated",
        generated = FALSE,
        n_requested = n,
        n_generated = 0L,
        maximum_sum_error = NA_real_,
        data = NULL
    )
}


###### 6.2. Composition Generation ####

.anon_generate_composition = function(
    fitted,
    n,
    seed = NULL,
    config = .anon_compositional_config()
) {

    .anon_univariate_validate_n(n)

    config = do.call(
        .anon_compositional_config,
        config
    )

    result = .anon_compositional_empty_generation(
        fitted = fitted,
        n = n
    )

    if (!isTRUE(fitted$fitted)) {

        result$status = fitted$status

        return(result)
    }

    values = .anon_dirichlet_draw(
        n = n,
        alpha = fitted$alpha,
        seed = seed
    )

    if (is.null(values)) {

        result$status = "generation_failed"

        return(result)
    }

    values = values * fitted$total

    maximum_error = max(
        abs(
            rowSums(values) /
                fitted$total - 1
        )
    )

    if (
        any(!is.finite(values)) ||
        any(values <= 0) ||
        any(values >= fitted$total) ||
        maximum_error > config$sum_tolerance
    ) {

        result$status = "invalid_generated_composition"

        return(result)
    }

    colnames(values) = fitted$variables

    result$data = as.data.frame(values)

    result$n_generated = nrow(values)

    result$maximum_sum_error =
        maximum_error * fitted$total

    result$status = "generated"

    result$generated = TRUE

    result
}


#### 7. Compositional Generation Summary ####

.anon_compositional_summary = function(results) {

    if (length(results) == 0L) {

        return(

            data.frame(
                group = character(0),
                variables = character(0),
                total = numeric(0),
                status = character(0),
                generated = logical(0),
                n_requested = integer(0),
                n_generated = integer(0),
                maximum_sum_error = numeric(0),
                stringsAsFactors = FALSE
            )
        )
    }

    rows = lapply(
        results,

        function(result) {

            data.frame(
                group = result$group,
                variables = paste(
                    result$variables,
                    collapse = ", "
                ),
                total = result$total,
                status = result$status,
                generated = result$generated,
                n_requested = result$n_requested,
                n_generated = result$n_generated,
                maximum_sum_error =
                    result$maximum_sum_error,
                stringsAsFactors = FALSE
            )
        }
    )

    result = do.call(
        rbind,
        rows
    )

    rownames(result) = NULL

    result
}


#### 8. Dataset-Level Compositional Generation ####

.anon_generate_compositional = function(
    data,
    compositions,
    n = nrow(data),
    totals = 1,
    types = NULL,
    seed = NULL,
    config = .anon_compositional_config()
) {

    .anon_validate_data(data)

    .anon_univariate_validate_n(n)

    .anon_validate_seed(seed)

    config = do.call(
        .anon_compositional_config,
        config
    )

    data = as.data.frame(data)

    compositions = .anon_compositional_validate_groups(
        compositions = compositions,
        available = names(data)
    )

    totals = .anon_compositional_totals(
        totals = totals,
        groups = names(compositions)
    )

    classification = .anon_detect_types(
        data = data,
        types = types
    )

    results = .anon_univariate_with_seed(
        seed = seed,

        fun = function() {

            lapply(
                names(compositions),

                function(group) {

                    fitted = .anon_fit_composition(
                        data = data,
                        variables = compositions[[group]],
                        group = group,
                        total = totals[[group]],
                        classification = classification,
                        config = config
                    )

                    .anon_generate_composition(
                        fitted = fitted,
                        n = n,
                        seed = NULL,
                        config = config
                    )
                }
            )
        }
    )

    names(results) = names(compositions)

    summary = .anon_compositional_summary(
        results
    )

    failed = summary$group[
        !summary$generated
    ]

    if (
        length(failed) > 0L &&
        config$on_failure == "error"
    ) {

        stop(
            paste0(
                "Compositional generation failed for: ",
                paste(
                    failed,
                    collapse = ", "
                ),
                "."
            ),
            call. = FALSE
        )
    }

    successful = Filter(
        function(x) isTRUE(x$generated),
        results
    )

    synthetic = data.frame()

    if (length(successful) > 0L) {

        synthetic = do.call(
            cbind,
            lapply(
                unname(successful),
                function(x) x$data
            )
        )

        synthetic = synthetic[
            ,
            names(data)[
                names(data) %in% names(synthetic)
            ],
            drop = FALSE
        ]

        rownames(synthetic) = NULL
    }

    structure(

        list(
            status = .anon_univariate_status(
                n_requested = length(compositions),
                n_generated = length(successful)
            ),

            data = synthetic,

            summary = summary,

            counts = list(
                n_requested = n,
                n_generated = nrow(synthetic),
                n_groups_requested =
                    length(compositions),
                n_groups_generated =
                    length(successful)
            ),

            configuration = config,

            privacy = list(
                local_only = TRUE,
                potential_identifiers_excluded = TRUE,
                empirical_resampling_used = FALSE,
                differential_privacy = FALSE,
                guaranteed_anonymous = FALSE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_compositional_generation"
    )
}


#### 9. Unified Independent Generation ####

###### 9.1. Generation Component Selection ####

.anon_independent_components = function(
    requested,
    classification,
    compositions
) {

    composition_variables = character(0)

    active_compositions = list()

    for (group in names(compositions)) {

        variables = compositions[[group]]

        selected = variables %in% requested

        if (
            any(selected) &&
            !all(selected)
        ) {

            stop(
                paste0(
                    "All variables in composition '",
                    group,
                    "' must be selected together."
                ),
                call. = FALSE
            )
        }

        if (all(selected)) {

            active_compositions[[group]] = variables

            composition_variables = c(
                composition_variables,
                variables
            )
        }
    }

    remaining = setdiff(
        requested,
        composition_variables
    )

    categorical = remaining[
        vapply(
            remaining,

            function(variable) {

                classification$details[[variable]]$type %in%
                    .anon_categorical_supported_types()
            },

            logical(1)
        )
    ]

    list(
        numerical = setdiff(
            remaining,
            categorical
        ),

        categorical = categorical,

        compositions = active_compositions
    )
}


###### 9.2. Unified Generation Function ####

.anon_generate_independent = function(
    data,
    n = nrow(data),
    variables = NULL,
    types = NULL,
    trials = NULL,
    compositions = list(),
    totals = 1,
    seed = NULL,
    univariate_config = .anon_univariate_config(),
    fitting_config = .anon_fitting_config(),
    categorical_config = .anon_categorical_config(),
    compositional_config = .anon_compositional_config()
) {

    .anon_validate_data(data)

    .anon_univariate_validate_n(n)

    .anon_validate_seed(seed)

    data = as.data.frame(data)

    requested = .anon_univariate_selection(
        data = data,
        variables = variables
    )

    compositions = .anon_compositional_validate_groups(
        compositions = compositions,
        available = names(data)
    )

    totals = .anon_compositional_totals(
        totals = totals,
        groups = names(compositions)
    )

    classification = .anon_detect_types(
        data = data,
        types = types
    )

    components = .anon_independent_components(
        requested = requested,
        classification = classification,
        compositions = compositions
    )

    generated = .anon_univariate_with_seed(
        seed = seed,

        fun = function() {

            list(

                numerical = .anon_generate_univariate(
                    data = data,
                    n = n,
                    variables = components$numerical,
                    types = types,
                    trials = trials,
                    seed = NULL,
                    config = univariate_config,
                    fitting_config = fitting_config
                ),

                categorical = .anon_generate_categorical(
                    data = data,
                    n = n,
                    variables = components$categorical,
                    types = types,
                    seed = NULL,
                    config = categorical_config
                ),

                compositional = .anon_generate_compositional(
                    data = data,
                    compositions = components$compositions,
                    n = n,
                    totals = totals[
                        names(components$compositions)
                    ],
                    types = types,
                    seed = NULL,
                    config = compositional_config
                )
            )
        }
    )

    synthetic = data.frame(
        row.names = seq_len(n)
    )

    for (component in generated) {

        for (variable in names(component$data)) {

            synthetic[[variable]] =
                component$data[[variable]]
        }
    }

    if (ncol(synthetic) > 0L) {

        synthetic = synthetic[
            ,
            names(data)[
                names(data) %in% names(synthetic)
            ],
            drop = FALSE
        ]

    } else {

        synthetic = data.frame()
    }

    omitted = setdiff(
        requested,
        names(synthetic)
    )

    structure(

        list(
            status = .anon_univariate_status(
                n_requested = length(requested),
                n_generated = ncol(synthetic)
            ),

            data = synthetic,

            components = list(
                numerical =
                    generated$numerical$summary,

                categorical =
                    generated$categorical$summary,

                compositional =
                    generated$compositional$summary
            ),

            omitted = omitted,

            counts = list(
                n_requested = n,
                n_generated = nrow(synthetic),
                n_variables_requested = length(requested),
                n_variables_generated = ncol(synthetic),
                n_variables_omitted = length(omitted)
            ),

            generation = list(
                structure =
                    "independent_with_compositional_groups",
                dependence_preserved = FALSE,
                compositional_constraints_enforced =
                    generated$compositional$counts$
                        n_groups_generated > 0L,
                missingness_generated = FALSE,
                seed = seed
            ),

            privacy = list(
                local_only = TRUE,
                potential_identifiers_excluded = TRUE,
                original_columns_copied = FALSE,
                differential_privacy = FALSE,
                guaranteed_anonymous = FALSE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_independent_generation"
    )
}