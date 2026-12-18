######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Conditional Generation Configuration ####

.anon_conditional_config = function(
    bins = 4L,
    min_stratum = 20L,
    min_cell = 5L,
    max_predictor_levels = 30L,
    min_association = 0.10,
    on_failure = "omit"
) {

    .anon_validate_numeric(
        value = bins,
        argument = "bins",
        minimum = 2,
        maximum = 100,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = min_stratum,
        argument = "min_stratum",
        minimum = 2,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = min_cell,
        argument = "min_cell",
        minimum = 1,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = max_predictor_levels,
        argument = "max_predictor_levels",
        minimum = 2,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = min_association,
        argument = "min_association",
        minimum = 0,
        maximum = 1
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
        bins = bins,
        min_stratum = min_stratum,
        min_cell = min_cell,
        max_predictor_levels = max_predictor_levels,
        min_association = min_association,
        on_failure = on_failure
    )
}


#### 2. Conditional Predictor Preparation ####

###### 2.1. Numerical Predictor Specification ####

.anon_conditional_numeric_predictor = function(
    x,
    config = .anon_conditional_config()
) {

    x = .anon_dependence_numeric(x)

    valid = x[is.finite(x)]

    if (
        length(valid) < config$min_stratum ||
        length(unique(valid)) < 2L
    ) {

        return(NULL)
    }

    probabilities = seq(
        0,
        1,
        length.out = config$bins + 1L
    )

    breaks = stats::quantile(
        valid,
        probs = probabilities,
        names = FALSE,
        type = 7
    )

    breaks = unique(
        breaks[
            breaks > min(valid) &
                breaks < max(valid)
        ]
    )

    if (length(breaks) == 0L) {

        return(NULL)
    }

    list(
        kind = "numerical",
        breaks = sort(breaks),
        n_groups = length(breaks) + 1L
    )
}


###### 2.2. Categorical Predictor Specification ####

.anon_conditional_categorical_predictor = function(
    x,
    type,
    config = .anon_conditional_config()
) {

    prepared = .anon_categorical_extract(
        x = x,
        type = type
    )

    if (is.null(prepared)) {

        return(NULL)
    }

    if (
        length(prepared$labels) >
            config$max_predictor_levels
    ) {

        return(NULL)
    }

    retained =
        prepared$counts >= config$min_stratum

    labels = prepared$labels[retained]

    if (length(labels) < 2L) {

        return(NULL)
    }

    if (length(labels) > config$max_predictor_levels) {

        return(NULL)
    }

    list(
        kind = "categorical",
        labels = labels,
        n_groups = length(labels)
    )
}


###### 2.3. Predictor Preparation Dispatch ####

.anon_conditional_prepare_predictor = function(
    x,
    type,
    config = .anon_conditional_config()
) {

    if (
        type %in%
            .anon_dependence_numeric_types()
    ) {

        return(
            .anon_conditional_numeric_predictor(
                x = x,
                config = config
            )
        )
    }

    if (
        type %in%
            .anon_categorical_supported_types()
    ) {

        return(
            .anon_conditional_categorical_predictor(
                x = x,
                type = type,
                config = config
            )
        )
    }

    NULL
}


#### 3. Conditional Predictor Encoding ####

.anon_conditional_encode = function(
    x,
    specification
) {

    if (is.null(specification)) {

        return(
            rep(
                NA_integer_,
                length(x)
            )
        )
    }

    if (
        identical(
            specification$kind,
            "numerical"
        )
    ) {

        x = .anon_dependence_numeric(x)

        result = rep(
            NA_integer_,
            length(x)
        )

        valid = is.finite(x)

        result[valid] = findInterval(
            x[valid],
            specification$breaks
        ) + 1L

        return(result)
    }

    if (
        identical(
            specification$kind,
            "categorical"
        )
    ) {

        if (is.factor(x)) {

            x = as.character(x)
        }

        return(
            match(
                x,
                specification$labels
            )
        )
    }

    rep(
        NA_integer_,
        length(x)
    )
}


#### 4. Conditional Target Encoding ####

.anon_conditional_target = function(
    x,
    fitted
) {

    if (is.factor(x)) {

        x = as.character(x)
    }

    match(
        x,
        fitted$labels
    )
}


#### 5. Conditional Group Estimation ####

###### 5.1. Conditional Category Counts ####

.anon_conditional_counts = function(
    target,
    groups,
    group,
    k
) {

    selected = !is.na(groups) &
        groups == group &
        !is.na(target)

    tabulate(
        target[selected],
        nbins = k
    )
}


###### 5.2. Conditional Group Eligibility ####

.anon_conditional_group_eligible = function(
    counts,
    config = .anon_conditional_config()
) {

    if (
        sum(counts) < config$min_stratum
    ) {

        return(FALSE)
    }

    positive = counts[counts > 0]

    if (length(positive) == 0L) {

        return(FALSE)
    }

    all(
        positive >= config$min_cell
    )
}


###### 5.3. Conditional Posterior Estimation ####

.anon_conditional_posteriors = function(
    target,
    groups,
    global,
    specification,
    config = .anon_conditional_config()
) {

    posteriors = list()

    covered = 0L

    for (
        group in seq_len(
            specification$n_groups
        )
    ) {

        counts = .anon_conditional_counts(
            target = target,
            groups = groups,
            group = group,
            k = length(global$labels)
        )

        if (
            !.anon_conditional_group_eligible(
                counts,
                config
            )
        ) {

            next
        }

        posteriors[[as.character(group)]] =
            .anon_dirichlet_posterior(
                counts = counts,
                prior = global$prior
            )

        covered = covered + sum(counts)
    }

    denominator = sum(!is.na(target))

    coverage = if (denominator > 0L) {

        covered / denominator

    } else {

        0
    }

    list(
        posteriors = posteriors,
        n_groups = length(posteriors),
        coverage = coverage
    )
}


#### 6. Conditional Predictor Assessment ####

.anon_conditional_assess_predictor = function(
    predictor,
    predictor_type,
    target,
    global,
    config = .anon_conditional_config()
) {

    specification =
        .anon_conditional_prepare_predictor(
            x = predictor,
            type = predictor_type,
            config = config
        )

    if (is.null(specification)) {

        return(NULL)
    }

    groups = .anon_conditional_encode(
        x = predictor,
        specification = specification
    )

    complete = !is.na(groups) &
        !is.na(target)

    if (
        sum(complete) <
            config$min_stratum
    ) {

        return(NULL)
    }

    association =
        .anon_dependence_cramers_v_corrected(
            x = groups[complete],
            y = target[complete],
            min_complete = config$min_stratum,
            max_categories = max(
                config$max_predictor_levels,
                config$bins,
                length(global$labels)
            )
        )

    if (!is.finite(association)) {

        return(NULL)
    }

    conditional = .anon_conditional_posteriors(
        target = target,
        groups = groups,
        global = global,
        specification = specification,
        config = config
    )

    if (conditional$n_groups == 0L) {

        return(NULL)
    }

    score = association *
        conditional$coverage

    if (
        score < config$min_association
    ) {

        return(NULL)
    }

    list(
        specification = specification,
        association = association,
        coverage = conditional$coverage,
        score = score,
        n_groups = conditional$n_groups,
        posteriors = conditional$posteriors
    )
}


#### 7. Conditional Categorical Model Fitting ####

###### 7.1. Empty Conditional Model ####

.anon_conditional_empty_model = function(
    variable,
    type
) {

    list(
        variable = variable,
        type = type,
        status = "not_fitted",
        fitted = FALSE,

        global = NULL,

        predictor = NULL,
        specification = NULL,

        association = NA_real_,
        coverage = NA_real_,
        score = NA_real_,

        n_groups = 0L,
        posteriors = list()
    )
}


###### 7.2. Conditional Model Estimation ####

.anon_fit_conditional = function(
    data,
    variable,
    predictors = NULL,
    types = NULL,
    classification = NULL,
    config = .anon_conditional_config(),
    categorical_config =
        .anon_categorical_config()
) {

    .anon_validate_data(data)

    config = do.call(
        .anon_conditional_config,
        config
    )

    categorical_config = do.call(
        .anon_categorical_config,
        categorical_config
    )

    data = as.data.frame(data)

    .anon_validate_selection(
        selection = variable,
        available = names(data),
        argument = "variable"
    )

    if (length(variable) != 1L) {

        stop(
            "A conditional model requires one target variable.",
            call. = FALSE
        )
    }

    if (is.null(classification)) {

        classification = .anon_detect_types(
            data = data,
            types = types
        )
    }

    detail =
        classification$details[[variable]]

    result = .anon_conditional_empty_model(
        variable = variable,
        type = detail$type
    )

    if (
        isTRUE(detail$potential_identifier) ||
        identical(detail$type, "identifier")
    ) {

        result$status = "identifier_excluded"

        return(result)
    }

    if (
        !identical(detail$type, "nominal")
    ) {

        result$status = "unsupported_target_type"

        return(result)
    }

    global = .anon_fit_categorical(
        x = data[[variable]],
        variable = variable,
        type = detail$type,
        potential_identifier =
            detail$potential_identifier,
        config = categorical_config
    )

    if (!global$fitted) {

        result$status = global$status

        return(result)
    }

    result$global = global

    result$fitted = TRUE

    result$status = "fitted_global"

    if (is.null(predictors)) {

        predictors = setdiff(
            names(data),
            variable
        )

    } else {

        predictors =
            .anon_univariate_selection(
                data = data,
                variables = predictors
            )

        predictors = setdiff(
            predictors,
            variable
        )
    }

    if (
        length(global$labels) < 2L ||
        length(predictors) == 0L
    ) {

        return(result)
    }

    target = .anon_conditional_target(
        x = data[[variable]],
        fitted = global
    )

    best = NULL

    best_variable = NULL

    for (predictor in predictors) {

        predictor_detail =
            classification$details[[predictor]]

        if (
            isTRUE(
                predictor_detail$potential_identifier
            ) ||
            identical(
                predictor_detail$type,
                "identifier"
            )
        ) {

            next
        }

        candidate =
            .anon_conditional_assess_predictor(
                predictor = data[[predictor]],
                predictor_type = predictor_detail$type,
                target = target,
                global = global,
                config = config
            )

        if (is.null(candidate)) {

            next
        }

        if (
            is.null(best) ||
            candidate$score > best$score
        ) {

            best = candidate

            best_variable = predictor
        }
    }

    if (is.null(best)) {

        return(result)
    }

    result$predictor = best_variable

    result$specification =
        best$specification

    result$association =
        best$association

    result$coverage =
        best$coverage

    result$score =
        best$score

    result$n_groups =
        best$n_groups

    result$posteriors =
        best$posteriors

    result$status = "fitted_conditional"

    result
}


#### 8. Conditional Probability Generation ####

.anon_conditional_probabilities = function(
    posterior,
    method = "posterior_draw"
) {

    if (
        identical(
            method,
            "posterior_mean"
        )
    ) {

        return(
            .anon_dirichlet_mean(posterior)
        )
    }

    result = .anon_dirichlet_draw(
        n = 1L,
        alpha = posterior
    )

    if (is.null(result)) {

        return(NULL)
    }

    as.numeric(
        result[1L, ]
    )
}


#### 9. Conditional Synthetic Generation ####

###### 9.1. Empty Conditional Generation Result ####

.anon_conditional_empty_generation = function(
    fitted,
    n
) {

    list(
        variable = fitted$variable,
        predictor = fitted$predictor,
        association = fitted$association,
        coverage = fitted$coverage,
        score = fitted$score,
        status = "not_generated",
        generated = FALSE,
        n_requested = n,
        n_generated = 0L,
        n_conditional = 0L,
        n_fallback = 0L,
        values = NULL
    )
}


###### 9.2. Conditional Category Generation ####

.anon_generate_conditional = function(
    fitted,
    predictor = NULL,
    n,
    seed = NULL,
    categorical_config =
        .anon_categorical_config()
) {

    .anon_univariate_validate_n(n)

    .anon_validate_seed(seed)

    categorical_config = do.call(
        .anon_categorical_config,
        categorical_config
    )

    result = .anon_conditional_empty_generation(
        fitted = fitted,
        n = n
    )

    if (!isTRUE(fitted$fitted)) {

        result$status = fitted$status

        return(result)
    }

    if (
        length(fitted$global$labels) == 1L &&
        !categorical_config$allow_constant
    ) {

        result$status = "single_category_protected"

        return(result)
    }

    if (
        !is.null(predictor) &&
        length(predictor) != n
    ) {

        stop(
            "Synthetic predictor length must equal n.",
            call. = FALSE
        )
    }

    generated = .anon_univariate_with_seed(
        seed = seed,

        fun = function() {

            indices = rep(
                NA_integer_,
                n
            )

            groups = rep(
                NA_integer_,
                n
            )

            if (
                !is.null(predictor) &&
                !is.null(fitted$specification)
            ) {

                groups = .anon_conditional_encode(
                    x = predictor,
                    specification =
                        fitted$specification
                )
            }

            for (
                group in names(
                    fitted$posteriors
                )
            ) {

                selected = which(
                    !is.na(groups) &
                        groups == as.integer(group)
                )

                if (length(selected) == 0L) {

                    next
                }

                probabilities =
                    .anon_conditional_probabilities(
                        posterior =
                            fitted$posteriors[[group]],

                        method =
                            categorical_config$probabilities
                    )

                if (is.null(probabilities)) {

                    next
                }

                indices[selected] = sample.int(
                    n = length(fitted$global$labels),
                    size = length(selected),
                    replace = TRUE,
                    prob = probabilities
                )
            }

            fallback = which(
                is.na(indices)
            )

            n_fallback = length(fallback)

            if (n_fallback > 0L) {

                global_probabilities =
                    .anon_conditional_probabilities(
                        posterior =
                            fitted$global$posterior,

                        method =
                            categorical_config$probabilities
                    )

                if (
                    is.null(global_probabilities)
                ) {

                    return(NULL)
                }

                indices[fallback] = sample.int(
                    n = length(fitted$global$labels),
                    size = n_fallback,
                    replace = TRUE,
                    prob = global_probabilities
                )
            }

            values = .anon_categorical_restore(
                labels =
                    fitted$global$labels[indices],

                fitted = fitted$global
            )

            list(
                values = values,
                n_conditional = n - n_fallback,
                n_fallback = n_fallback
            )
        }
    )

    if (
        is.null(generated) ||
        length(generated$values) != n ||
        anyNA(generated$values)
    ) {

        result$status = "generation_failed"

        return(result)
    }

    result$values =
        generated$values

    result$n_generated =
        length(generated$values)

    result$n_conditional =
        generated$n_conditional

    result$n_fallback =
        generated$n_fallback

    result$status = if (
        result$n_conditional > 0L
    ) {

        "generated_conditional"

    } else {

        "generated_global"
    }

    result$generated = TRUE

    result
}


#### 10. Conditional Generation Summary ####

.anon_conditional_summary = function(results) {

    if (length(results) == 0L) {

        return(
            data.frame(
                variable = character(0),
                predictor = character(0),
                association = numeric(0),
                coverage = numeric(0),
                score = numeric(0),
                status = character(0),
                generated = logical(0),
                n_requested = integer(0),
                n_generated = integer(0),
                n_conditional = integer(0),
                n_fallback = integer(0),
                stringsAsFactors = FALSE
            )
        )
    }

    rows = lapply(
        results,

        function(result) {

            data.frame(
                variable = result$variable,

                predictor = if (
                    is.null(result$predictor)
                ) {

                    NA_character_

                } else {

                    result$predictor
                },

                association = result$association,
                coverage = result$coverage,
                score = result$score,
                status = result$status,
                generated = result$generated,
                n_requested = result$n_requested,
                n_generated = result$n_generated,
                n_conditional = result$n_conditional,
                n_fallback = result$n_fallback,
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