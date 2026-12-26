######################################### AnonymiseR #########################################
##############################################################################################

#### 1. Missingness Generation Configuration ####

.anon_missing_generation_config = function(
    min_pattern_count = 5L,
    max_patterns = 1000L,
    infinite_as_missing = FALSE
) {

    .anon_validate_numeric(
        value = min_pattern_count,
        argument = "min_pattern_count",
        minimum = 1,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = max_patterns,
        argument = "max_patterns",
        minimum = 1,
        integer = TRUE
    )

    .anon_validate_logical(
        value = infinite_as_missing,
        argument = "infinite_as_missing"
    )

    list(
        min_pattern_count = as.integer(min_pattern_count),
        max_patterns = as.integer(max_patterns),
        infinite_as_missing = infinite_as_missing
    )
}

#### 2. Supported Missingness Generation Methods ####

.anon_missing_generation_methods = function() {

    c(
        "none",
        "independent",
        "joint"
    )
}

#### 3. Missingness Generation Input Validation ####

###### 3.1. Method Validation ####

.anon_missing_generation_validate_method = function(
    method
) {

    .anon_validate_choice(
        value = method,
        choices = .anon_missing_generation_methods(),
        argument = "method"
    )

    invisible(TRUE)
}

###### 3.2. Variable Selection ####

.anon_missing_generation_selection = function(
    original,
    synthetic,
    variables = NULL
) {

    .anon_validate_data(original)

    .anon_validate_data(synthetic)

    if (is.null(variables)) {

        return(
            intersect(
                names(original),
                names(synthetic)
            )
        )
    }

    variables = .anon_univariate_selection(
        data = original,
        variables = variables
    )

    unavailable = setdiff(
        variables,
        names(synthetic)
    )

    if (length(unavailable) > 0L) {

        stop(
            paste0(
                "Missingness generation variables are absent ",
                "from synthetic data: ",
                paste(unavailable, collapse = ", "),
                "."
            ),
            call. = FALSE
        )
    }

    variables
}

#### 4. Missingness Representation ####

###### 4.1. Individual Missingness Indicators ####

.anon_missing_generation_indicator = function(
    x,
    infinite_as_missing = FALSE
) {

    if (
        !is.atomic(x) ||
        !is.null(dim(x))
    ) {

        stop(
            "Missingness generation requires vector-valued variables.",
            call. = FALSE
        )
    }

    missing = is.na(x)

    if (
        infinite_as_missing &&
        is.numeric(x)
    ) {

        missing = missing | is.infinite(x)
    }

    unname(missing)
}

###### 4.2. Missingness Matrix ####

.anon_missing_generation_matrix = function(
    data,
    variables = NULL,
    config = .anon_missing_generation_config()
) {

    .anon_validate_data(data)

    variables = .anon_univariate_selection(
        data = data,
        variables = variables
    )

    result = matrix(
        FALSE,
        nrow = nrow(data),
        ncol = length(variables),
        dimnames = list(
            NULL,
            variables
        )
    )

    for (variable in variables) {

        result[, variable] =
            .anon_missing_generation_indicator(
                x = data[[variable]],

                infinite_as_missing =
                    config$infinite_as_missing
            )
    }

    result
}

###### 4.3. Marginal Missingness Probabilities ####

.anon_missing_generation_probabilities = function(
    missingness
) {

    if (ncol(missingness) == 0L) {

        return(
            stats::setNames(
                numeric(0),
                character(0)
            )
        )
    }

    colMeans(missingness)
}

#### 5. Independent Missingness Model ####

.anon_fit_independent_missingness = function(
    missingness
) {

    probabilities =
        .anon_missing_generation_probabilities(
            missingness
        )

    structure(

        list(
            method = "independent",

            variables =
                colnames(missingness),

            probabilities =
                probabilities,

            n_fitted =
                nrow(missingness),

            fitted = TRUE
        ),

        class = "anonymiser_independent_missingness"
    )
}

#### 6. Joint Missingness Model ####

###### 6.1. Missingness Pattern Encoding ####

.anon_missing_generation_encode_patterns = function(
    missingness
) {

    if (ncol(missingness) == 0L) {

        return(character(0))
    }

    apply(
        missingness,
        MARGIN = 1,

        FUN = function(x) {

            paste0(
                as.integer(x),
                collapse = ""
            )
        }
    )
}

###### 6.2. Missingness Pattern Decoding ####

.anon_missing_generation_decode_patterns = function(
    patterns,
    variables
) {

    if (length(patterns) == 0L) {

        return(
            matrix(
                FALSE,
                nrow = 0L,
                ncol = length(variables),

                dimnames = list(
                    NULL,
                    variables
                )
            )
        )
    }

    valid = vapply(
        patterns,

        function(pattern) {

            nchar(pattern) == length(variables) &&
                grepl(
                    "^[01]+$",
                    pattern
                )
        },

        logical(1)
    )

    if (!all(valid)) {

        stop(
            "Invalid missingness pattern encoding.",
            call. = FALSE
        )
    }

    decoded = lapply(

        strsplit(
            patterns,
            split = "",
            fixed = TRUE
        ),

        function(x) {

            x == "1"
        }
    )

    result = do.call(
        rbind,
        decoded
    )

    dimnames(result) = list(
        NULL,
        variables
    )

    result
}

###### 6.3. Missingness Pattern Frequencies ####

.anon_missing_generation_pattern_counts = function(
    missingness
) {

    patterns =
        .anon_missing_generation_encode_patterns(
            missingness
        )

    table(patterns)
}

###### 6.4. Joint Model Fitting ####

.anon_fit_joint_missingness = function(
    missingness,
    config = .anon_missing_generation_config()
) {

    variables =
        colnames(missingness)

    probabilities =
        .anon_missing_generation_probabilities(
            missingness
        )

    counts =
        .anon_missing_generation_pattern_counts(
            missingness
        )

    n_patterns =
        length(counts)

    eligible = counts[
        counts >= config$min_pattern_count
    ]

    n_eligible =
        length(eligible)

    n_suppressed =
        n_patterns - n_eligible

    n_suppressed_observations =
        sum(
            counts[
                counts < config$min_pattern_count
            ]
        )

    reason = NULL

    if (n_patterns == 0L) {

        reason = "no_patterns"

    } else if (
        n_patterns > config$max_patterns
    ) {

        reason = "too_many_patterns"

    } else if (n_eligible == 0L) {

        reason = "no_eligible_patterns"
    }

    fitted = is.null(reason)

    patterns =
        .anon_missing_generation_decode_patterns(
            patterns = if (fitted) {
                names(eligible)
            } else {
                character(0)
            },

            variables = variables
        )

    pattern_probabilities = if (fitted) {

        as.numeric(eligible) /
            sum(eligible)

    } else {

        numeric(0)
    }

    structure(

        list(
            method = "joint",

            variables = variables,

            probabilities =
                probabilities,

            patterns =
                patterns,

            pattern_probabilities =
                pattern_probabilities,

            n_fitted =
                nrow(missingness),

            n_patterns =
                n_patterns,

            n_eligible_patterns =
                n_eligible,

            n_suppressed_patterns =
                n_suppressed,

            n_suppressed_observations =
                as.integer(
                    n_suppressed_observations
                ),

            fitted = fitted,

            fallback_reason =
                reason
        ),

        class = "anonymiser_joint_missingness"
    )
}

#### 7. Complete Missingness Model Fitting ####

.anon_fit_missing_generation = function(
    data,
    variables = NULL,
    method = "independent",
    config = .anon_missing_generation_config()
) {

    .anon_validate_data(data)

    .anon_missing_generation_validate_method(
        method
    )

    config = do.call(
        .anon_missing_generation_config,
        config
    )

    variables =
        .anon_univariate_selection(
            data = data,
            variables = variables
        )

    missingness =
        .anon_missing_generation_matrix(
            data = data,
            variables = variables,
            config = config
        )

    probabilities =
        .anon_missing_generation_probabilities(
            missingness
        )

    independent = NULL

    joint = NULL

    fallback_reason = NULL

    effective_method = method

    if (
        method == "none" ||
        length(variables) == 0L
    ) {

        effective_method = "none"

    } else {

        independent =
            .anon_fit_independent_missingness(
                missingness
            )

        if (method == "joint") {

            joint =
                .anon_fit_joint_missingness(
                    missingness = missingness,
                    config = config
                )

            if (!joint$fitted) {

                effective_method = "independent"

                fallback_reason =
                    joint$fallback_reason
            }
        }
    }

    structure(

        list(
            method_requested =
                method,

            method_used =
                effective_method,

            variables =
                variables,

            probabilities =
                probabilities,

            n_fitted =
                nrow(data),

            independent =
                independent,

            joint =
                joint,

            fallback =
                !is.null(fallback_reason),

            fallback_reason =
                fallback_reason,

            configuration =
                config,

            privacy = list(
                local_only = TRUE,
                mechanism_identified = FALSE,
                differential_privacy = FALSE,
                guaranteed_anonymous = FALSE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_missing_generation_model"
    )
}

#### 8. Synthetic Missingness Mask Generation ####

###### 8.1. Empty Synthetic Missingness Mask ####

.anon_missing_generation_empty_mask = function(
    n,
    variables
) {

    matrix(
        FALSE,

        nrow = n,

        ncol =
            length(variables),

        dimnames = list(
            NULL,
            variables
        )
    )
}

###### 8.2. Independent Missingness Generation ####

.anon_generate_independent_missingness = function(
    model,
    n
) {

    .anon_univariate_validate_n(n)

    result =
        .anon_missing_generation_empty_mask(
            n = n,
            variables = model$variables
        )

    for (variable in model$variables) {

        probability =
            model$probabilities[[variable]]

        if (probability == 0) {

            result[, variable] = FALSE

        } else if (probability == 1) {

            result[, variable] = TRUE

        } else {

            result[, variable] =
                stats::rbinom(
                    n = n,
                    size = 1,
                    prob = probability
                ) == 1L
        }
    }

    result
}

###### 8.3. Joint Missingness Generation ####

.anon_generate_joint_missingness = function(
    model,
    n
) {

    .anon_univariate_validate_n(n)

    if (!isTRUE(model$fitted)) {

        stop(
            "The joint missingness model was not fitted.",
            call. = FALSE
        )
    }

    selected = sample.int(
        n = nrow(model$patterns),
        size = n,
        replace = TRUE,

        prob =
            model$pattern_probabilities
    )

    result = model$patterns[
        selected,
        ,
        drop = FALSE
    ]

    rownames(result) = NULL

    result
}

###### 8.4. Complete Missingness Mask Generation ####

.anon_generate_missing_mask = function(
    model,
    n,
    seed = NULL
) {

    if (
        !inherits(
            model,
            "anonymiser_missing_generation_model"
        )
    ) {

        stop(
            "Invalid missingness generation model.",
            call. = FALSE
        )
    }

    .anon_univariate_validate_n(n)

    .anon_validate_seed(seed)

    .anon_univariate_with_seed(

        seed = seed,

        fun = function() {

            switch(

                model$method_used,

                none =
                    .anon_missing_generation_empty_mask(
                        n = n,
                        variables = model$variables
                    ),

                independent =
                    .anon_generate_independent_missingness(
                        model = model$independent,
                        n = n
                    ),

                joint =
                    .anon_generate_joint_missingness(
                        model = model$joint,
                        n = n
                    ),

                stop(
                    "Unsupported missingness generation method.",
                    call. = FALSE
                )
            )
        }
    )
}

#### 9. Missingness Application ####

###### 9.1. Missingness Mask Validation ####

.anon_missing_generation_validate_mask = function(
    data,
    mask
) {

    .anon_validate_data(data)

    if (
        !is.matrix(mask) ||
        !is.logical(mask)
    ) {

        stop(
            "The missingness mask must be a logical matrix.",
            call. = FALSE
        )
    }

    if (nrow(data) != nrow(mask)) {

        stop(
            "The missingness mask has an incorrect number of rows.",
            call. = FALSE
        )
    }

    if (anyNA(mask)) {

        stop(
            "The missingness mask cannot contain missing values.",
            call. = FALSE
        )
    }

    variables =
        colnames(mask)

    if (ncol(mask) > 0L) {

        if (
            is.null(variables) ||
            anyNA(variables) ||
            anyDuplicated(variables) > 0L
        ) {

            stop(
                "The missingness mask requires unique column names.",
                call. = FALSE
            )
        }

        if (
            !all(variables %in% names(data))
        ) {

            stop(
                "The missingness mask references unknown variables.",
                call. = FALSE
            )
        }
    }

    invisible(TRUE)
}

###### 9.2. Class-Preserving Missingness Application ####

.anon_apply_missing_mask = function(
    data,
    mask
) {

    .anon_missing_generation_validate_mask(
        data = data,
        mask = mask
    )

    result = data

    for (variable in colnames(mask)) {

        selected =
            mask[, variable]

        if (any(selected)) {

            x = result[[variable]]

            x[selected] = NA

            result[[variable]] = x
        }
    }

    result
}

#### 10. Missingness Generation Diagnostics ####

###### 10.1. Empty Diagnostic Table ####

.anon_missing_generation_empty_diagnostics = function() {

    data.frame(
        variable = character(0),
        original_missing_rate = numeric(0),
        preexisting_missing_rate = numeric(0),
        generated_mask_rate = numeric(0),
        synthetic_missing_rate = numeric(0),
        missing_rate_difference = numeric(0),
        absolute_difference = numeric(0),
        n_preexisting = integer(0),
        n_new_missing = integer(0),
        n_final_missing = integer(0),
        class_preserved = logical(0),
        storage_preserved = logical(0),
        stringsAsFactors = FALSE
    )
}

###### 10.2. Missingness Diagnostic Calculation ####

.anon_missing_generation_diagnostics = function(
    original,
    before,
    after,
    mask,
    variables,
    config = .anon_missing_generation_config()
) {

    if (length(variables) == 0L) {

        return(
            .anon_missing_generation_empty_diagnostics()
        )
    }

    results = lapply(

        variables,

        function(variable) {

            original_missing =
                .anon_missing_generation_indicator(
                    x = original[[variable]],

                    infinite_as_missing =
                        config$infinite_as_missing
                )

            before_missing =
                .anon_missing_generation_indicator(
                    x = before[[variable]],

                    infinite_as_missing =
                        config$infinite_as_missing
                )

            after_missing =
                .anon_missing_generation_indicator(
                    x = after[[variable]],

                    infinite_as_missing =
                        config$infinite_as_missing
                )

            original_rate =
                mean(original_missing)

            final_rate =
                mean(after_missing)

            difference =
                final_rate - original_rate

            data.frame(

                variable =
                    variable,

                original_missing_rate =
                    original_rate,

                preexisting_missing_rate =
                    mean(before_missing),

                generated_mask_rate =
                    mean(mask[, variable]),

                synthetic_missing_rate =
                    final_rate,

                missing_rate_difference =
                    difference,

                absolute_difference =
                    abs(difference),

                n_preexisting =
                    sum(before_missing),

                n_new_missing =
                    sum(
                        after_missing &
                            !before_missing
                    ),

                n_final_missing =
                    sum(after_missing),

                class_preserved =
                    identical(
                        class(before[[variable]]),
                        class(after[[variable]])
                    ),

                storage_preserved =
                    identical(
                        typeof(before[[variable]]),
                        typeof(after[[variable]])
                    ),

                stringsAsFactors = FALSE
            )
        }
    )

    result = do.call(
        rbind,
        results
    )

    rownames(result) = NULL

    result
}

###### 10.3. Missingness Generation Summary ####

.anon_missing_generation_summary = function(
    diagnostics
) {

    list(
        n_variables =
            nrow(diagnostics),

        n_preexisting =
            sum(diagnostics$n_preexisting),

        n_new_missing =
            sum(diagnostics$n_new_missing),

        n_final_missing =
            sum(diagnostics$n_final_missing),

        mean_absolute_difference = if (
            nrow(diagnostics) > 0L
        ) {

            mean(
                diagnostics$absolute_difference
            )

        } else {

            NA_real_
        },

        max_absolute_difference = if (
            nrow(diagnostics) > 0L
        ) {

            max(
                diagnostics$absolute_difference
            )

        } else {

            NA_real_
        },

        all_classes_preserved =
            all(diagnostics$class_preserved),

        all_storage_preserved =
            all(diagnostics$storage_preserved)
    )
}

#### 11. Complete Synthetic Missingness Generation ####

.anon_generate_missingness = function(
    original,
    synthetic,
    variables = NULL,
    method = "independent",
    seed = NULL,
    config = .anon_missing_generation_config()
) {

    .anon_validate_data(original)

    .anon_validate_data(synthetic)

    .anon_validate_seed(seed)

    .anon_missing_generation_validate_method(
        method
    )

    config = do.call(
        .anon_missing_generation_config,
        config
    )

    variables =
        .anon_missing_generation_selection(
            original = original,
            synthetic = synthetic,
            variables = variables
        )

    model =
        .anon_fit_missing_generation(
            data = original,
            variables = variables,
            method = method,
            config = config
        )

    mask =
        .anon_generate_missing_mask(
            model = model,
            n = nrow(synthetic),
            seed = seed
        )

    result =
        .anon_apply_missing_mask(
            data = synthetic,
            mask = mask
        )

    diagnostics =
        .anon_missing_generation_diagnostics(
            original = original,
            before = synthetic,
            after = result,
            mask = mask,
            variables = variables,
            config = config
        )

    summary =
        .anon_missing_generation_summary(
            diagnostics
        )

    status = if (
        model$method_used == "none"
    ) {

        "not_requested"

    } else {

        "generated"
    }

    structure(

        list(
            status =
                status,

            data =
                result,

            variables =
                variables,

            method_requested =
                method,

            method_used =
                model$method_used,

            model =
                model,

            diagnostics =
                diagnostics,

            summary =
                summary,

            fallback =
                model$fallback,

            fallback_reason =
                model$fallback_reason,

            generation = list(
                performed =
                    model$method_used != "none",

                missingness_generated =
                    summary$n_new_missing > 0L,

                n_observations =
                    nrow(result),

                row_count_preserved =
                    nrow(result) == nrow(synthetic),

                column_count_preserved =
                    ncol(result) == ncol(synthetic),

                original_data_modified =
                    FALSE,

                input_synthetic_data_modified =
                    FALSE,

                mechanism_identified =
                    FALSE,

                constraints_reassessed =
                    FALSE,

                seed = seed
            ),

            configuration =
                config,

            privacy = list(
                local_only = TRUE,
                differential_privacy = FALSE,
                guaranteed_anonymous = FALSE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_missing_generation"
    )
}


#### 12. Conditional Missingness Configuration ####

.anon_missing_conditional_config = function(
    min_complete = 50L,
    min_cell = 5L,
    max_levels = 20L,
    min_bic_improvement = 2,
    max_abs_coefficient = 15,
    maxit = 100L
) {

    .anon_validate_numeric(
        value = min_complete,
        argument = "min_complete",
        minimum = 5,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = min_cell,
        argument = "min_cell",
        minimum = 1,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = max_levels,
        argument = "max_levels",
        minimum = 2,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = min_bic_improvement,
        argument = "min_bic_improvement",
        minimum = 0
    )

    .anon_validate_numeric(
        value = max_abs_coefficient,
        argument = "max_abs_coefficient",
        minimum = 1
    )

    .anon_validate_numeric(
        value = maxit,
        argument = "maxit",
        minimum = 1,
        integer = TRUE
    )

    list(
        min_complete = as.integer(min_complete),
        min_cell = as.integer(min_cell),
        max_levels = as.integer(max_levels),
        min_bic_improvement = min_bic_improvement,
        max_abs_coefficient = max_abs_coefficient,
        maxit = as.integer(maxit)
    )
}


#### 13. Conditional Missingness Predictor Validation ####

###### 13.1. Complete Missingness Generation Methods ####

.anon_missing_generation_complete_methods = function() {

    c(
        .anon_missing_generation_methods(),
        "conditional"
    )
}


###### 13.2. Predictor Specification Validation ####

.anon_missing_conditional_validate_predictors = function(
    predictors,
    variables,
    available
) {

    if (is.null(predictors)) {

        return(list())
    }

    .anon_constraints_named_list(
        predictors,
        "predictors"
    )

    if (
        !all(names(predictors) %in% variables)
    ) {

        stop(
            "Conditional missingness targets must be selected variables.",
            call. = FALSE
        )
    }

    for (target in names(predictors)) {

        selected = predictors[[target]]

        if (
            !is.character(selected) ||
            anyNA(selected) ||
            anyDuplicated(selected) > 0L
        ) {

            stop(
                "Conditional predictors must contain unique variable names.",
                call. = FALSE
            )
        }

        if (!all(selected %in% available)) {

            stop(
                "Conditional missingness references unknown predictors.",
                call. = FALSE
            )
        }

        if (target %in% selected) {

            stop(
                "A missingness target cannot predict its own missingness.",
                call. = FALSE
            )
        }
    }

    predictors
}


###### 13.3. Predictor Privacy Eligibility ####

.anon_missing_conditional_eligible = function(
    variable,
    classification
) {

    details =
        classification$details[[variable]]

    if (is.null(details)) {

        return(FALSE)
    }

    if (isTRUE(details$potential_identifier)) {

        return(FALSE)
    }

    if (
        isTRUE(
            details$type %in%
                c(
                    "identifier",
                    "text",
                    "unknown"
                )
        )
    ) {

        return(FALSE)
    }

    TRUE
}


#### 14. Conditional Missingness Design Matrices ####

###### 14.1. Numerical Predictor Detection ####

.anon_missing_conditional_numeric = function(
    x
) {

    is.numeric(x) &&
        !is.factor(x) &&
        is.null(dim(x))
}


###### 14.2. Categorical Predictor Detection ####

.anon_missing_conditional_categorical = function(
    x
) {

    is.factor(x) ||
        is.character(x) ||
        is.logical(x)
}


###### 14.3. Numerical Design Matrix ####

.anon_missing_conditional_numeric_design = function(
    x,
    missingness
) {

    valid =
        is.finite(x) &
            !is.na(x)

    if (sum(valid) < 2L) {

        return(NULL)
    }

    centre =
        mean(x[valid])

    scale =
        stats::sd(x[valid])

    if (
        !is.finite(scale) ||
        scale <= 0
    ) {

        return(NULL)
    }

    standardised =
        (x[valid] - centre) / scale

    if (any(!is.finite(standardised))) {

        return(NULL)
    }

    list(

        x = cbind(
            intercept = 1,
            predictor = standardised
        ),

        y =
            missingness[valid],

        valid =
            valid,

        specification = list(
            family = "numeric",
            centre = centre,
            scale = scale
        )
    )
}


###### 14.4. Categorical Design Matrix ####

.anon_missing_conditional_categorical_design = function(
    x,
    missingness,
    config
) {

    labels =
        as.character(x)

    valid =
        !is.na(labels)

    levels =
        sort(
            unique(labels[valid])
        )

    if (
        length(levels) < 2L ||
        length(levels) > config$max_levels
    ) {

        return(NULL)
    }

    counts = table(

        factor(
            labels[valid],
            levels = levels
        ),

        factor(
            missingness[valid],
            levels = c(FALSE, TRUE)
        )
    )

    # Reject sparse or separated categorical cells.

    if (any(counts < config$min_cell)) {

        return(NULL)
    }

    design = matrix(
        1,
        nrow = sum(valid),
        ncol = length(levels)
    )

    for (j in seq.int(2L, length(levels))) {

        design[, j] =
            as.numeric(
                labels[valid] == levels[j]
            )
    }

    colnames(design) = c(
        "intercept",
        paste0(
            "level_",
            seq.int(2L, length(levels))
        )
    )

    list(
        x = design,

        y =
            missingness[valid],

        valid =
            valid,

        specification = list(
            family = "categorical",
            levels = levels,
            reference = levels[1]
        )
    )
}


###### 14.5. Conditional Design Matrix Dispatch ####

.anon_missing_conditional_design = function(
    x,
    missingness,
    config
) {

    if (
        .anon_missing_conditional_numeric(x)
    ) {

        return(
            .anon_missing_conditional_numeric_design(
                x,
                missingness
            )
        )
    }

    if (
        .anon_missing_conditional_categorical(x)
    ) {

        return(
            .anon_missing_conditional_categorical_design(
                x,
                missingness,
                config
            )
        )
    }

    NULL
}


#### 15. Conditional Missingness Model Fitting ####

###### 15.1. Logistic Regression Estimation ####

.anon_missing_conditional_fit_logit = function(
    design,
    config
) {

    if (is.null(design)) {

        return(NULL)
    }

    n =
        nrow(design$x)

    y =
        as.numeric(design$y)

    if (
        n < config$min_complete ||
        sum(y == 0) < config$min_cell ||
        sum(y == 1) < config$min_cell
    ) {

        return(NULL)
    }

    warned = FALSE

    fit = tryCatch(

        withCallingHandlers(

            stats::glm.fit(
                x = design$x,
                y = y,

                family =
                    stats::binomial(),

                control =
                    stats::glm.control(
                        maxit = config$maxit
                    )
            ),

            warning = function(w) {

                warned <<- TRUE

                invokeRestart("muffleWarning")
            }
        ),

        error = function(e) {

            NULL
        }
    )

    if (
        is.null(fit) ||
        warned ||
        !isTRUE(fit$converged) ||
        fit$rank != ncol(design$x) ||
        any(!is.finite(fit$coefficients)) ||
        any(
            abs(fit$coefficients) >
                config$max_abs_coefficient
        )
    ) {

        return(NULL)
    }

    probability =
        mean(y)

    null_deviance =
        -2 * sum(
            stats::dbinom(
                y,
                size = 1,
                prob = probability,
                log = TRUE
            )
        )

    bic_null =
        null_deviance + log(n)

    bic_model =
        fit$deviance +
            log(n) * length(fit$coefficients)

    improvement =
        bic_null - bic_model

    if (
        !is.finite(improvement) ||
        improvement < config$min_bic_improvement
    ) {

        return(NULL)
    }

    list(

        coefficients =
            unname(fit$coefficients),

        specification =
            design$specification,

        n_complete =
            n,

        bic =
            bic_model,

        bic_null =
            bic_null,

        bic_improvement =
            improvement,

        converged =
            TRUE
    )
}


###### 15.2. Individual Predictor Model Fitting ####

.anon_missing_conditional_fit_candidate = function(
    data,
    target,
    predictor,
    classification,
    missing_config,
    config
) {

    if (
        !.anon_missing_conditional_eligible(
            predictor,
            classification
        )
    ) {

        return(NULL)
    }

    missingness =
        .anon_missing_generation_indicator(
            x = data[[target]],

            infinite_as_missing =
                missing_config$infinite_as_missing
        )

    design =
        .anon_missing_conditional_design(
            x = data[[predictor]],
            missingness = missingness,
            config = config
        )

    fit =
        .anon_missing_conditional_fit_logit(
            design,
            config
        )

    if (is.null(fit)) {

        return(NULL)
    }

    fit$target =
        target

    fit$predictor =
        predictor

    fit$coverage =
        fit$n_complete / nrow(data)

    fit
}


###### 15.3. Conditional Predictor Selection ####

.anon_missing_conditional_select = function(
    data,
    target,
    predictors,
    classification,
    missing_config,
    config
) {

    best = NULL

    for (predictor in predictors) {

        candidate =
            .anon_missing_conditional_fit_candidate(

                data = data,

                target = target,

                predictor = predictor,

                classification =
                    classification,

                missing_config =
                    missing_config,

                config = config
            )

        if (is.null(candidate)) {

            next
        }

        if (
            is.null(best) ||
            candidate$bic_improvement >
                best$bic_improvement
        ) {

            best = candidate
        }
    }

    best
}


###### 15.4. Complete Conditional Missingness Model ####

.anon_fit_conditional_missingness = function(
    data,
    variables = NULL,
    predictors = NULL,
    missing_config = .anon_missing_generation_config(),
    config = .anon_missing_conditional_config()
) {

    .anon_validate_data(data)

    config = do.call(
        .anon_missing_conditional_config,
        config
    )

    missing_config = do.call(
        .anon_missing_generation_config,
        missing_config
    )

    variables =
        .anon_univariate_selection(
            data = data,
            variables = variables
        )

    predictors =
        .anon_missing_conditional_validate_predictors(
            predictors = predictors,
            variables = variables,
            available = names(data)
        )

    classification =
        .anon_detect_types(data)

    base_model =
        .anon_fit_missing_generation(
            data = data,
            variables = variables,
            method = "independent",
            config = missing_config
        )

    models =
        stats::setNames(
            vector(
                "list",
                length(variables)
            ),
            variables
        )

    for (target in variables) {

        probability =
            base_model$probabilities[[target]]

        if (
            probability == 0 ||
            probability == 1 ||
            length(predictors[[target]]) == 0L
        ) {

            next
        }

        models[target] = list(

            .anon_missing_conditional_select(

                data = data,

                target = target,

                predictors =
                    predictors[[target]],

                classification =
                    classification,

                missing_config =
                    missing_config,

                config =
                    config
            )
        )
    }

    fitted = vapply(
        models,
        function(x) !is.null(x),
        logical(1)
    )

    stochastic =
        base_model$probabilities > 0 &
        base_model$probabilities < 1

    fallback =
        any(stochastic & !fitted)

    method_used = if (
        length(variables) == 0L
    ) {

        "none"

    } else if (any(fitted)) {

        "conditional"

    } else {

        "independent"
    }

    structure(

        list(

            method_requested =
                "conditional",

            method_used =
                method_used,

            variables =
                variables,

            probabilities =
                base_model$probabilities,

            models =
                models,

            fitted =
                fitted,

            n_fitted_models =
                sum(fitted),

            n_fitted =
                nrow(data),

            fallback =
                fallback,

            fallback_reason = if (fallback) {

                "conditional_model_unavailable"

            } else {

                NULL
            },

            configuration =
                config,

            missing_configuration =
                missing_config,

            privacy = list(
                local_only = TRUE,
                mechanism_identified = FALSE,
                differential_privacy = FALSE,
                guaranteed_anonymous = FALSE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_conditional_missingness"
    )
}


#### 16. Conditional Missingness Generation ####

###### 16.1. Numerical Missingness Prediction ####

.anon_missing_conditional_predict_numeric = function(
    model,
    x
) {

    result =
        rep(NA_real_, length(x))

    if (
        !.anon_missing_conditional_numeric(x)
    ) {

        return(result)
    }

    valid =
        is.finite(x) &
            !is.na(x)

    standardised =

        (x[valid] -
            model$specification$centre) /

        model$specification$scale

    predictor =

        model$coefficients[1] +

        model$coefficients[2] *
            standardised

    result[valid] =
        stats::plogis(predictor)

    result[!is.finite(result)] =
        NA_real_

    result
}


###### 16.2. Categorical Missingness Prediction ####

.anon_missing_conditional_predict_categorical = function(
    model,
    x
) {

    result =
        rep(NA_real_, length(x))

    if (
        !.anon_missing_conditional_categorical(x)
    ) {

        return(result)
    }

    labels =
        as.character(x)

    levels =
        model$specification$levels

    valid =
        !is.na(labels) &
        labels %in% levels

    if (!any(valid)) {

        return(result)
    }

    indices =
        match(
            labels[valid],
            levels
        )

    predictor =
        rep(
            model$coefficients[1],
            sum(valid)
        )

    non_reference =
        indices > 1L

    predictor[non_reference] =

        predictor[non_reference] +

        model$coefficients[
            indices[non_reference]
        ]

    result[valid] =
        stats::plogis(predictor)

    result
}


###### 16.3. Conditional Probability Prediction ####

.anon_missing_conditional_predict = function(
    model,
    x
) {

    switch(

        model$specification$family,

        numeric =
            .anon_missing_conditional_predict_numeric(
                model,
                x
            ),

        categorical =
            .anon_missing_conditional_predict_categorical(
                model,
                x
            ),

        rep(
            NA_real_,
            length(x)
        )
    )
}


###### 16.4. Complete Conditional Missingness Mask ####

.anon_generate_conditional_missing_mask = function(
    model,
    synthetic,
    seed = NULL
) {

    .anon_validate_data(synthetic)

    .anon_validate_seed(seed)

    if (
        !inherits(
            model,
            "anonymiser_conditional_missingness"
        )
    ) {

        stop(
            "Invalid conditional missingness model.",
            call. = FALSE
        )
    }

    if (
        !all(
            model$variables %in%
                names(synthetic)
        )
    ) {

        stop(
            "Conditional missingness targets are absent from synthetic data.",
            call. = FALSE
        )
    }

    .anon_univariate_with_seed(

        seed = seed,

        fun = function() {

            n =
                nrow(synthetic)

            mask =
                .anon_missing_generation_empty_mask(
                    n = n,
                    variables = model$variables
                )

            diagnostics = data.frame(

                variable =
                    model$variables,

                predictor =
                    rep(
                        NA_character_,
                        length(model$variables)
                    ),

                model_fitted =
                    rep(
                        FALSE,
                        length(model$variables)
                    ),

                n_conditional =
                    integer(
                        length(model$variables)
                    ),

                n_fallback =
                    integer(
                        length(model$variables)
                    ),

                group_override =
                    rep(
                        FALSE,
                        length(model$variables)
                    ),

                stringsAsFactors = FALSE
            )

            for (j in seq_along(model$variables)) {

                target =
                    model$variables[j]

                marginal =
                    model$probabilities[[target]]

                probabilities =
                    rep(marginal, n)

                conditional =
                    model$models[[target]]

                if (!is.null(conditional)) {

                    diagnostics$model_fitted[j] =
                        TRUE

                    predictor =
                        conditional$predictor

                    diagnostics$predictor[j] =
                        predictor

                    if (
                        predictor %in%
                            names(synthetic)
                    ) {

                        predicted =

                            .anon_missing_conditional_predict(
                                model = conditional,

                                x =
                                    synthetic[[predictor]]
                            )

                        valid =
                            is.finite(predicted) &
                            predicted >= 0 &
                            predicted <= 1

                        probabilities[valid] =
                            predicted[valid]

                        diagnostics$n_conditional[j] =
                            sum(valid)
                    }
                }

                if (
                    marginal > 0 &&
                    marginal < 1
                ) {

                    diagnostics$n_fallback[j] =

                        n -
                            diagnostics$n_conditional[j]
                }

                mask[, target] =

                    stats::rbinom(
                        n = n,
                        size = 1,
                        prob = probabilities
                    ) == 1L
            }

            list(
                mask = mask,
                diagnostics = diagnostics
            )
        }
    )
}


#### 17. Compositional Missingness Generation ####

###### 17.1. Composition Group Validation ####

.anon_missing_generation_validate_groups = function(
    groups,
    original,
    synthetic,
    variables
) {

    .anon_constraints_named_list(
        groups,
        "groups"
    )

    used = character(0)

    active = list()

    for (group in names(groups)) {

        components =
            groups[[group]]

        if (
            !is.character(components) ||
            length(components) < 2L ||
            anyNA(components) ||
            anyDuplicated(components) > 0L
        ) {

            stop(
                "Missingness groups require at least two unique variables.",
                call. = FALSE
            )
        }

        if (
            !all(components %in% names(original)) ||
            !all(components %in% names(synthetic))
        ) {

            stop(
                "Missingness groups reference unavailable variables.",
                call. = FALSE
            )
        }

        if (
            any(components %in% used)
        ) {

            stop(
                "Missingness groups cannot overlap.",
                call. = FALSE
            )
        }

        used =
            c(
                used,
                components
            )

        selected =
            components %in% variables

        if (
            any(selected) &&
            !all(selected)
        ) {

            stop(
                "All components of a missingness group must be selected together.",
                call. = FALSE
            )
        }

        if (all(selected)) {

            active[group] =
                list(components)
        }
    }

    active
}


###### 17.2. Group Missingness Probability ####

.anon_missing_generation_group_probability = function(
    data,
    components,
    config
) {

    missingness =
        .anon_missing_generation_matrix(
            data = data,
            variables = components,
            config = config
        )

    mean(
        rowSums(missingness) > 0
    )
}


###### 17.3. Synchronized Group Missingness ####

.anon_missing_generation_synchronise_groups = function(
    original,
    synthetic,
    mask,
    groups,
    method,
    config
) {

    if (
        length(groups) == 0L ||
        method == "none"
    ) {

        return(mask)
    }

    for (group in names(groups)) {

        components =
            groups[[group]]

        probability =
            .anon_missing_generation_group_probability(
                data = original,
                components = components,
                config = config
            )

        existing =
            .anon_missing_generation_matrix(
                data = synthetic,
                variables = components,
                config = config
            )

        if (method == "joint") {

            group_missing =

                rowSums(
                    mask[
                        ,
                        components,
                        drop = FALSE
                    ]
                ) > 0

        } else {

            group_missing =

                stats::rbinom(
                    n = nrow(synthetic),
                    size = 1,
                    prob = probability
                ) == 1L
        }

        # Existing incomplete compositions are synchronized.

        group_missing =

            group_missing |
            rowSums(existing) > 0

        for (variable in components) {

            mask[, variable] =
                group_missing
        }
    }

    mask
}


###### 17.4. Group Missingness Diagnostics ####

.anon_missing_generation_group_diagnostics = function(
    original,
    synthetic,
    groups,
    config
) {

    if (length(groups) == 0L) {

        return(

            data.frame(
                group = character(0),
                n_components = integer(0),
                original_missing_rate = numeric(0),
                synthetic_missing_rate = numeric(0),
                n_partial_rows = integer(0),
                synchronized = logical(0),
                stringsAsFactors = FALSE
            )
        )
    }

    result = lapply(

        names(groups),

        function(group) {

            components =
                groups[[group]]

            missingness =
                .anon_missing_generation_matrix(
                    data = synthetic,
                    variables = components,
                    config = config
                )

            counts =
                rowSums(missingness)

            partial =
                counts > 0 &
                counts < length(components)

            data.frame(

                group =
                    group,

                n_components =
                    length(components),

                original_missing_rate =
                    .anon_missing_generation_group_probability(
                        original,
                        components,
                        config
                    ),

                synthetic_missing_rate =
                    mean(counts > 0),

                n_partial_rows =
                    sum(partial),

                synchronized =
                    !any(partial),

                stringsAsFactors = FALSE
            )
        }
    )

    result =
        do.call(rbind, result)

    rownames(result) =
        NULL

    result
}


#### 18. Structural Constraint Reassessment ####

###### 18.1. Constraint Assessment Status ####

.anon_missing_generation_constraint_status = function(
    assessment
) {

    if (is.null(assessment)) {

        return("not_requested")
    }

    if (
        sum(
            assessment$summary$n_violated
        ) > 0L
    ) {

        return("violations_detected")
    }

    if (
        sum(
            assessment$summary$n_unknown
        ) > 0L
    ) {

        return("partially_assessed")
    }

    "satisfied"
}


###### 18.2. Missingness Constraint Reassessment ####

.anon_missing_generation_reassess_constraints = function(
    before,
    after,
    constraints = list(),
    rules = list(),
    config = .anon_constraints_config(
        missing = "ignore"
    )
) {

    .anon_constraints_named_list(
        constraints,
        "constraints"
    )

    .anon_constraints_named_list(
        rules,
        "rules"
    )

    if (
        length(constraints) == 0L &&
        length(rules) == 0L
    ) {

        return(

            list(
                performed = FALSE,
                status = "not_requested",
                before = NULL,
                after = NULL,
                all_constraints_verified = FALSE
            )
        )
    }

    original_assessment =
        .anon_check_constraints(
            data = before,
            constraints = constraints,
            rules = rules,
            config = config
        )

    final_assessment =
        .anon_check_constraints(
            data = after,
            constraints = constraints,
            rules = rules,
            config = config
        )

    status =

        .anon_missing_generation_constraint_status(
            final_assessment
        )

    list(
        performed = TRUE,

        status =
            status,

        before =
            original_assessment,

        after =
            final_assessment,

        all_constraints_verified =
            identical(
                status,
                "satisfied"
            )
    )
}


#### 19. Missingness Dependency Utility ####

###### 19.1. Missingness Phi Correlation ####

.anon_missing_generation_phi = function(
    x,
    y
) {

    if (
        length(x) < 2L ||
        length(unique(x)) < 2L ||
        length(unique(y)) < 2L
    ) {

        return(NA_real_)
    }

    stats::cor(
        as.numeric(x),
        as.numeric(y)
    )
}


###### 19.2. Empty Missingness Dependency Table ####

.anon_missing_generation_empty_dependence = function() {

    data.frame(
        variable_1 = character(0),
        variable_2 = character(0),
        original_phi = numeric(0),
        synthetic_phi = numeric(0),
        phi_difference = numeric(0),
        absolute_phi_difference = numeric(0),
        original_joint_missing = numeric(0),
        synthetic_joint_missing = numeric(0),
        joint_missing_difference = numeric(0),
        stringsAsFactors = FALSE
    )
}


###### 19.3. Pairwise Missingness Dependency Assessment ####

.anon_assess_missingness_dependence = function(
    original,
    synthetic,
    variables = NULL,
    config = .anon_missing_generation_config()
) {

    variables =
        .anon_missing_generation_selection(
            original = original,
            synthetic = synthetic,
            variables = variables
        )

    result =
        .anon_missing_generation_empty_dependence()

    if (length(variables) >= 2L) {

        original_mask =
            .anon_missing_generation_matrix(
                data = original,
                variables = variables,
                config = config
            )

        synthetic_mask =
            .anon_missing_generation_matrix(
                data = synthetic,
                variables = variables,
                config = config
            )

        combinations =
            utils::combn(
                variables,
                2,
                simplify = FALSE
            )

        rows = lapply(

            combinations,

            function(pair) {

                x =
                    pair[1]

                y =
                    pair[2]

                original_phi =

                    .anon_missing_generation_phi(
                        original_mask[, x],
                        original_mask[, y]
                    )

                synthetic_phi =

                    .anon_missing_generation_phi(
                        synthetic_mask[, x],
                        synthetic_mask[, y]
                    )

                original_joint =
                    mean(
                        original_mask[, x] &
                        original_mask[, y]
                    )

                synthetic_joint =
                    mean(
                        synthetic_mask[, x] &
                        synthetic_mask[, y]
                    )

                difference =
                    synthetic_phi - original_phi

                data.frame(

                    variable_1 =
                        x,

                    variable_2 =
                        y,

                    original_phi =
                        original_phi,

                    synthetic_phi =
                        synthetic_phi,

                    phi_difference =
                        difference,

                    absolute_phi_difference =
                        abs(difference),

                    original_joint_missing =
                        original_joint,

                    synthetic_joint_missing =
                        synthetic_joint,

                    joint_missing_difference =
                        synthetic_joint -
                        original_joint,

                    stringsAsFactors = FALSE
                )
            }
        )

        result =
            do.call(rbind, rows)

        rownames(result) =
            NULL
    }

    comparable =
        is.finite(
            result$absolute_phi_difference
        )

    structure(

        list(

            pairwise =
                result,

            summary = list(

                n_pairs =
                    nrow(result),

                n_comparable =
                    sum(comparable),

                mean_absolute_phi_difference = if (
                    any(comparable)
                ) {

                    mean(

                        result$absolute_phi_difference[
                            comparable
                        ]
                    )

                } else {

                    NA_real_
                },

                mean_absolute_joint_difference = if (
                    nrow(result) > 0L
                ) {

                    mean(
                        abs(
                            result$joint_missing_difference
                        )
                    )

                } else {

                    NA_real_
                }
            ),

            privacy = list(
                local_only = TRUE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_missingness_dependence"
    )
}


#### 20. Complete Missingness Generation Engine ####

.anon_generate_missingness_complete = function(
    original,
    synthetic,
    variables = NULL,
    method = "independent",
    predictors = NULL,
    groups = list(),
    constraints = list(),
    rules = list(),
    assess_dependence = TRUE,
    seed = NULL,
    config = .anon_missing_generation_config(),
    conditional_config = .anon_missing_conditional_config(),
    constraint_config = .anon_constraints_config(
        missing = "ignore"
    )
) {

    .anon_validate_data(original)

    .anon_validate_data(synthetic)

    .anon_validate_seed(seed)

    .anon_validate_logical(
        assess_dependence,
        "assess_dependence"
    )

    .anon_validate_choice(
        value = method,
        choices =
            .anon_missing_generation_complete_methods(),
        argument = "method"
    )

    config = do.call(
        .anon_missing_generation_config,
        config
    )

    conditional_config = do.call(
        .anon_missing_conditional_config,
        conditional_config
    )

    variables =

        .anon_missing_generation_selection(
            original = original,
            synthetic = synthetic,
            variables = variables
        )

    groups =

        .anon_missing_generation_validate_groups(
            groups = groups,
            original = original,
            synthetic = synthetic,
            variables = variables
        )

    predictors =

        .anon_missing_conditional_validate_predictors(
            predictors = predictors,
            variables = variables,

            available = intersect(
                names(original),
                names(synthetic)
            )
        )

    conditional_diagnostics =
        NULL

    generated =

        .anon_univariate_with_seed(

            seed = seed,

            fun = function() {

                if (method == "conditional") {

                    model =

                        .anon_fit_conditional_missingness(
                            data = original,
                            variables = variables,
                            predictors = predictors,

                            missing_config =
                                config,

                            config =
                                conditional_config
                        )

                    conditional =

                        .anon_generate_conditional_missing_mask(
                            model = model,
                            synthetic = synthetic
                        )

                    mask =
                        conditional$mask

                    conditional_diagnostics =
                        conditional$diagnostics

                } else {

                    model =

                        .anon_fit_missing_generation(
                            data = original,
                            variables = variables,
                            method = method,
                            config = config
                        )

                    mask =

                        .anon_generate_missing_mask(
                            model = model,
                            n = nrow(synthetic)
                        )
                }

                mask =

                    .anon_missing_generation_synchronise_groups(
                        original = original,
                        synthetic = synthetic,
                        mask = mask,
                        groups = groups,

                        method =
                            model$method_used,

                        config = config
                    )

                if (
                    !is.null(conditional_diagnostics) &&
                    length(groups) > 0L
                ) {

                    components =
                        unlist(
                            groups,
                            use.names = FALSE
                        )

                    conditional_diagnostics$group_override =

                        conditional_diagnostics$variable %in%
                            components
                }

                list(
                    model = model,
                    mask = mask,

                    conditional_diagnostics =
                        conditional_diagnostics
                )
            }
        )

    result =

        .anon_apply_missing_mask(
            data = synthetic,
            mask = generated$mask
        )

    diagnostics =

        .anon_missing_generation_diagnostics(
            original = original,
            before = synthetic,
            after = result,
            mask = generated$mask,
            variables = variables,
            config = config
        )

    summary =

        .anon_missing_generation_summary(
            diagnostics
        )

    group_diagnostics =

        .anon_missing_generation_group_diagnostics(
            original = original,
            synthetic = result,
            groups = groups,
            config = config
        )

    constraint_assessment =

        .anon_missing_generation_reassess_constraints(
            before = synthetic,
            after = result,
            constraints = constraints,
            rules = rules,
            config = constraint_config
        )

    dependence_utility =
        NULL

    if (assess_dependence) {

        dependence_utility =

            .anon_assess_missingness_dependence(
                original = original,
                synthetic = result,
                variables = variables,
                config = config
            )
    }

    method_used =
        generated$model$method_used

    status = if (method_used == "none") {

        "not_requested"

    } else {

        "generated"
    }

    conditional_fallback = FALSE

    if (
        !is.null(
            generated$conditional_diagnostics
        )
    ) {

        conditional_fallback = any(

            generated$conditional_diagnostics$n_fallback >
                0L
        )
    }

    structure(

        list(

            status =
                status,

            data =
                result,

            variables =
                variables,

            method_requested =
                method,

            method_used =
                method_used,

            model =
                generated$model,

            diagnostics =
                diagnostics,

            conditional_diagnostics =
                generated$conditional_diagnostics,

            group_diagnostics =
                group_diagnostics,

            constraint_assessment =
                constraint_assessment,

            dependence_utility =
                dependence_utility,

            summary =
                summary,

            fallback =
                generated$model$fallback ||
                conditional_fallback,

            fallback_reason = if (
                !is.null(
                    generated$model$fallback_reason
                )
            ) {

                generated$model$fallback_reason

            } else if (conditional_fallback) {

                "conditional_prediction_unavailable"

            } else {

                NULL
            },

            generation = list(

                performed =
                    method_used != "none",

                missingness_generated =
                    summary$n_new_missing > 0L,

                n_observations =
                    nrow(result),

                row_count_preserved =
                    nrow(result) == nrow(synthetic),

                column_count_preserved =
                    ncol(result) == ncol(synthetic),

                conditional_models_fitted =
                    method == "conditional" &&
                    isTRUE(
                        generated$model$n_fitted_models > 0L
                    ),

                groups_assessed =
                    length(groups) > 0L,

                constraints_reassessed =
                    constraint_assessment$performed,

                dependence_utility_assessed =
                    !is.null(dependence_utility),

                original_data_modified =
                    FALSE,

                input_synthetic_data_modified =
                    FALSE,

                mechanism_identified =
                    FALSE,

                seed =
                    seed
            ),

            configuration = list(
                missingness = config,
                conditional = conditional_config,
                constraints = constraint_config
            ),

            privacy = list(
                local_only = TRUE,
                differential_privacy = FALSE,
                guaranteed_anonymous = FALSE,
                safe_for_external_release = FALSE
            )
        ),

        class = c(
            "anonymiser_complete_missing_generation",
            "anonymiser_missing_generation"
        )
    )
}