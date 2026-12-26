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