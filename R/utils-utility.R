######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Statistical Utility Configuration ####

.anon_utility_config = function(
    quantiles = c(0.05, 0.25, 0.50, 0.75, 0.95),
    infinite_as_missing = FALSE
) {

    if (
        !is.numeric(quantiles) ||
        length(quantiles) == 0L ||
        anyNA(quantiles) ||
        any(!is.finite(quantiles)) ||
        any(quantiles < 0) ||
        any(quantiles > 1) ||
        anyDuplicated(quantiles) > 0L
    ) {

        stop(
            "quantiles must contain unique probabilities between zero and one.",
            call. = FALSE
        )
    }

    .anon_validate_logical(
        value = infinite_as_missing,
        argument = "infinite_as_missing"
    )

    list(

        quantiles =
            sort(quantiles),

        infinite_as_missing =
            infinite_as_missing
    )
}


#### 2. Statistical Utility Variable Selection ####

.anon_utility_selection = function(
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

    variables =
        .anon_univariate_selection(
            data = original,
            variables = variables
        )

    unavailable =
        setdiff(
            variables,
            names(synthetic)
        )

    if (length(unavailable) > 0L) {

        stop(
            paste0(
                "Utility assessment variables are absent ",
                "from synthetic data: ",
                paste(unavailable, collapse = ", "),
                "."
            ),
            call. = FALSE
        )
    }

    variables
}


#### 3. Statistical Utility Variable Families ####

###### 3.1. Supported Numerical Types ####

.anon_utility_numeric_types = function() {

    c(
        "continuous",
        "discrete",
        "count",
        "proportion",
        "date",
        "datetime",
        "duration"
    )
}


###### 3.2. Supported Categorical Types ####

.anon_utility_categorical_types = function() {

    c(
        "binary",
        "nominal",
        "ordinal"
    )
}


###### 3.3. Numerical Storage Families ####

.anon_utility_numeric_family = function(x) {

    if (inherits(x, "Date")) {

        return("date")
    }

    if (inherits(x, "POSIXt")) {

        return("datetime")
    }

    if (inherits(x, "difftime")) {

        return("duration")
    }

    if (
        is.numeric(x) &&
        !is.factor(x) &&
        !is.complex(x) &&
        is.null(dim(x))
    ) {

        return("numeric")
    }

    NULL
}


###### 3.4. Categorical Storage Families ####

.anon_utility_categorical_family = function(x) {

    if (
        is.factor(x) ||
        is.character(x)
    ) {

        return("label")
    }

    if (is.logical(x)) {

        return("logical")
    }

    if (
        is.numeric(x) &&
        !is.complex(x) &&
        is.null(dim(x))
    ) {

        return("numeric")
    }

    NULL
}


###### 3.5. Utility Assessment Eligibility ####

.anon_utility_eligibility = function(
    details
) {

    if (is.null(details)) {

        return("unsupported")
    }

    if (
        isTRUE(details$potential_identifier) ||
        isTRUE(details$type == "identifier")
    ) {

        return("identifier_excluded")
    }

    if (
        isTRUE(
            details$type %in%
                .anon_utility_numeric_types()
        )
    ) {

        return("numeric")
    }

    if (
        isTRUE(
            details$type %in%
                .anon_utility_categorical_types()
        )
    ) {

        return("categorical")
    }

    "unsupported"
}


#### 4. Numerical and Categorical Value Preparation ####

###### 4.1. Numerical Value Conversion ####

.anon_utility_numeric_values = function(x) {

    family =
        .anon_utility_numeric_family(x)

    if (is.null(family)) {

        stop(
            "Unsupported numerical utility variable.",
            call. = FALSE
        )
    }

    if (family == "duration") {

        return(
            as.numeric(
                x,
                units = "secs"
            )
        )
    }

    as.numeric(x)
}


###### 4.2. Numerical Valid Observation Selection ####

.anon_utility_numeric_complete = function(x) {

    values =
        .anon_utility_numeric_values(x)

    values[
        is.finite(values)
    ]
}


###### 4.3. Categorical Valid Observation Selection ####

.anon_utility_categorical_complete = function(x) {

    family =
        .anon_utility_categorical_family(x)

    if (is.null(family)) {

        stop(
            "Unsupported categorical utility variable.",
            call. = FALSE
        )
    }

    valid =
        !is.na(x)

    if (family == "numeric") {

        valid =
            valid &
            is.finite(x)
    }

    as.character(
        x[valid]
    )
}


#### 5. Statistical Difference Measures ####

###### 5.1. Absolute Difference ####

.anon_utility_absolute_difference = function(
    original,
    synthetic
) {

    abs(
        synthetic - original
    )
}


###### 5.2. Relative Difference ####

.anon_utility_relative_difference = function(
    original,
    synthetic
) {

    if (
        length(original) !=
            length(synthetic)
    ) {

        stop(
            "Statistical comparison vectors must have equal lengths.",
            call. = FALSE
        )
    }

    result =
        rep(
            NA_real_,
            length(original)
        )

    valid =
        is.finite(original) &
        is.finite(synthetic) &
        original != 0

    result[valid] =

        (synthetic[valid] -
            original[valid]) /

        abs(original[valid])

    result
}


###### 5.3. Standardised Mean Difference ####

.anon_utility_standardised_mean_difference = function(
    mean_original,
    mean_synthetic,
    sd_original,
    sd_synthetic
) {

    if (
        any(
            !is.finite(
                c(
                    mean_original,
                    mean_synthetic,
                    sd_original,
                    sd_synthetic
                )
            )
        ) ||
        sd_original < 0 ||
        sd_synthetic < 0
    ) {

        return(NA_real_)
    }

    pooled_sd =

        sqrt(

            (
                sd_original^2 +
                sd_synthetic^2
            ) / 2
        )

    if (!is.finite(pooled_sd)) {

        return(NA_real_)
    }

    if (pooled_sd == 0) {

        if (
            mean_original ==
                mean_synthetic
        ) {

            return(0)
        }

        return(NA_real_)
    }

    (
        mean_synthetic -
        mean_original
    ) / pooled_sd
}


#### 6. Numerical Statistical Utility ####

###### 6.1. Numerical Summary Statistics ####

.anon_utility_numeric_statistics = function(
    x
) {

    values =
        .anon_utility_numeric_complete(x)

    if (length(values) == 0L) {

        return(

            c(
                mean = NA_real_,
                median = NA_real_,
                variance = NA_real_,
                sd = NA_real_,
                minimum = NA_real_,
                maximum = NA_real_,
                iqr = NA_real_
            )
        )
    }

    c(

        mean =
            mean(values),

        median =
            stats::median(values),

        variance =
            stats::var(values),

        sd =
            stats::sd(values),

        minimum =
            min(values),

        maximum =
            max(values),

        iqr =
            stats::IQR(values)
    )
}


###### 6.2. Numerical Quantile Statistics ####

.anon_utility_numeric_quantiles = function(
    x,
    probabilities
) {

    values =
        .anon_utility_numeric_complete(x)

    if (length(values) == 0L) {

        return(
            rep(
                NA_real_,
                length(probabilities)
            )
        )
    }

    stats::quantile(
        values,
        probs = probabilities,
        names = FALSE,
        type = 7
    )
}


###### 6.3. Numerical Statistical Utility Comparison ####

.anon_utility_compare_numeric = function(
    original,
    synthetic,
    variable,
    config = .anon_utility_config()
) {

    original_family =
        .anon_utility_numeric_family(
            original
        )

    synthetic_family =
        .anon_utility_numeric_family(
            synthetic
        )

    if (
        is.null(original_family) ||
        !identical(
            original_family,
            synthetic_family
        )
    ) {

        stop(
            "Incompatible numerical utility variable families.",
            call. = FALSE
        )
    }

    original_statistics =
        .anon_utility_numeric_statistics(
            original
        )

    synthetic_statistics =
        .anon_utility_numeric_statistics(
            synthetic
        )

    original_quantiles =
        .anon_utility_numeric_quantiles(
            original,
            config$quantiles
        )

    synthetic_quantiles =
        .anon_utility_numeric_quantiles(
            synthetic,
            config$quantiles
        )

    original_values = c(
        unname(original_statistics),
        original_quantiles
    )

    synthetic_values = c(
        unname(synthetic_statistics),
        synthetic_quantiles
    )

    differences =
        synthetic_values -
        original_values

    statistics = data.frame(

        variable =
            variable,

        statistic = c(

            names(original_statistics),

            rep(
                "quantile",
                length(config$quantiles)
            )
        ),

        probability = c(

            rep(
                NA_real_,
                length(original_statistics)
            ),

            config$quantiles
        ),

        original =
            original_values,

        synthetic =
            synthetic_values,

        difference =
            differences,

        absolute_difference =
            abs(differences),

        relative_difference =

            .anon_utility_relative_difference(
                original_values,
                synthetic_values
            ),

        stringsAsFactors = FALSE
    )

    standardised_difference =

        .anon_utility_standardised_mean_difference(

            mean_original =
                original_statistics[["mean"]],

            mean_synthetic =
                synthetic_statistics[["mean"]],

            sd_original =
                original_statistics[["sd"]],

            sd_synthetic =
                synthetic_statistics[["sd"]]
        )

    list(

        statistics =
            statistics,

        standardised_mean_difference =
            standardised_difference,

        absolute_standardised_mean_difference =
            abs(standardised_difference),

        n_original_valid =
            length(
                .anon_utility_numeric_complete(
                    original
                )
            ),

        n_synthetic_valid =
            length(
                .anon_utility_numeric_complete(
                    synthetic
                )
            ),

        numerical_family =
            original_family
    )
}


#### 7. Categorical Statistical Utility ####

###### 7.1. Empty Categorical Utility Table ####

.anon_utility_empty_categorical = function() {

    data.frame(
        variable = character(0),
        category = character(0),
        n_original = integer(0),
        n_synthetic = integer(0),
        original_proportion = numeric(0),
        synthetic_proportion = numeric(0),
        proportion_difference = numeric(0),
        absolute_difference = numeric(0),
        stringsAsFactors = FALSE
    )
}


###### 7.2. Categorical Frequency Comparison ####

.anon_utility_compare_categorical = function(
    original,
    synthetic,
    variable
) {

    original_family =
        .anon_utility_categorical_family(
            original
        )

    synthetic_family =
        .anon_utility_categorical_family(
            synthetic
        )

    if (
        is.null(original_family) ||
        !identical(
            original_family,
            synthetic_family
        )
    ) {

        stop(
            "Incompatible categorical utility variable families.",
            call. = FALSE
        )
    }

    original_values =

        .anon_utility_categorical_complete(
            original
        )

    synthetic_values =

        .anon_utility_categorical_complete(
            synthetic
        )

    categories = sort(

        unique(

            c(
                original_values,
                synthetic_values
            )
        )
    )

    n_original =
        length(original_values)

    n_synthetic =
        length(synthetic_values)

    if (length(categories) == 0L) {

        return(

            list(
                statistics =
                    .anon_utility_empty_categorical(),

                n_original_valid =
                    n_original,

                n_synthetic_valid =
                    n_synthetic,

                max_absolute_difference =
                    NA_real_,

                mean_absolute_difference =
                    NA_real_,

                n_original_categories =
                    0L,

                n_synthetic_categories =
                    0L,

                n_shared_categories =
                    0L
            )
        )
    }

    original_counts =

        as.integer(

            table(

                factor(
                    original_values,
                    levels = categories
                )
            )
        )

    synthetic_counts =

        as.integer(

            table(

                factor(
                    synthetic_values,
                    levels = categories
                )
            )
        )

    original_proportions = if (
        n_original > 0L
    ) {

        original_counts /
            n_original

    } else {

        rep(
            NA_real_,
            length(categories)
        )
    }

    synthetic_proportions = if (
        n_synthetic > 0L
    ) {

        synthetic_counts /
            n_synthetic

    } else {

        rep(
            NA_real_,
            length(categories)
        )
    }

    differences =
        synthetic_proportions -
        original_proportions

    statistics = data.frame(

        variable =
            variable,

        category =
            categories,

        n_original =
            original_counts,

        n_synthetic =
            synthetic_counts,

        original_proportion =
            original_proportions,

        synthetic_proportion =
            synthetic_proportions,

        proportion_difference =
            differences,

        absolute_difference =
            abs(differences),

        stringsAsFactors = FALSE
    )

    comparable =
        n_original > 0L &&
        n_synthetic > 0L

    list(

        statistics =
            statistics,

        n_original_valid =
            n_original,

        n_synthetic_valid =
            n_synthetic,

        max_absolute_difference = if (comparable) {

            max(
                abs(differences)
            )

        } else {

            NA_real_
        },

        mean_absolute_difference = if (comparable) {

            mean(
                abs(differences)
            )

        } else {

            NA_real_
        },

        n_original_categories =
            length(
                unique(original_values)
            ),

        n_synthetic_categories =
            length(
                unique(synthetic_values)
            ),

        n_shared_categories =
            length(

                intersect(
                    original_values,
                    synthetic_values
                )
            )
    )
}


#### 8. Missingness Statistical Utility ####

###### 8.1. Individual Missingness Statistics ####

.anon_utility_missingness_statistics = function(
    x,
    config = .anon_utility_config()
) {

    family =
        .anon_utility_numeric_family(x)

    if (!is.null(family)) {

        values =
            .anon_utility_numeric_values(x)

        missing =
            is.na(values)

        nonfinite =
            is.infinite(values)

    } else if (
        is.atomic(x) &&
        is.null(dim(x))
    ) {

        missing =
            is.na(x)

        nonfinite =
            rep(
                FALSE,
                length(x)
            )

    } else {

        return(

            list(
                n = NA_integer_,
                n_missing = NA_integer_,
                missing_rate = NA_real_,
                n_nonfinite = NA_integer_,
                n_invalid = NA_integer_
            )
        )
    }

    invalid =
        nonfinite

    if (config$infinite_as_missing) {

        missing =
            missing | nonfinite

        invalid =
            rep(
                FALSE,
                length(missing)
            )
    }

    list(

        n =
            length(missing),

        n_missing =
            sum(missing),

        missing_rate = if (
            length(missing) > 0L
        ) {

            mean(missing)

        } else {

            NA_real_
        },

        n_nonfinite =
            sum(nonfinite),

        n_invalid =
            sum(invalid)
    )
}


###### 8.2. Missingness Utility Comparison ####

.anon_utility_compare_missingness = function(
    original,
    synthetic,
    variable,
    config = .anon_utility_config()
) {

    original_statistics =

        .anon_utility_missingness_statistics(
            original,
            config
        )

    synthetic_statistics =

        .anon_utility_missingness_statistics(
            synthetic,
            config
        )

    difference =

        synthetic_statistics$missing_rate -
        original_statistics$missing_rate

    data.frame(

        variable =
            variable,

        n_original =
            original_statistics$n,

        n_synthetic =
            synthetic_statistics$n,

        n_original_missing =
            original_statistics$n_missing,

        n_synthetic_missing =
            synthetic_statistics$n_missing,

        original_missing_rate =
            original_statistics$missing_rate,

        synthetic_missing_rate =
            synthetic_statistics$missing_rate,

        missing_rate_difference =
            difference,

        absolute_difference =
            abs(difference),

        n_original_nonfinite =
            original_statistics$n_nonfinite,

        n_synthetic_nonfinite =
            synthetic_statistics$n_nonfinite,

        n_original_invalid =
            original_statistics$n_invalid,

        n_synthetic_invalid =
            synthetic_statistics$n_invalid,

        stringsAsFactors = FALSE
    )
}


#### 9. Individual Variable Utility Assessment ####

###### 9.1. Empty Numerical Utility Table ####

.anon_utility_empty_numeric = function() {

    data.frame(
        variable = character(0),
        statistic = character(0),
        probability = numeric(0),
        original = numeric(0),
        synthetic = numeric(0),
        difference = numeric(0),
        absolute_difference = numeric(0),
        relative_difference = numeric(0),
        stringsAsFactors = FALSE
    )
}


###### 9.2. Empty Missingness Utility Table ####

.anon_utility_empty_missingness = function() {

    data.frame(
        variable = character(0),
        n_original = integer(0),
        n_synthetic = integer(0),
        n_original_missing = integer(0),
        n_synthetic_missing = integer(0),
        original_missing_rate = numeric(0),
        synthetic_missing_rate = numeric(0),
        missing_rate_difference = numeric(0),
        absolute_difference = numeric(0),
        n_original_nonfinite = integer(0),
        n_synthetic_nonfinite = integer(0),
        n_original_invalid = integer(0),
        n_synthetic_invalid = integer(0),
        stringsAsFactors = FALSE
    )
}


###### 9.3. Empty Variable Utility Table ####

.anon_utility_empty_variables = function() {

    data.frame(
        variable = character(0),
        type = character(0),
        family = character(0),
        status = character(0),
        n_original_valid = integer(0),
        n_synthetic_valid = integer(0),
        standardised_mean_difference = numeric(0),
        absolute_standardised_mean_difference = numeric(0),
        max_category_difference = numeric(0),
        mean_category_difference = numeric(0),
        n_original_categories = integer(0),
        n_synthetic_categories = integer(0),
        n_shared_categories = integer(0),
        missing_rate_difference = numeric(0),
        class_preserved = logical(0),
        storage_preserved = logical(0),
        levels_preserved = logical(0),
        stringsAsFactors = FALSE
    )
}


###### 9.4. Individual Utility Assessment ####

.anon_utility_assess_variable = function(
    original,
    synthetic,
    variable,
    details,
    config = .anon_utility_config()
) {

    family =
        .anon_utility_eligibility(
            details
        )

    type = if (
        is.null(details) ||
        is.null(details$type)
    ) {

        "unknown"

    } else {

        details$type
    }

    numerical =
        .anon_utility_empty_numeric()

    categorical =
        .anon_utility_empty_categorical()

    missingness =
        .anon_utility_empty_missingness()

    status =
        family

    n_original_valid =
        NA_integer_

    n_synthetic_valid =
        NA_integer_

    standardised_difference =
        NA_real_

    max_category_difference =
        NA_real_

    mean_category_difference =
        NA_real_

    n_original_categories =
        NA_integer_

    n_synthetic_categories =
        NA_integer_

    n_shared_categories =
        NA_integer_

    missing_rate_difference =
        NA_real_

    if (family != "identifier_excluded") {

        missingness =

            .anon_utility_compare_missingness(
                original = original,
                synthetic = synthetic,
                variable = variable,
                config = config
            )

        missing_rate_difference =
            missingness$missing_rate_difference
    }

    if (family == "numeric") {

        original_family =
            .anon_utility_numeric_family(
                original
            )

        synthetic_family =
            .anon_utility_numeric_family(
                synthetic
            )

        if (
            is.null(original_family) ||
            !identical(
                original_family,
                synthetic_family
            )
        ) {

            status =
                "incompatible"

        } else {

            comparison =

                .anon_utility_compare_numeric(
                    original = original,
                    synthetic = synthetic,
                    variable = variable,
                    config = config
                )

            numerical =
                comparison$statistics

            n_original_valid =
                comparison$n_original_valid

            n_synthetic_valid =
                comparison$n_synthetic_valid

            standardised_difference =
                comparison$standardised_mean_difference

            status = if (
                n_original_valid > 0L &&
                n_synthetic_valid > 0L
            ) {

                "compared"

            } else {

                "insufficient_observations"
            }
        }
    }

    if (family == "categorical") {

        original_family =
            .anon_utility_categorical_family(
                original
            )

        synthetic_family =
            .anon_utility_categorical_family(
                synthetic
            )

        if (
            is.null(original_family) ||
            !identical(
                original_family,
                synthetic_family
            )
        ) {

            status =
                "incompatible"

        } else {

            comparison =

                .anon_utility_compare_categorical(
                    original = original,
                    synthetic = synthetic,
                    variable = variable
                )

            categorical =
                comparison$statistics

            n_original_valid =
                comparison$n_original_valid

            n_synthetic_valid =
                comparison$n_synthetic_valid

            max_category_difference =
                comparison$max_absolute_difference

            mean_category_difference =
                comparison$mean_absolute_difference

            n_original_categories =
                comparison$n_original_categories

            n_synthetic_categories =
                comparison$n_synthetic_categories

            n_shared_categories =
                comparison$n_shared_categories

            status = if (
                n_original_valid > 0L &&
                n_synthetic_valid > 0L
            ) {

                "compared"

            } else {

                "insufficient_observations"
            }
        }
    }

    variable_summary = data.frame(

        variable =
            variable,

        type =
            type,

        family =
            family,

        status =
            status,

        n_original_valid =
            n_original_valid,

        n_synthetic_valid =
            n_synthetic_valid,

        standardised_mean_difference =
            standardised_difference,

        absolute_standardised_mean_difference =
            abs(standardised_difference),

        max_category_difference =
            max_category_difference,

        mean_category_difference =
            mean_category_difference,

        n_original_categories =
            n_original_categories,

        n_synthetic_categories =
            n_synthetic_categories,

        n_shared_categories =
            n_shared_categories,

        missing_rate_difference =
            missing_rate_difference,

        class_preserved = identical(
            class(original),
            class(synthetic)
        ),

        storage_preserved = identical(
            typeof(original),
            typeof(synthetic)
        ),

        levels_preserved = if (
            is.factor(original) ||
            is.factor(synthetic)
        ) {

            identical(
                levels(original),
                levels(synthetic)
            )

        } else {

            NA
        },

        stringsAsFactors = FALSE
    )

    list(
        variable = variable_summary,
        numerical = numerical,
        categorical = categorical,
        missingness = missingness
    )
}


#### 10. Statistical Utility Aggregation ####

###### 10.1. Diagnostic Table Assembly ####

.anon_utility_bind_results = function(
    results,
    component,
    template
) {

    tables = lapply(

        results,

        function(x) {

            x[[component]]
        }
    )

    tables = Filter(

        function(x) {

            nrow(x) > 0L
        },

        tables
    )

    if (length(tables) == 0L) {

        return(template)
    }

    result =
        do.call(
            rbind,
            tables
        )

    rownames(result) =
        NULL

    result
}


###### 10.2. Finite Mean Utility Calculation ####

.anon_utility_finite_mean = function(x) {

    valid =
        is.finite(x)

    if (!any(valid)) {

        return(NA_real_)
    }

    mean(
        x[valid]
    )
}


###### 10.3. Univariate Utility Summary ####

.anon_utility_univariate_summary = function(
    variables,
    missingness
) {

    compared =
        variables$status == "compared"

    list(

        n_variables =
            nrow(variables),

        n_compared =
            sum(compared),

        n_numeric =
            sum(
                compared &
                variables$family == "numeric"
            ),

        n_categorical =
            sum(
                compared &
                variables$family == "categorical"
            ),

        n_identifier_excluded =
            sum(
                variables$status ==
                    "identifier_excluded"
            ),

        n_unsupported =
            sum(
                variables$status ==
                    "unsupported"
            ),

        n_incompatible =
            sum(
                variables$status ==
                    "incompatible"
            ),

        n_insufficient =
            sum(
                variables$status ==
                    "insufficient_observations"
            ),

        n_standardised_comparable =
            sum(
                is.finite(
                    variables$
                        absolute_standardised_mean_difference
                )
            ),

        mean_absolute_standardised_mean_difference =

            .anon_utility_finite_mean(

                variables$
                    absolute_standardised_mean_difference
            ),

        mean_absolute_category_difference =

            .anon_utility_finite_mean(
                variables$mean_category_difference
            ),

        mean_absolute_missing_rate_difference =

            .anon_utility_finite_mean(
                missingness$absolute_difference
            ),

        all_compared_classes_preserved =
            all(
                variables$class_preserved[
                    compared
                ]
            ),

        all_compared_storage_preserved =
            all(
                variables$storage_preserved[
                    compared
                ]
            )
    )
}


#### 11. Complete Univariate Statistical Utility Assessment ####

.anon_assess_univariate_utility = function(
    original,
    synthetic,
    variables = NULL,
    types = NULL,
    config = .anon_utility_config()
) {

    .anon_validate_data(original)

    .anon_validate_data(synthetic)

    config = do.call(
        .anon_utility_config,
        config
    )

    variables =
        .anon_utility_selection(
            original = original,
            synthetic = synthetic,
            variables = variables
        )

    classification =
        .anon_detect_types(
            data = original,
            types = types
        )

    results = lapply(

        variables,

        function(variable) {

            .anon_utility_assess_variable(

                original =
                    original[[variable]],

                synthetic =
                    synthetic[[variable]],

                variable =
                    variable,

                details =
                    classification$details[[variable]],

                config =
                    config
            )
        }
    )

    variable_summary =

        .anon_utility_bind_results(
            results = results,
            component = "variable",
            template =
                .anon_utility_empty_variables()
        )

    numerical =

        .anon_utility_bind_results(
            results = results,
            component = "numerical",
            template =
                .anon_utility_empty_numeric()
        )

    categorical =

        .anon_utility_bind_results(
            results = results,
            component = "categorical",
            template =
                .anon_utility_empty_categorical()
        )

    missingness =

        .anon_utility_bind_results(
            results = results,
            component = "missingness",
            template =
                .anon_utility_empty_missingness()
        )

    summary =

        .anon_utility_univariate_summary(
            variables = variable_summary,
            missingness = missingness
        )

    status = if (
        length(variables) == 0L
    ) {

        "not_requested"

    } else if (
        summary$n_compared == 0L
    ) {

        "not_assessed"

    } else if (
        summary$n_compared < length(variables)
    ) {

        "partially_assessed"

    } else {

        "assessed"
    }

    structure(

        list(

            status =
                status,

            variables =
                variable_summary,

            numerical =
                numerical,

            categorical =
                categorical,

            missingness =
                missingness,

            summary =
                summary,

            counts = list(

                n_original =
                    nrow(original),

                n_synthetic =
                    nrow(synthetic),

                n_variables_requested =
                    length(variables),

                n_variables_compared =
                    summary$n_compared
            ),

            omitted = list(

                original_only =
                    setdiff(
                        names(original),
                        names(synthetic)
                    ),

                synthetic_only =
                    setdiff(
                        names(synthetic),
                        names(original)
                    )
            ),

            configuration =
                config,

            assessment = list(

                performed =
                    length(variables) > 0L,

                univariate_assessed =
                    summary$n_compared > 0L,

                multivariate_assessed =
                    FALSE,

                analytical_assessed =
                    FALSE,

                original_data_modified =
                    FALSE,

                synthetic_data_modified =
                    FALSE
            ),

            privacy = list(
                local_only = TRUE,
                differential_privacy = FALSE,
                guaranteed_anonymous = FALSE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_univariate_utility"
    )
}