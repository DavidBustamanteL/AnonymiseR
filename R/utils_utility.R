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


#### 12. Distributional Utility Configuration ####

.anon_utility_distribution_config = function(
    min_complete = 10L,
    max_categories = 50L,
    max_pairs = 10000L,
    weights = c(
        distributional = 0.40,
        dependence = 0.30,
        missingness = 0.20,
        missing_dependence = 0.10
    ),
    allow_partial_score = FALSE
) {

    .anon_validate_numeric(
        value = min_complete,
        argument = "min_complete",
        minimum = 2,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = max_categories,
        argument = "max_categories",
        minimum = 2,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = max_pairs,
        argument = "max_pairs",
        minimum = 1,
        integer = TRUE
    )

    .anon_validate_logical(
        value = allow_partial_score,
        argument = "allow_partial_score"
    )

    components = c(
        "distributional",
        "dependence",
        "missingness",
        "missing_dependence"
    )

    if (
        !is.numeric(weights) ||
        length(weights) != length(components) ||
        is.null(names(weights)) ||
        anyDuplicated(names(weights)) > 0L ||
        !setequal(names(weights), components) ||
        anyNA(weights) ||
        any(!is.finite(weights)) ||
        any(weights < 0) ||
        !is.finite(sum(weights)) ||
        sum(weights) <= 0
    ) {

        stop(
            "Utility weights must be non-negative named component weights with a positive total.",
            call. = FALSE
        )
    }

    weights =
        weights[components] /
        sum(weights)

    list(
        min_complete =
            as.integer(min_complete),

        max_categories =
            as.integer(max_categories),

        max_pairs =
            as.integer(max_pairs),

        weights =
            weights,

        allow_partial_score =
            allow_partial_score
    )
}


#### 13. Numerical Distributional Distance Measures ####

###### 13.1. Empirical Distribution Comparison ####

.anon_utility_empirical_distributions = function(
    original,
    synthetic
) {

    original =
        sort(
            .anon_utility_numeric_complete(
                original
            )
        )

    synthetic =
        sort(
            .anon_utility_numeric_complete(
                synthetic
            )
        )

    if (
        length(original) == 0L ||
        length(synthetic) == 0L
    ) {

        return(NULL)
    }

    support =
        sort(
            unique(
                c(
                    original,
                    synthetic
                )
            )
        )

    original_cdf =

        findInterval(
            support,
            original
        ) / length(original)

    synthetic_cdf =

        findInterval(
            support,
            synthetic
        ) / length(synthetic)

    list(

        support =
            support,

        original_cdf =
            original_cdf,

        synthetic_cdf =
            synthetic_cdf,

        n_original =
            length(original),

        n_synthetic =
            length(synthetic)
    )
}


###### 13.2. Kolmogorov-Smirnov Distance ####

.anon_utility_ks_distance = function(
    original,
    synthetic
) {

    distributions =
        .anon_utility_empirical_distributions(
            original,
            synthetic
        )

    if (is.null(distributions)) {

        return(NA_real_)
    }

    max(

        abs(

            distributions$original_cdf -
            distributions$synthetic_cdf
        )
    )
}


###### 13.3. Wasserstein Distance ####

.anon_utility_wasserstein_distance = function(
    original,
    synthetic
) {

    distributions =
        .anon_utility_empirical_distributions(
            original,
            synthetic
        )

    if (is.null(distributions)) {

        return(NA_real_)
    }

    support =
        distributions$support

    if (length(support) == 1L) {

        return(0)
    }

    differences = abs(

        distributions$original_cdf -
        distributions$synthetic_cdf
    )

    result = sum(

        diff(support) *

        differences[
            seq_len(
                length(support) - 1L
            )
        ]
    )

    if (!is.finite(result)) {

        return(NA_real_)
    }

    result
}


###### 13.4. Normalised Wasserstein Distance ####

.anon_utility_normalised_wasserstein = function(
    original,
    synthetic
) {

    original =
        .anon_utility_numeric_complete(
            original
        )

    synthetic =
        .anon_utility_numeric_complete(
            synthetic
        )

    if (
        length(original) == 0L ||
        length(synthetic) == 0L
    ) {

        return(NA_real_)
    }

    support_range =
        diff(
            range(
                c(
                    original,
                    synthetic
                )
            )
        )

    distance =
        .anon_utility_wasserstein_distance(
            original,
            synthetic
        )

    if (
        !is.finite(support_range) ||
        !is.finite(distance)
    ) {

        return(NA_real_)
    }

    if (support_range == 0) {

        return(0)
    }

    min(
        1,
        max(
            0,
            distance / support_range
        )
    )
}


#### 14. Categorical Distributional Distance Measures ####

###### 14.1. Probability Distribution Validation ####

.anon_utility_validate_probabilities = function(
    original,
    synthetic
) {

    if (
        !is.numeric(original) ||
        !is.numeric(synthetic) ||
        length(original) == 0L ||
        length(original) != length(synthetic) ||
        anyNA(original) ||
        anyNA(synthetic) ||
        any(!is.finite(original)) ||
        any(!is.finite(synthetic)) ||
        any(original < 0) ||
        any(synthetic < 0) ||
        abs(sum(original) - 1) > 1e-8 ||
        abs(sum(synthetic) - 1) > 1e-8
    ) {

        stop(
            "Distributional utility requires compatible probability vectors summing to one.",
            call. = FALSE
        )
    }

    invisible(TRUE)
}


###### 14.2. Total Variation Distance ####

.anon_utility_total_variation = function(
    original,
    synthetic
) {

    .anon_utility_validate_probabilities(
        original,
        synthetic
    )

    min(
        1,
        max(
            0,
            0.5 * sum(
                abs(original - synthetic)
            )
        )
    )
}


###### 14.3. Kullback-Leibler Divergence ####

.anon_utility_kl_divergence = function(
    original,
    reference
) {

    .anon_utility_validate_probabilities(
        original,
        reference
    )

    positive =
        original > 0

    if (
        any(
            reference[positive] == 0
        )
    ) {

        return(Inf)
    }

    sum(

        original[positive] *

        log2(

            original[positive] /
            reference[positive]
        )
    )
}


###### 14.4. Jensen-Shannon Divergence ####

.anon_utility_jensen_shannon = function(
    original,
    synthetic
) {

    .anon_utility_validate_probabilities(
        original,
        synthetic
    )

    mixture =
        (original + synthetic) / 2

    divergence =

        0.5 *
            .anon_utility_kl_divergence(
                original,
                mixture
            ) +

        0.5 *
            .anon_utility_kl_divergence(
                synthetic,
                mixture
            )

    min(
        1,
        max(
            0,
            divergence
        )
    )
}

#### 15. Individual Distributional Utility Assessment ####

###### 15.1. Empty Distributional Utility Table ####

.anon_utility_empty_distributional = function() {

    data.frame(
        variable = character(0),
        family = character(0),
        status = character(0),
        ks_distance = numeric(0),
        wasserstein_distance = numeric(0),
        normalised_wasserstein = numeric(0),
        total_variation = numeric(0),
        jensen_shannon = numeric(0),
        distribution_distance = numeric(0),
        stringsAsFactors = FALSE
    )
}


###### 15.2. Individual Distributional Comparison ####

.anon_utility_assess_distributional = function(
    original,
    synthetic,
    variable,
    family,
    status = "compared"
) {

    result = data.frame(

        variable =
            variable,

        family =
            family,

        status =
            status,

        ks_distance =
            NA_real_,

        wasserstein_distance =
            NA_real_,

        normalised_wasserstein =
            NA_real_,

        total_variation =
            NA_real_,

        jensen_shannon =
            NA_real_,

        distribution_distance =
            NA_real_,

        stringsAsFactors = FALSE
    )

    if (status != "compared") {

        return(result)
    }

    if (family == "numeric") {

        result$ks_distance =

            .anon_utility_ks_distance(
                original,
                synthetic
            )

        result$wasserstein_distance =

            .anon_utility_wasserstein_distance(
                original,
                synthetic
            )

        result$normalised_wasserstein =

            .anon_utility_normalised_wasserstein(
                original,
                synthetic
            )

        result$distribution_distance =

            .anon_utility_finite_mean(

                c(
                    result$ks_distance,
                    result$normalised_wasserstein
                )
            )
    }

    if (family == "categorical") {

        comparison =

            .anon_utility_compare_categorical(
                original = original,
                synthetic = synthetic,
                variable = variable
            )

        p =
            comparison$statistics$original_proportion

        q =
            comparison$statistics$synthetic_proportion

        if (
            length(p) > 0L &&
            all(is.finite(p)) &&
            all(is.finite(q))
        ) {

            result$total_variation =

                .anon_utility_total_variation(
                    p,
                    q
                )

            result$jensen_shannon =

                .anon_utility_jensen_shannon(
                    p,
                    q
                )

            result$distribution_distance =

                mean(

                    c(
                        result$total_variation,
                        result$jensen_shannon
                    )
                )
        }
    }

    if (
        !is.finite(
            result$distribution_distance
        )
    ) {

        result$status =
            "not_assessed"
    }

    result
}


###### 15.3. Dataset Distributional Utility Assessment ####

.anon_assess_distributional_utility = function(
    original,
    synthetic,
    univariate
) {

    variables =
        univariate$variables

    if (nrow(variables) == 0L) {

        return(
            .anon_utility_empty_distributional()
        )
    }

    eligible =

        variables$family %in%

        c(
            "numeric",
            "categorical"
        )

    variables =
        variables[
            eligible,
            ,
            drop = FALSE
        ]

    if (nrow(variables) == 0L) {

        return(
            .anon_utility_empty_distributional()
        )
    }

    rows = lapply(

        seq_len(nrow(variables)),

        function(i) {

            variable =
                variables$variable[i]

            .anon_utility_assess_distributional(

                original =
                    original[[variable]],

                synthetic =
                    synthetic[[variable]],

                variable =
                    variable,

                family =
                    variables$family[i],

                status =
                    variables$status[i]
            )
        }
    )

    result =
        do.call(rbind, rows)

    rownames(result) =
        NULL

    result
}


#### 16. Multivariate Association Measures ####

###### 16.1. Association Value Preparation ####

.anon_utility_association_values = function(
    x,
    family
) {

    if (family == "numeric") {

        result =
            .anon_utility_numeric_values(x)

        result[
            !is.finite(result)
        ] =
            NA_real_

        return(result)
    }

    result =
        as.character(x)

    if (
        identical(
            .anon_utility_categorical_family(x),
            "numeric"
        )
    ) {

        result[
            !is.finite(x)
        ] =
            NA_character_
    }

    result
}


###### 16.2. Pearson and Spearman Correlation ####

.anon_utility_correlation = function(
    x,
    y,
    method = "pearson",
    min_complete = 10L
) {

    .anon_validate_choice(
        value = method,
        choices = c("pearson", "spearman"),
        argument = "method"
    )

    valid =
        is.finite(x) &
            is.finite(y)

    x =
        x[valid]

    y =
        y[valid]

    if (
        length(x) < min_complete ||
        length(unique(x)) < 2L ||
        length(unique(y)) < 2L
    ) {

        return(NA_real_)
    }

    result =
        stats::cor(
            x,
            y,
            method = method
        )

    if (!is.finite(result)) {

        return(NA_real_)
    }

    result
}


###### 16.3. Bias-Corrected Cramer's V ####

.anon_utility_cramers_v = function(
    x,
    y,
    min_complete = 10L,
    max_categories = 50L
) {

    valid =
        !is.na(x) &
        !is.na(y)

    x =
        as.character(
            x[valid]
        )

    y =
        as.character(
            y[valid]
        )

    n =
        length(x)

    if (
        n < min_complete ||
        length(unique(x)) < 2L ||
        length(unique(y)) < 2L ||
        length(unique(x)) > max_categories ||
        length(unique(y)) > max_categories
    ) {

        return(NA_real_)
    }

    observed =
        table(
            x,
            y
        )

    r =
        nrow(observed)

    k =
        ncol(observed)

    expected =

        outer(
            rowSums(observed),
            colSums(observed)
        ) / n

    chi_squared = sum(

        (observed - expected)^2 /
            expected
    )

    phi_squared =
        chi_squared / n

    corrected_phi_squared = max(

        0,

        phi_squared -

        (
            (k - 1) *
            (r - 1)
        ) / (n - 1)
    )

    corrected_rows =

        r -
        (r - 1)^2 / (n - 1)

    corrected_columns =

        k -
        (k - 1)^2 / (n - 1)

    denominator = min(

        corrected_rows - 1,

        corrected_columns - 1
    )

    if (
        !is.finite(denominator) ||
        denominator <= 0
    ) {

        return(NA_real_)
    }

    min(
        1,
        sqrt(
            corrected_phi_squared /
                denominator
        )
    )
}


###### 16.4. Numerical-Categorical Correlation Ratio ####

.anon_utility_eta = function(
    numeric,
    categorical,
    min_complete = 10L,
    max_categories = 50L
) {

    valid =
        is.finite(numeric) &
        !is.na(categorical)

    numeric =
        numeric[valid]

    categorical =
        as.character(
            categorical[valid]
        )

    if (
        length(numeric) < min_complete ||
        length(unique(categorical)) < 2L ||
        length(unique(categorical)) > max_categories
    ) {

        return(NA_real_)
    }

    overall_mean =
        mean(numeric)

    group_means =
        stats::ave(
            numeric,
            categorical,
            FUN = mean
        )

    total =
        sum(
            (numeric - overall_mean)^2
        )

    between =
        sum(
            (group_means - overall_mean)^2
        )

    if (
        !is.finite(total) ||
        !is.finite(between) ||
        total <= 0
    ) {

        return(NA_real_)
    }

    sqrt(
        min(
            1,
            max(
                0,
                between / total
            )
        )
    )
}


###### 16.5. Association Measure Dispatch ####

.anon_utility_pair_associations = function(
    x,
    y,
    family_x,
    family_y,
    config
) {

    x =
        .anon_utility_association_values(
            x,
            family_x
        )

    y =
        .anon_utility_association_values(
            y,
            family_y
        )

    valid =
        !is.na(x) &
        !is.na(y)

    if (
        family_x == "numeric" &&
        family_y == "numeric"
    ) {

        values = c(

            pearson =
                .anon_utility_correlation(
                    x,
                    y,
                    method = "pearson",
                    min_complete =
                        config$min_complete
                ),

            spearman =
                .anon_utility_correlation(
                    x,
                    y,
                    method = "spearman",
                    min_complete =
                        config$min_complete
                )
        )

    } else if (
        family_x == "categorical" &&
        family_y == "categorical"
    ) {

        values = c(

            cramers_v =
                .anon_utility_cramers_v(
                    x,
                    y,
                    min_complete =
                        config$min_complete,

                    max_categories =
                        config$max_categories
                )
        )

    } else {

        if (family_x == "numeric") {

            numeric =
                x

            categorical =
                y

        } else {

            numeric =
                y

            categorical =
                x
        }

        values = c(

            eta =
                .anon_utility_eta(
                    numeric,
                    categorical,
                    min_complete =
                        config$min_complete,

                    max_categories =
                        config$max_categories
                )
        )
    }

    list(

        values =
            values,

        n_complete =
            sum(valid)
    )
}


#### 17. Multivariate Statistical Utility Assessment ####

###### 17.1. Empty Multivariate Utility Table ####

.anon_utility_empty_associations = function() {

    data.frame(
        pair_id = integer(0),
        variable_1 = character(0),
        variable_2 = character(0),
        measure = character(0),
        n_original_complete = integer(0),
        n_synthetic_complete = integer(0),
        original = numeric(0),
        synthetic = numeric(0),
        difference = numeric(0),
        absolute_difference = numeric(0),
        normalised_difference = numeric(0),
        status = character(0),
        stringsAsFactors = FALSE
    )
}


###### 17.2. Individual Association Utility Comparison ####

.anon_utility_compare_associations = function(
    original,
    synthetic,
    variable_1,
    variable_2,
    family_1,
    family_2,
    pair_id,
    config
) {

    original_association =

        .anon_utility_pair_associations(
            x = original[[variable_1]],
            y = original[[variable_2]],
            family_x = family_1,
            family_y = family_2,
            config = config
        )

    synthetic_association =

        .anon_utility_pair_associations(
            x = synthetic[[variable_1]],
            y = synthetic[[variable_2]],
            family_x = family_1,
            family_y = family_2,
            config = config
        )

    measures =
        names(
            original_association$values
        )

    differences =

        unname(
            synthetic_association$values -
            original_association$values
        )

    maximum_difference = ifelse(

        measures %in%
            c("pearson", "spearman"),

        2,

        1
    )

    normalised =
        abs(differences) /
        maximum_difference

    data.frame(

        pair_id =
            pair_id,

        variable_1 =
            variable_1,

        variable_2 =
            variable_2,

        measure =
            measures,

        n_original_complete =
            original_association$n_complete,

        n_synthetic_complete =
            synthetic_association$n_complete,

        original =
            unname(
                original_association$values
            ),

        synthetic =
            unname(
                synthetic_association$values
            ),

        difference =
            differences,

        absolute_difference =
            abs(differences),

        normalised_difference =
            normalised,

        status = ifelse(
            is.finite(normalised),
            "compared",
            "not_assessed"
        ),

        stringsAsFactors = FALSE
    )
}


###### 17.3. Multivariate Association Utility Summary ####

.anon_utility_association_summary = function(
    pairwise,
    n_pairs_possible
) {

    pair_distances =
        numeric(0)

    if (nrow(pairwise) > 0L) {

        pair_distances =

            vapply(

                split(
                    pairwise$normalised_difference,
                    pairwise$pair_id
                ),

                .anon_utility_finite_mean,

                numeric(1)
            )
    }

    list(

        n_pairs_possible =
            n_pairs_possible,

        n_pairs_compared =
            sum(
                is.finite(pair_distances)
            ),

        n_measures_compared =
            sum(
                is.finite(
                    pairwise$normalised_difference
                )
            ),

        mean_normalised_difference =

            .anon_utility_finite_mean(
                pair_distances
            ),

        pearson_mae =

            .anon_utility_finite_mean(

                pairwise$absolute_difference[
                    pairwise$measure == "pearson"
                ]
            ),

        spearman_mae =

            .anon_utility_finite_mean(

                pairwise$absolute_difference[
                    pairwise$measure == "spearman"
                ]
            ),

        cramers_v_mae =

            .anon_utility_finite_mean(

                pairwise$absolute_difference[
                    pairwise$measure == "cramers_v"
                ]
            ),

        eta_mae =

            .anon_utility_finite_mean(

                pairwise$absolute_difference[
                    pairwise$measure == "eta"
                ]
            )
    )
}


###### 17.4. Complete Multivariate Statistical Utility ####

.anon_assess_multivariate_utility = function(
    original,
    synthetic,
    univariate,
    config = .anon_utility_distribution_config()
) {

    variables =
        univariate$variables

    variables =
        variables[
            variables$status == "compared",
            ,
            drop = FALSE
        ]

    n_variables =
        nrow(variables)

    n_pairs_possible =
        choose(
            n_variables,
            2
        )

    pairwise =
        .anon_utility_empty_associations()

    status =
        "not_requested"

    if (
        n_pairs_possible > config$max_pairs
    ) {

        status =
            "too_many_pairs"

    } else if (
        n_pairs_possible > 0
    ) {

        pairs =
            utils::combn(
                seq_len(n_variables),
                2,
                simplify = FALSE
            )

        results = lapply(

            seq_along(pairs),

            function(i) {

                pair =
                    pairs[[i]]

                .anon_utility_compare_associations(

                    original =
                        original,

                    synthetic =
                        synthetic,

                    variable_1 =
                        variables$variable[pair[1]],

                    variable_2 =
                        variables$variable[pair[2]],

                    family_1 =
                        variables$family[pair[1]],

                    family_2 =
                        variables$family[pair[2]],

                    pair_id =
                        i,

                    config =
                        config
                )
            }
        )

        pairwise =
            do.call(
                rbind,
                results
            )

        rownames(pairwise) =
            NULL

        status = if (

            any(
                pairwise$status == "compared"
            )

        ) {

            "assessed"

        } else {

            "not_assessed"
        }
    }

    structure(

        list(

            status =
                status,

            pairwise =
                pairwise,

            summary =

                .anon_utility_association_summary(
                    pairwise,
                    n_pairs_possible
                ),

            privacy = list(
                local_only = TRUE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_multivariate_utility"
    )
}


#### 18. Missingness Dependency Utility Integration ####

###### 18.1. Missingness Dependency Distance ####

.anon_utility_missing_dependence_distance = function(
    assessment
) {

    if (is.null(assessment)) {

        return(NA_real_)
    }

    pairwise =
        assessment$pairwise

    if (nrow(pairwise) == 0L) {

        return(NA_real_)
    }

    distances = cbind(

        phi =
            abs(
                pairwise$phi_difference
            ) / 2,

        joint =
            abs(
                pairwise$joint_missing_difference
            )
    )

    pair_distances = apply(

        distances,
        MARGIN = 1,
        FUN =
            .anon_utility_finite_mean
    )

    .anon_utility_finite_mean(
        pair_distances
    )
}


###### 18.2. Complete Missingness Dependency Utility ####

.anon_utility_assess_missing_dependence = function(
    original,
    synthetic,
    univariate,
    utility_config,
    distribution_config
) {

    variables =
        univariate$variables

    selected =

        variables$family %in%
            c(
                "numeric",
                "categorical"
            ) &

        variables$status %in%
            c(
                "compared",
                "insufficient_observations"
            )

    variables =
        variables$variable[selected]

    n_pairs_possible =
        choose(
            length(variables),
            2
        )

    if (
        n_pairs_possible >
            distribution_config$max_pairs
    ) {

        return(

            list(
                status = "too_many_pairs",
                assessment = NULL,
                distance = NA_real_,
                n_pairs_possible = n_pairs_possible
            )
        )
    }

    if (length(variables) < 2L) {

        return(

            list(
                status = "not_requested",
                assessment = NULL,
                distance = NA_real_,
                n_pairs_possible = n_pairs_possible
            )
        )
    }

    assessment =

        .anon_assess_missingness_dependence(

            original =
                original,

            synthetic =
                synthetic,

            variables =
                variables,

            config =
                .anon_missing_generation_config(

                    infinite_as_missing =
                        utility_config$infinite_as_missing
                )
        )

    list(

        status =
            "assessed",

        assessment =
            assessment,

        distance =
            .anon_utility_missing_dependence_distance(
                assessment
            ),

        n_pairs_possible =
            n_pairs_possible
    )
}


#### 19. Overall Statistical Utility Score ####

###### 19.1. Utility Component Distance Validation ####

.anon_utility_validate_distances = function(
    distances,
    weights
) {

    if (
        !is.numeric(distances) ||
        length(distances) != length(weights) ||
        is.null(names(distances)) ||
        anyDuplicated(names(distances)) > 0L ||
        !setequal(
            names(distances),
            names(weights)
        )
    ) {

        stop(
            "Utility distances require compatible named components.",
            call. = FALSE
        )
    }

    available =
        !is.na(distances)

    if (

        any(

            !is.finite(
                distances[available]
            )
        ) ||

        any(
            distances[available] < 0
        ) ||

        any(
            distances[available] > 1
        )
    ) {

        stop(
            "Available utility distances must lie between zero and one.",
            call. = FALSE
        )
    }

    invisible(TRUE)
}


###### 19.2. Weighted Utility Score ####

.anon_utility_overall_score = function(
    distances,
    config = .anon_utility_distribution_config()
) {

    config = do.call(
        .anon_utility_distribution_config,
        config
    )

    weights =
        config$weights

    .anon_utility_validate_distances(
        distances,
        weights
    )

    distances =
        distances[names(weights)]

    available =
        is.finite(distances)

    required =
        weights > 0

    usable =
        available &
        required

    coverage =
        sum(
            weights[usable]
        )

    complete =
        all(
            available[required]
        )

    effective_weights =
        rep(
            0,
            length(weights)
        )

    names(effective_weights) =
        names(weights)

    score =
        NA_real_

    status =
        "unavailable"

    if (
        coverage > 0 &&
        (
            complete ||
            config$allow_partial_score
        )
    ) {

        effective_weights[usable] =

            weights[usable] /
            coverage

        distance = sum(

            distances[usable] *

            effective_weights[usable]
        )

        score =

            100 *
            (
                1 - distance
            )

        score =
            min(
                100,
                max(0, score)
            )

        status = if (complete) {

            "complete"

        } else {

            "partial"
        }
    }

    components = data.frame(

        component =
            names(weights),

        distance =
            unname(distances),

        component_score =
            100 *
            (
                1 - unname(distances)
            ),

        weight =
            unname(weights),

        effective_weight =
            unname(effective_weights),

        available =
            unname(available),

        stringsAsFactors = FALSE
    )

    list(

        score =
            score,

        status =
            status,

        complete =
            complete,

        weight_coverage =
            coverage,

        components =
            components,

        partial_score_allowed =
            config$allow_partial_score
    )
}


#### 20. Complete Statistical Utility Assessment ####

.anon_assess_statistical_utility = function(
    original,
    synthetic,
    variables = NULL,
    types = NULL,
    config = .anon_utility_config(),
    distribution_config =
        .anon_utility_distribution_config(),
    models = NULL,
    analytical_config =
        .anon_utility_analytical_config()
) {

    .anon_validate_data(original)

    .anon_validate_data(synthetic)

    config = do.call(
        .anon_utility_config,
        config
    )

    distribution_config = do.call(
        .anon_utility_distribution_config,
        distribution_config
    )

    univariate =

        .anon_assess_univariate_utility(
            original = original,
            synthetic = synthetic,
            variables = variables,
            types = types,
            config = config
        )

    distributional =

        .anon_assess_distributional_utility(
            original = original,
            synthetic = synthetic,
            univariate = univariate
        )

    multivariate =

        .anon_assess_multivariate_utility(
            original = original,
            synthetic = synthetic,
            univariate = univariate,

            config =
                distribution_config
        )

    missing_dependence =

        .anon_utility_assess_missing_dependence(
            original = original,
            synthetic = synthetic,
            univariate = univariate,

            utility_config =
                config,

            distribution_config =
                distribution_config
        )

    distances = c(

        distributional =

            .anon_utility_finite_mean(

                distributional$
                    distribution_distance
            ),

        dependence =

            multivariate$
                summary$
                mean_normalised_difference,

        missingness =

            univariate$
                summary$
                mean_absolute_missing_rate_difference,

        missing_dependence =

            missing_dependence$
                distance
    )

    overall =

        .anon_utility_overall_score(
            distances = distances,
            config = distribution_config
        )

    analytical =
        NULL

    if (!is.null(models)) {

        analytical =

            .anon_assess_analytical_utility(
                original = original,
                synthetic = synthetic,
                models = models,
                config = analytical_config
            )
    }

    distributional_summary = list(

        n_variables =
            nrow(distributional),

        n_compared =
            sum(

                is.finite(
                    distributional$distribution_distance
                )
            ),

        mean_ks_distance =

            .anon_utility_finite_mean(
                distributional$ks_distance
            ),

        mean_normalised_wasserstein =

            .anon_utility_finite_mean(

                distributional$
                    normalised_wasserstein
            ),

        mean_total_variation =

            .anon_utility_finite_mean(
                distributional$total_variation
            ),

        mean_jensen_shannon =

            .anon_utility_finite_mean(
                distributional$jensen_shannon
            ),

        mean_distribution_distance =

            distances[["distributional"]]
    )

    status =
        univariate$status

    if (

        status == "assessed" &&

        (
            multivariate$status == "too_many_pairs" ||
            missing_dependence$status == "too_many_pairs" ||
            distributional_summary$n_compared <
                distributional_summary$n_variables ||
            multivariate$summary$n_pairs_compared <
                multivariate$summary$n_pairs_possible
        )
    ) {

        status =
            "partially_assessed"
    }

    if (
        !is.null(analytical) &&
        status == "assessed" &&
        analytical$status %in%
            c(
                "partially_assessed",
                "not_assessed"
            )
    ) {

        status =
            "partially_assessed"
    }

    structure(

        list(

            status =
                status,

            univariate =
                univariate,

            distributional =
                distributional,

            multivariate =
                multivariate,

            missing_dependence =
                missing_dependence,

            analytical =
                analytical,

            overall =
                overall,

            summary = list(

                univariate =
                    univariate$summary,

                distributional =
                    distributional_summary,

                multivariate =
                    multivariate$summary,

                analytical = if (
                    !is.null(analytical)
                ) {

                    analytical$summary

                } else {

                    NULL
                },

                overall_score =
                    overall$score,

                score_status =
                    overall$status,

                score_weight_coverage =
                    overall$weight_coverage
            ),

            assessment = list(

                performed =
                    univariate$assessment$performed ||
                    (
                        !is.null(analytical) &&
                        analytical$assessment$performed
                    ),

                univariate_assessed =
                    univariate$assessment$univariate_assessed,

                distributional_assessed =
                    distributional_summary$n_compared > 0L,

                multivariate_assessed =
                    multivariate$summary$n_pairs_compared > 0L,

                missing_dependence_assessed =
                    !is.null(
                        missing_dependence$assessment
                    ),

                analytical_assessed =

                    !is.null(analytical) &&

                    analytical$
                        assessment$
                        analytical_assessed,

                overall_score_available =
                    is.finite(overall$score)
            ),

            configuration = list(

                univariate =
                    config,

                distributional =
                    distribution_config,

                analytical = if (
                    !is.null(analytical)
                ) {

                    analytical$configuration

                } else {

                    NULL
                }
            ),

            privacy = list(
                local_only = TRUE,
                differential_privacy = FALSE,
                guaranteed_anonymous = FALSE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_statistical_utility"
    )
}


#### 21. Analytical Utility Configuration ####

.anon_utility_analytical_config = function(
    conf_level = 0.95,
    min_complete = 30L,
    sign_tolerance = 1e-8,
    assess_prediction = TRUE
) {

    .anon_validate_numeric(
        value = conf_level,
        argument = "conf_level",
        minimum = .Machine$double.eps,
        maximum = 1 - .Machine$double.eps
    )

    .anon_validate_numeric(
        value = min_complete,
        argument = "min_complete",
        minimum = 5,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = sign_tolerance,
        argument = "sign_tolerance",
        minimum = 0
    )

    .anon_validate_logical(
        value = assess_prediction,
        argument = "assess_prediction"
    )

    list(
        conf_level = conf_level,
        min_complete = as.integer(min_complete),
        sign_tolerance = sign_tolerance,
        assess_prediction = assess_prediction
    )
}


#### 22. EconR Backend Management ####

###### 22.1. Supported Analytical Models ####

.anon_utility_analytical_models = function() {

    c(
        "lm",
        "logit",
        "probit"
    )
}


###### 22.2. EconR Availability ####

.anon_utility_econr_available = function() {

    requireNamespace(
        "EconR",
        quietly = TRUE
    )
}


###### 22.3. EconR Backend Validation ####

.anon_utility_require_econr = function() {

    if (
        !.anon_utility_econr_available()
    ) {

        stop(
            paste0(
                "Analytical utility assessment requires EconR. ",
                "Install EconR before requesting econometric utility assessment."
            ),
            call. = FALSE
        )
    }

    invisible(TRUE)
}


#### 23. Analytical Model Specification ####

###### 23.1. Individual Model Validation ####

.anon_utility_validate_analytical_model = function(
    specification
) {

    allowed = c(
        "formula",
        "model",
        "vcov",
        "event"
    )

    .anon_constraints_named_list(
        specification,
        "model specification"
    )

    if (
        !all(names(specification) %in% allowed)
    ) {

        stop(
            "Unknown analytical model specification field.",
            call. = FALSE
        )
    }

    formula =
        specification$formula

    if (
        !inherits(formula, "formula") ||
        length(formula) != 3L ||
        !is.name(formula[[2L]])
    ) {

        stop(
            "Analytical models require a two-sided formula with a single response variable.",
            call. = FALSE
        )
    }

    .anon_validate_choice(
        value = specification$model,
        choices = .anon_utility_analytical_models(),
        argument = "model"
    )

    if (!is.null(specification$vcov)) {

        if (
            !is.character(specification$vcov) ||
            length(specification$vcov) != 1L ||
            is.na(specification$vcov)
        ) {

            stop(
                "vcov must be a single covariance specification.",
                call. = FALSE
            )
        }
    }

    if (!is.null(specification$event)) {

        if (
            !is.character(specification$event) ||
            length(specification$event) != 1L ||
            is.na(specification$event)
        ) {

            stop(
                "event must identify one response category.",
                call. = FALSE
            )
        }
    }

    invisible(TRUE)
}


###### 23.2. Complete Analytical Model Validation ####

.anon_utility_validate_analytical_models = function(
    models
) {

    .anon_constraints_named_list(
        models,
        "models"
    )

    for (specification in models) {

        .anon_utility_validate_analytical_model(
            specification
        )
    }

    invisible(TRUE)
}


#### 24. Analytical Data Preparation ####

###### 24.1. Formula Variable Validation ####

.anon_utility_analytical_variables = function(
    formula,
    original,
    synthetic
) {

    variables =
        all.vars(formula)

    unavailable = setdiff(

        variables,

        intersect(
            names(original),
            names(synthetic)
        )
    )

    if (length(unavailable) > 0L) {

        stop(
            paste0(
                "Analytical model variables are unavailable: ",
                paste(unavailable, collapse = ", "),
                "."
            ),
            call. = FALSE
        )
    }

    variables
}


###### 24.2. Binary Response Preparation ####

.anon_utility_prepare_binary_response = function(
    original,
    synthetic,
    event = NULL
) {

    if (
        is.numeric(original) ||
        is.logical(original)
    ) {

        if (
            !is.numeric(synthetic) &&
            !is.logical(synthetic)
        ) {

            stop(
                "Incompatible binary response types.",
                call. = FALSE
            )
        }

        valid_original =
            original[!is.na(original)]

        valid_synthetic =
            synthetic[!is.na(synthetic)]

        if (
            !all(valid_original %in% c(0, 1)) ||
            !all(valid_synthetic %in% c(0, 1))
        ) {

            stop(
                "Numerical binary responses must contain zero and one.",
                call. = FALSE
            )
        }

        return(

            list(
                original = as.integer(original),
                synthetic = as.integer(synthetic),
                event = "1"
            )
        )
    }

    if (
        !(is.factor(original) || is.character(original)) ||
        !(is.factor(synthetic) || is.character(synthetic))
    ) {

        stop(
            "Unsupported binary response type.",
            call. = FALSE
        )
    }

    labels = unique(
        as.character(
            original[!is.na(original)]
        )
    )

    if (
        length(labels) != 2L ||
        is.null(event) ||
        !event %in% labels
    ) {

        stop(
            "Categorical binary responses require two categories and an explicit event.",
            call. = FALSE
        )
    }

    if (
        !all(

            as.character(
                synthetic[!is.na(synthetic)]
            ) %in% labels
        )
    ) {

        stop(
            "Synthetic binary response contains unknown categories.",
            call. = FALSE
        )
    }

    list(

        original =
            as.integer(
                as.character(original) == event
            ),

        synthetic =
            as.integer(
                as.character(synthetic) == event
            ),

        event =
            event
    )
}


###### 24.3. Categorical Predictor Harmonisation ####

.anon_utility_harmonise_predictor = function(
    original,
    synthetic
) {

    if (
        is.factor(original) ||
        is.character(original)
    ) {

        if (
            !is.factor(synthetic) &&
            !is.character(synthetic)
        ) {

            stop(
                "Incompatible categorical predictor types.",
                call. = FALSE
            )
        }

        observed =
            unique(
                as.character(
                    original[!is.na(original)]
                )
            )

        levels = if (is.factor(original)) {

            intersect(
                levels(original),
                observed
            )

        } else {

            sort(observed)
        }

        synthetic_observed =
            unique(
                as.character(
                    synthetic[!is.na(synthetic)]
                )
            )

        if (
            !all(synthetic_observed %in% levels)
        ) {

            stop(
                "Synthetic predictor contains unknown categories.",
                call. = FALSE
            )
        }

        return(

            list(

                original =
                    factor(
                        as.character(original),
                        levels = levels,
                        ordered = is.ordered(original)
                    ),

                synthetic =
                    factor(
                        as.character(synthetic),
                        levels = levels,
                        ordered = is.ordered(original)
                    )
            )
        )
    }

    if (
        is.logical(original) &&
        is.logical(synthetic)
    ) {

        return(

            list(
                original = original,
                synthetic = synthetic
            )
        )
    }

    if (
        is.numeric(original) &&
        is.numeric(synthetic) &&
        !is.complex(original) &&
        !is.complex(synthetic)
    ) {

        return(

            list(
                original = original,
                synthetic = synthetic
            )
        )
    }

    stop(
        "Incompatible analytical predictor types.",
        call. = FALSE
    )
}


###### 24.4. Complete Analytical Observation Selection ####

.anon_utility_analytical_complete = function(
    formula,
    data
) {

    frame =
        suppressWarnings(

            stats::model.frame(
                formula = formula,
                data = data,
                na.action = stats::na.pass,
                drop.unused.levels = FALSE
            )
        )

    valid =
        stats::complete.cases(frame)

    for (variable in names(frame)) {

        x =
            frame[[variable]]

        if (is.numeric(x)) {

            finite = is.finite(x)

            if (is.matrix(finite)) {

                finite =
                    rowSums(!finite) == 0L
            }

            valid =
                valid & finite
        }
    }

    data[
        valid,
        ,
        drop = FALSE
    ]
}


###### 24.5. Complete Analytical Data Preparation ####

.anon_utility_prepare_analytical_data = function(
    original,
    synthetic,
    specification,
    config = .anon_utility_analytical_config()
) {

    .anon_utility_validate_analytical_model(
        specification
    )

    formula =
        specification$formula

    model =
        specification$model

    variables =
        .anon_utility_analytical_variables(
            formula,
            original,
            synthetic
        )

    response =
        as.character(formula[[2L]])

    original =
        as.data.frame(
            original[, variables, drop = FALSE]
        )

    synthetic =
        as.data.frame(
            synthetic[, variables, drop = FALSE]
        )

    n_original =
        nrow(original)

    n_synthetic =
        nrow(synthetic)

    event = NULL

    if (model %in% c("logit", "probit")) {

        binary =
            .anon_utility_prepare_binary_response(
                original = original[[response]],
                synthetic = synthetic[[response]],
                event = specification$event
            )

        original[[response]] =
            binary$original

        synthetic[[response]] =
            binary$synthetic

        event =
            binary$event

    } else {

        if (
            !is.numeric(original[[response]]) ||
            !is.numeric(synthetic[[response]])
        ) {

            stop(
                "Linear models require numerical response variables.",
                call. = FALSE
            )
        }
    }

    predictors =
        setdiff(
            variables,
            response
        )

    for (variable in predictors) {

        harmonised =
            .anon_utility_harmonise_predictor(
                original[[variable]],
                synthetic[[variable]]
            )

        original[[variable]] =
            harmonised$original

        synthetic[[variable]] =
            harmonised$synthetic
    }

    original =
        .anon_utility_analytical_complete(
            formula,
            original
        )

    synthetic =
        .anon_utility_analytical_complete(
            formula,
            synthetic
        )

    if (
        nrow(original) < config$min_complete ||
        nrow(synthetic) < config$min_complete
    ) {

        stop(
            "Insufficient complete observations for analytical utility assessment.",
            call. = FALSE
        )
    }

    # Require comparable categorical support and reference levels.

    for (variable in predictors) {

        if (is.factor(original[[variable]])) {

            original_levels = levels(
                droplevels(original[[variable]])
            )

            synthetic_levels = levels(
                droplevels(synthetic[[variable]])
            )

            if (
                !identical(
                    original_levels,
                    synthetic_levels
                )
            ) {

                stop(
                    paste0(
                        "Categorical predictor support differs: ",
                        variable,
                        "."
                    ),
                    call. = FALSE
                )
            }

            original[[variable]] =
                droplevels(original[[variable]])

            synthetic[[variable]] =
                droplevels(synthetic[[variable]])
        }
    }

    if (model %in% c("logit", "probit")) {

        if (
            length(unique(original[[response]])) != 2L ||
            length(unique(synthetic[[response]])) != 2L
        ) {

            stop(
                "Both binary outcomes must be observed in each estimation sample.",
                call. = FALSE
            )
        }
    }

    list(
        original = original,
        synthetic = synthetic,
        response = response,
        event = event,
        formula = formula,
        model = model,

        n_original =
            n_original,

        n_synthetic =
            n_synthetic,

        n_original_complete =
            nrow(original),

        n_synthetic_complete =
            nrow(synthetic)
    )
}


#### 25. EconR Analytical Model Estimation ####

###### 25.1. Econometric Estimation Dispatch ####

.anon_utility_fit_econr = function(
    data,
    specification
) {

    .anon_utility_require_econr()

    arguments = list(
        formula = specification$formula,
        data = data
    )

    if (!is.null(specification$vcov)) {

        arguments$vcov =
            specification$vcov
    }

    model =
        specification$model

    if (model == "lm") {

        estimator =
            EconR::econ_lm

    } else {

        estimator =
            EconR::econ_binary

        arguments$link =
            model
    }

    fit = withCallingHandlers(

        do.call(
            estimator,
            arguments
        ),

        warning = function(w) {

            stop(
                paste0(
                    "EconR estimation warning: ",
                    conditionMessage(w)
                ),
                call. = FALSE
            )
        }
    )

    if (identical(fit$converged, FALSE)) {

        stop(
            "EconR model did not converge.",
            call. = FALSE
        )
    }

    fit
}


###### 25.2. Econometric Coefficient Extraction ####

.anon_utility_extract_coefficients = function(
    fit,
    conf_level = 0.95
) {

    coefficients =
        stats::coef(fit)

    covariance =
        stats::vcov(fit)

    if (
        !is.numeric(coefficients) ||
        is.null(names(coefficients)) ||
        anyDuplicated(names(coefficients)) > 0L ||
        !is.matrix(covariance) ||
        nrow(covariance) != ncol(covariance)
    ) {

        stop(
            "Unsupported EconR coefficient or covariance structure.",
            call. = FALSE
        )
    }

    variances =
        diag(covariance)

    if (is.null(names(variances))) {

        if (
            length(variances) !=
                length(coefficients)
        ) {

            stop(
                "Coefficient and covariance dimensions differ.",
                call. = FALSE
            )
        }

        names(variances) =
            names(coefficients)
    }

    variances =
        variances[names(coefficients)]

    variances[
        !is.finite(variances) |
        variances < 0
    ] =
        NA_real_

    standard_errors =
        sqrt(variances)

    critical =
        stats::qnorm(
            (1 + conf_level) / 2
        )

    data.frame(

        term =
            names(coefficients),

        estimate =
            unname(coefficients),

        std_error =
            unname(standard_errors),

        conf_low =
            unname(
                coefficients -
                    critical * standard_errors
            ),

        conf_high =
            unname(
                coefficients +
                    critical * standard_errors
            ),

        stringsAsFactors = FALSE
    )
}


#### 26. Econometric Coefficient Utility ####

###### 26.1. Sample Size Normalised Standard Errors ####

.anon_utility_normalise_standard_error = function(
    std_error,
    n_original,
    n_synthetic
) {

    if (
        n_original <= 0 ||
        n_synthetic <= 0
    ) {

        return(
            rep(
                NA_real_,
                length(std_error)
            )
        )
    }

    std_error *
        sqrt(
            n_synthetic /
                n_original
        )
}


###### 26.2. Coefficient Direction ####

.anon_utility_coefficient_direction = function(
    x,
    tolerance = 1e-8
) {

    result =
        sign(x)

    result[
        !is.na(x) &
            abs(x) <= tolerance
    ] =
        0

    result
}


###### 26.3. Confidence Interval Overlap ####

.anon_utility_interval_overlap = function(
    lower_original,
    upper_original,
    lower_synthetic,
    upper_synthetic
) {

    pmax(

        0,

        pmin(
            upper_original,
            upper_synthetic
        ) -

        pmax(
            lower_original,
            lower_synthetic
        )
    )
}


###### 26.4. Econometric Coefficient Comparison ####

.anon_utility_compare_coefficients = function(
    original,
    synthetic,
    n_original,
    n_synthetic,
    config = .anon_utility_analytical_config()
) {

    terms =
        union(
            original$term,
            synthetic$term
        )

    i =
        match(
            terms,
            original$term
        )

    j =
        match(
            terms,
            synthetic$term
        )

    beta_original =
        original$estimate[i]

    beta_synthetic =
        synthetic$estimate[j]

    se_original =
        original$std_error[i]

    se_synthetic =
        synthetic$std_error[j]

    se_normalised =

        .anon_utility_normalise_standard_error(
            std_error = se_synthetic,
            n_original = n_original,
            n_synthetic = n_synthetic
        )

    difference =
        beta_synthetic -
        beta_original

    comparable =
        is.finite(beta_original) &
        is.finite(beta_synthetic)

    same_sign =

        .anon_utility_coefficient_direction(
            beta_original,
            config$sign_tolerance
        ) ==

        .anon_utility_coefficient_direction(
            beta_synthetic,
            config$sign_tolerance
        )

    same_sign[!comparable] =
        NA

    conf_overlap =

        .anon_utility_interval_overlap(
            lower_original = original$conf_low[i],
            upper_original = original$conf_high[i],
            lower_synthetic = synthetic$conf_low[j],
            upper_synthetic = synthetic$conf_high[j]
        )

    data.frame(

        term =
            terms,

        original_estimate =
            beta_original,

        synthetic_estimate =
            beta_synthetic,

        difference =
            difference,

        absolute_difference =
            abs(difference),

        relative_difference =

            .anon_utility_relative_difference(
                beta_original,
                beta_synthetic
            ),

        same_direction =
            same_sign,

        original_std_error =
            se_original,

        synthetic_std_error =
            se_synthetic,

        synthetic_std_error_normalised =
            se_normalised,

        standard_error_difference =
            se_synthetic -
            se_original,

        normalised_standard_error_difference =
            se_normalised -
            se_original,

        original_conf_low =
            original$conf_low[i],

        original_conf_high =
            original$conf_high[i],

        synthetic_conf_low =
            synthetic$conf_low[j],

        synthetic_conf_high =
            synthetic$conf_high[j],

        confidence_interval_overlap =
            conf_overlap,

        intervals_intersect =

            pmin(
                original$conf_high[i],
                synthetic$conf_high[j]
            ) >=

            pmax(
                original$conf_low[i],
                synthetic$conf_low[j]
            ),

        status = ifelse(
            comparable,
            "compared",
            "not_comparable"
        ),

        stringsAsFactors = FALSE
    )
}


#### 27. Analytical Predictive Utility ####

###### 27.1. EconR Prediction Dispatch ####

.anon_utility_econr_predict = function(
    fit,
    data,
    model
) {

    result = tryCatch(

        {

            if (model == "lm") {

                stats::predict(
                    fit,
                    newdata = data
                )

            } else {

                stats::predict(
                    fit,
                    newdata = data,
                    type = "response"
                )
            }
        },

        error = function(e) {

            NULL
        }
    )

    if (
        is.null(result) ||
        !is.numeric(result) ||
        length(result) != nrow(data)
    ) {

        return(
            rep(
                NA_real_,
                nrow(data)
            )
        )
    }

    as.numeric(result)
}


###### 27.2. Linear Predictive Utility ####

.anon_utility_linear_prediction_metrics = function(
    observed,
    predicted
) {

    valid =
        is.finite(observed) &
        is.finite(predicted)

    observed =
        observed[valid]

    predicted =
        predicted[valid]

    if (length(observed) == 0L) {

        return(

            c(
                n = 0,
                rmse = NA_real_,
                mae = NA_real_,
                r_squared = NA_real_
            )
        )
    }

    residuals =
        observed - predicted

    total =
        sum(
            (observed - mean(observed))^2
        )

    residual_sum =
        sum(residuals^2)

    c(

        n =
            length(observed),

        rmse =
            sqrt(
                mean(residuals^2)
            ),

        mae =
            mean(
                abs(residuals)
            ),

        r_squared = if (total > 0) {

            1 -
                residual_sum / total

        } else {

            NA_real_
        }
    )
}


###### 27.3. Binary Predictive Utility ####

.anon_utility_binary_prediction_metrics = function(
    observed,
    predicted
) {

    valid =

        !is.na(observed) &
        observed %in% c(0, 1) &

        is.finite(predicted) &
        predicted >= 0 &
        predicted <= 1

    observed =
        observed[valid]

    predicted =
        predicted[valid]

    if (length(observed) == 0L) {

        return(

            c(
                n = 0,
                brier = NA_real_,
                log_loss = NA_real_,
                accuracy = NA_real_,
                pseudo_r_squared = NA_real_
            )
        )
    }

    epsilon =
        1e-15

    probability =
        pmin(
            1 - epsilon,
            pmax(epsilon, predicted)
        )

    log_loss = -mean(

        observed * log(probability) +

        (1 - observed) *
            log(1 - probability)
    )

    baseline =
        mean(observed)

    null_loss = if (
        baseline > 0 &&
        baseline < 1
    ) {

        -(
            baseline * log(baseline) +

            (1 - baseline) *
                log(1 - baseline)
        )

    } else {

        NA_real_
    }

    c(

        n =
            length(observed),

        brier =
            mean(
                (observed - predicted)^2
            ),

        log_loss =
            log_loss,

        accuracy =
            mean(
                (predicted >= 0.5) ==
                    observed
            ),

        pseudo_r_squared = if (
            is.finite(null_loss) &&
            null_loss > 0
        ) {

            1 -
                log_loss / null_loss

        } else {

            NA_real_
        }
    )
}


###### 27.4. Predictive Utility Metric Dispatch ####

.anon_utility_prediction_metrics = function(
    observed,
    predicted,
    model
) {

    if (model == "lm") {

        return(

            .anon_utility_linear_prediction_metrics(
                observed,
                predicted
            )
        )
    }

    .anon_utility_binary_prediction_metrics(
        observed,
        predicted
    )
}


###### 27.5. Original and Synthetic Prediction Comparison ####

.anon_utility_compare_predictions = function(
    original_fit,
    synthetic_fit,
    prepared
) {

    original =
        prepared$original

    synthetic =
        prepared$synthetic

    response =
        prepared$response

    model =
        prepared$model

    original_predictions =

        .anon_utility_econr_predict(
            fit = original_fit,
            data = original,
            model = model
        )

    synthetic_predictions =

        .anon_utility_econr_predict(
            fit = synthetic_fit,
            data = synthetic,
            model = model
        )

    synthetic_on_original =

        .anon_utility_econr_predict(
            fit = synthetic_fit,
            data = original,
            model = model
        )

    original_metrics =

        .anon_utility_prediction_metrics(
            observed = original[[response]],
            predicted = original_predictions,
            model = model
        )

    synthetic_metrics =

        .anon_utility_prediction_metrics(
            observed = synthetic[[response]],
            predicted = synthetic_predictions,
            model = model
        )

    # Compare both models on the same evaluable original observations.

    common =
        is.finite(original_predictions) &
        is.finite(synthetic_on_original)

    if (model != "lm") {

        common =

            common &
            original_predictions >= 0 &
            original_predictions <= 1 &
            synthetic_on_original >= 0 &
            synthetic_on_original <= 1
    }

    original_common_metrics =

        .anon_utility_prediction_metrics(
            observed = original[[response]][common],
            predicted = original_predictions[common],
            model = model
        )

    transfer_metrics =

        .anon_utility_prediction_metrics(
            observed = original[[response]][common],
            predicted = synthetic_on_original[common],
            model = model
        )

    data.frame(

        metric =
            names(original_metrics),

        original_in_sample =
            unname(original_metrics),

        synthetic_in_sample =
            unname(synthetic_metrics),

        original_on_common_sample =
            unname(original_common_metrics),

        synthetic_on_original =
            unname(transfer_metrics),

        transfer_difference =

            unname(
                transfer_metrics -
                    original_common_metrics
            ),

        stringsAsFactors = FALSE
    )
}


#### 28. Individual Analytical Utility Assessment ####

.anon_utility_assess_analytical_model = function(
    original,
    synthetic,
    specification,
    config = .anon_utility_analytical_config()
) {

    prepared =

        .anon_utility_prepare_analytical_data(
            original = original,
            synthetic = synthetic,
            specification = specification,
            config = config
        )

    original_fit =

        .anon_utility_fit_econr(
            data = prepared$original,
            specification = specification
        )

    synthetic_fit =

        .anon_utility_fit_econr(
            data = prepared$synthetic,
            specification = specification
        )

    n_original =
        stats::nobs(original_fit)

    n_synthetic =
        stats::nobs(synthetic_fit)

    if (
        n_original != prepared$n_original_complete ||
        n_synthetic != prepared$n_synthetic_complete
    ) {

        stop(
            "EconR estimation sample differs from the prepared analytical sample.",
            call. = FALSE
        )
    }

    original_coefficients =

        .anon_utility_extract_coefficients(
            original_fit,
            conf_level = config$conf_level
        )

    synthetic_coefficients =

        .anon_utility_extract_coefficients(
            synthetic_fit,
            conf_level = config$conf_level
        )

    coefficients =

        .anon_utility_compare_coefficients(
            original = original_coefficients,
            synthetic = synthetic_coefficients,
            n_original = n_original,
            n_synthetic = n_synthetic,
            config = config
        )

    prediction = NULL

    if (config$assess_prediction) {

        prediction =

            .anon_utility_compare_predictions(
                original_fit = original_fit,
                synthetic_fit = synthetic_fit,
                prepared = prepared
            )
    }

    comparable =
        coefficients$status == "compared"

    directions =
        coefficients$same_direction[
            comparable
        ]

    overlap =
        coefficients$intervals_intersect

    list(

        status = if (any(comparable)) {

            "assessed"

        } else {

            "not_assessed"
        },

        model =
            specification$model,

        formula =
            paste(
                deparse(specification$formula),
                collapse = " "
            ),

        event =
            prepared$event,

        coefficients =
            coefficients,

        prediction =
            prediction,

        sample = list(

            n_original =
                prepared$n_original,

            n_synthetic =
                prepared$n_synthetic,

            n_original_complete =
                n_original,

            n_synthetic_complete =
                n_synthetic
        ),

        summary = list(

            n_coefficients =
                nrow(coefficients),

            n_compared =
                sum(comparable),

            coefficient_mae =

                .anon_utility_finite_mean(
                    coefficients$absolute_difference
                ),

            direction_agreement =

                .anon_utility_finite_mean(
                    as.numeric(directions)
                ),

            confidence_interval_agreement =

                .anon_utility_finite_mean(
                    as.numeric(overlap)
                ),

            standard_error_mae =

                .anon_utility_finite_mean(

                    abs(
                        coefficients$standard_error_difference
                    )
                ),

            normalised_standard_error_mae =

                .anon_utility_finite_mean(

                    abs(
                        coefficients$
                            normalised_standard_error_difference
                    )
                )
        )
    )
}


#### 29. Analytical Utility Aggregation ####

###### 29.1. Individual Analytical Assessment Handling ####

.anon_utility_safe_analytical_assessment = function(
    original,
    synthetic,
    specification,
    config
) {

    tryCatch(

        .anon_utility_assess_analytical_model(
            original = original,
            synthetic = synthetic,
            specification = specification,
            config = config
        ),

        error = function(e) {

            list(
                status = "failed",

                model =
                    specification$model,

                formula =
                    paste(
                        deparse(specification$formula),
                        collapse = " "
                    ),

                error =
                    conditionMessage(e),

                coefficients = NULL,

                prediction = NULL,

                sample = NULL,

                summary = NULL
            )
        }
    )
}


###### 29.2. Analytical Model Summary ####

.anon_utility_analytical_summary = function(
    results
) {

    if (length(results) == 0L) {

        return(

            list(
                n_models = 0L,
                n_assessed = 0L,
                n_failed = 0L,
                n_not_assessed = 0L,
                n_coefficients_compared = 0L
            )
        )
    }

    statuses = vapply(
        results,

        function(x) {
            x$status
        },

        character(1)
    )

    coefficients = vapply(
        results,

        function(x) {

            if (is.null(x$summary)) {

                return(0)

            }

            x$summary$n_compared
        },

        numeric(1)
    )

    list(

        n_models =
            length(results),

        n_assessed =
            sum(statuses == "assessed"),

        n_failed =
            sum(statuses == "failed"),

        n_not_assessed =
            sum(statuses == "not_assessed"),

        n_coefficients_compared =
            sum(coefficients)
    )
}


#### 30. Complete Analytical Utility Assessment ####

.anon_assess_analytical_utility = function(
    original,
    synthetic,
    models = list(),
    config = .anon_utility_analytical_config()
) {

    .anon_validate_data(original)

    .anon_validate_data(synthetic)

    config = do.call(
        .anon_utility_analytical_config,
        config
    )

    .anon_utility_validate_analytical_models(
        models
    )

    if (length(models) > 0L) {

        .anon_utility_require_econr()
    }

    results = lapply(

        models,

        function(specification) {

            .anon_utility_safe_analytical_assessment(
                original = original,
                synthetic = synthetic,
                specification = specification,
                config = config
            )
        }
    )

    summary =

        .anon_utility_analytical_summary(
            results
        )

    status = if (
        summary$n_models == 0L
    ) {

        "not_requested"

    } else if (
        summary$n_assessed == 0L
    ) {

        "not_assessed"

    } else if (
        summary$n_assessed <
            summary$n_models
    ) {

        "partially_assessed"

    } else {

        "assessed"
    }

    structure(

        list(

            status =
                status,

            backend =
                "EconR",

            backend_version = if (
                .anon_utility_econr_available()
            ) {

                as.character(
                    utils::packageVersion("EconR")
                )

            } else {

                NULL
            },

            models =
                results,

            summary =
                summary,

            configuration =
                config,

            assessment = list(

                performed =
                    length(models) > 0L,

                analytical_assessed =
                    summary$n_assessed > 0L,

                original_data_modified =
                    FALSE,

                synthetic_data_modified =
                    FALSE,

                model_objects_retained =
                    FALSE,

                valid_original_population_inference =
                    FALSE
            ),

            privacy = list(
                local_only = TRUE,
                differential_privacy = FALSE,
                guaranteed_anonymous = FALSE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_analytical_utility"
    )
}