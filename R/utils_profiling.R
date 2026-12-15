#### 1. Statistical Profiling Configuration ####

###### 1.1. Default Quantile Probabilities ####

.anon_profile_quantile_probs = function() {

    c(
        0.01,
        0.05,
        0.10,
        0.25,
        0.50,
        0.75,
        0.90,
        0.95,
        0.99
    )
}


###### 1.2. Quantile Probability Validation ####

.anon_validate_quantile_probs = function(
    probs
) {

    if (
        !is.numeric(probs) ||
        length(probs) == 0L ||
        !is.null(dim(probs)) ||
        anyNA(probs) ||
        any(!is.finite(probs)) ||
        any(probs < 0) ||
        any(probs > 1)
    ) {

        .anon_error(
            message = paste0(
                "Quantile probabilities must be a non-empty ",
                "numeric vector with values between zero and one."
            ),
            code = "ANON-M401"
        )

    }

    sort(
        unique(
            unname(probs)
        )
    )
}


###### 1.3. Profiling Configuration ####

.anon_profile_config = function(
    probs = .anon_profile_quantile_probs(),
    rare_count = 5L,
    rare_probability = 0.01,
    max_discrete_levels = 100L
) {

    probs = .anon_validate_quantile_probs(
        probs
    )

    rare_count = .anon_validate_numeric(
        value = rare_count,
        argument = "rare_count",
        minimum = 1,
        integer = TRUE
    )

    rare_probability = .anon_validate_probability(
        value = rare_probability,
        argument = "rare_probability"
    )

    max_discrete_levels = .anon_validate_numeric(
        value = max_discrete_levels,
        argument = "max_discrete_levels",
        minimum = 1,
        maximum = .Machine$integer.max,
        integer = TRUE
    )

    list(
        probs = probs,
        quantile_type = 7L,
        rare_count = as.integer(rare_count),
        rare_probability = rare_probability,
        max_discrete_levels = as.integer(
            max_discrete_levels
        )
    )
}


#### 2. Numerical Observation Handling ####

###### 2.1. Finite Numerical Observations ####

.anon_finite_values = function(x) {

    if (!is.numeric(x) || is.complex(x)) {

        .anon_error(
            message = "Numerical profiling requires numeric values.",
            code = "ANON-M402"
        )

    }

    x[is.finite(x)]
}


###### 2.2. Numerical Observation Counts ####

.anon_numeric_observation_counts = function(x) {

    n = length(x)

    n_missing = sum(
        is.na(x)
    )

    n_nan = sum(
        is.nan(x)
    )

    n_infinite = sum(
        is.infinite(x)
    )

    n_positive_infinite = sum(
        x == Inf,
        na.rm = TRUE
    )

    n_negative_infinite = sum(
        x == -Inf,
        na.rm = TRUE
    )

    n_finite = sum(
        is.finite(x)
    )

    list(
        n = n,
        n_missing = n_missing,
        n_nan = n_nan,
        n_observed = n - n_missing,
        n_infinite = n_infinite,
        n_positive_infinite = n_positive_infinite,
        n_negative_infinite = n_negative_infinite,
        n_finite = n_finite,
        missing_rate = if (n > 0L) {
            n_missing / n
        } else {
            NA_real_
        }
    )
}


#### 3. Statistical Moment Helpers ####

###### 3.1. Adjusted Sample Skewness ####

.anon_skewness = function(x) {

    x = .anon_finite_values(x)

    n = length(x)

    if (n < 3L) {

        return(NA_real_)

    }

    scale = max(abs(x))

    if (!is.finite(scale) || scale == 0) {

        return(NA_real_)

    }

    x = x / scale

    centered = x - mean(x)

    m2 = mean(centered^2)

    if (!is.finite(m2) || m2 <= 0) {

        return(NA_real_)

    }

    m3 = mean(centered^3)

    g1 = m3 / m2^(3 / 2)

    sqrt(n * (n - 1)) /
        (n - 2) * g1
}


###### 3.2. Adjusted Excess Kurtosis ####

.anon_kurtosis = function(x) {

    x = .anon_finite_values(x)

    n = length(x)

    if (n < 4L) {

        return(NA_real_)

    }

    scale = max(abs(x))

    if (!is.finite(scale) || scale == 0) {

        return(NA_real_)

    }

    x = x / scale

    centered = x - mean(x)

    m2 = mean(centered^2)

    if (!is.finite(m2) || m2 <= 0) {

        return(NA_real_)

    }

    m4 = mean(centered^4)

    g2 = m4 / m2^2 - 3

    (n - 1) /
        ((n - 2) * (n - 3)) *
        ((n + 1) * g2 + 6)
}


###### 3.3. Coefficient of Variation ####

.anon_coefficient_variation = function(x) {

    x = .anon_finite_values(x)

    if (length(x) < 2L) {

        return(NA_real_)

    }

    if (any(x < 0)) {

        return(NA_real_)

    }

    mu = mean(x)

    if (!is.finite(mu) || mu <= 0) {

        return(NA_real_)

    }

    sigma = stats::sd(x)

    if (!is.finite(sigma)) {

        return(NA_real_)

    }

    sigma / mu
}


###### 3.4. Variance-to-Mean Ratio ####

.anon_dispersion_ratio = function(x) {

    x = .anon_finite_values(x)

    if (length(x) < 2L) {

        return(NA_real_)

    }

    if (any(x < 0)) {

        return(NA_real_)

    }

    mu = mean(x)

    if (!is.finite(mu) || mu <= 0) {

        return(NA_real_)

    }

    variance = stats::var(x)

    if (!is.finite(variance)) {

        return(NA_real_)

    }

    variance / mu
}


#### 4. Quantile Profiling ####

.anon_profile_quantiles = function(
    x,
    probs = .anon_profile_quantile_probs()
) {

    probs = .anon_validate_quantile_probs(
        probs
    )

    x = .anon_finite_values(x)

    if (length(x) == 0L) {

        return(

            data.frame(
                probability = probs,
                value = rep(
                    NA_real_,
                    length(probs)
                )
            )
        )

    }

    values = stats::quantile(
        x,
        probs = probs,
        type = 7L,
        names = FALSE
    )

    data.frame(
        probability = probs,
        value = as.numeric(values)
    )
}


#### 5. Numerical Support Profiling ####

.anon_profile_numeric_support = function(
    x,
    tolerance = sqrt(.Machine$double.eps)
) {

    x = .anon_finite_values(x)

    n = length(x)

    if (n == 0L) {

        return(

            list(
                minimum = NA_real_,
                maximum = NA_real_,
                range = NA_real_,
                positive = NA,
                non_negative = NA,
                negative = NA,
                non_positive = NA,
                bounded_01 = NA,
                integer_valued = NA,
                n_zero = 0L,
                n_negative = 0L,
                n_positive = 0L,
                zero_rate = NA_real_,
                negative_rate = NA_real_,
                positive_rate = NA_real_
            )
        )

    }

    minimum = min(x)

    maximum = max(x)

    n_zero = sum(x == 0)

    n_negative = sum(x < 0)

    n_positive = sum(x > 0)

    list(
        minimum = minimum,
        maximum = maximum,
        range = maximum - minimum,
        positive = all(x > 0),
        non_negative = all(x >= 0),
        negative = all(x < 0),
        non_positive = all(x <= 0),
        bounded_01 = all(x >= 0 & x <= 1),
        integer_valued = all(
            abs(x - round(x)) <= tolerance
        ),
        n_zero = n_zero,
        n_negative = n_negative,
        n_positive = n_positive,
        zero_rate = n_zero / n,
        negative_rate = n_negative / n,
        positive_rate = n_positive / n
    )
}


#### 6. Numerical Distribution Profiling ####

.anon_profile_numeric = function(
    x,
    config = .anon_profile_config()
) {

    ###### 6.1. Observation Counts ####

    counts = .anon_numeric_observation_counts(x)

    values = .anon_finite_values(x)

    n = length(values)


    ###### 6.2. Numerical Support ####

    support = .anon_profile_numeric_support(
        values
    )


    ###### 6.3. Central Tendency ####

    central = list(
        mean = if (n > 0L) {
            mean(values)
        } else {
            NA_real_
        },
        median = if (n > 0L) {
            stats::median(values)
        } else {
            NA_real_
        }
    )


    ###### 6.4. Dispersion ####

    dispersion = list(

        variance = if (n >= 2L) {
            stats::var(values)
        } else {
            NA_real_
        },

        sd = if (n >= 2L) {
            stats::sd(values)
        } else {
            NA_real_
        },

        mad = if (n > 0L) {
            stats::mad(
                values,
                constant = 1.4826
            )
        } else {
            NA_real_
        },

        iqr = if (n > 0L) {
            stats::IQR(
                values,
                type = 7L
            )
        } else {
            NA_real_
        },

        cv = .anon_coefficient_variation(
            values
        )
    )


    ###### 6.5. Distribution Shape ####

    shape = list(

        skewness = .anon_skewness(
            values
        ),

        excess_kurtosis = .anon_kurtosis(
            values
        )
    )


    ###### 6.6. Distinct Numerical Values ####

    n_distinct = length(
        unique(values)
    )

    distinct = list(

        n_distinct = n_distinct,

        unique_rate = if (n > 0L) {
            n_distinct / n
        } else {
            NA_real_
        },

        tie_rate = if (n > 0L) {
            1 - n_distinct / n
        } else {
            NA_real_
        },

        constant = (
            n > 0L &&
            n_distinct == 1L
        )
    )


    ###### 6.7. Quantiles ####

    quantiles = .anon_profile_quantiles(

        x = values,

        probs = config$probs
    )


    ###### 6.8. Return Numerical Profile ####

    list(

        counts = counts,

        central = central,

        dispersion = dispersion,

        shape = shape,

        support = support,

        distinct = distinct,

        quantiles = quantiles
    )
}


#### 7. Probability and Entropy Helpers ####

###### 7.1. Probability Vector Validation ####

.anon_validate_probability_vector = function(
    probabilities,
    tolerance = 1e-8
) {

    if (
        !is.numeric(probabilities) ||
        !is.null(dim(probabilities)) ||
        anyNA(probabilities) ||
        any(!is.finite(probabilities)) ||
        any(probabilities < 0) ||
        any(probabilities > 1)
    ) {

        .anon_error(
            message = "Invalid probability vector.",
            code = "ANON-M403"
        )

    }

    if (
        length(probabilities) > 0L &&
        abs(sum(probabilities) - 1) > tolerance
    ) {

        .anon_error(
            message = "Category probabilities must sum to one.",
            code = "ANON-M403"
        )

    }

    probabilities
}


###### 7.2. Shannon Entropy ####

.anon_shannon_entropy = function(
    probabilities
) {

    probabilities =
        .anon_validate_probability_vector(
            probabilities
        )

    if (length(probabilities) == 0L) {

        return(NA_real_)

    }

    positive = probabilities[
        probabilities > 0
    ]

    -sum(
        positive * log(positive)
    )
}


###### 7.3. Normalised Shannon Entropy ####

.anon_normalised_entropy = function(
    probabilities
) {

    probabilities =
        .anon_validate_probability_vector(
            probabilities
        )

    k = length(probabilities)

    if (k == 0L) {

        return(NA_real_)

    }

    if (k == 1L) {

        return(0)

    }

    .anon_shannon_entropy(
        probabilities
    ) / log(k)
}


###### 7.4. Herfindahl-Hirschman Index ####

.anon_hhi = function(
    probabilities
) {

    probabilities =
        .anon_validate_probability_vector(
            probabilities
        )

    if (length(probabilities) == 0L) {

        return(NA_real_)

    }

    sum(probabilities^2)
}


###### 7.5. Effective Number of Categories ####

.anon_effective_categories = function(
    probabilities
) {

    entropy = .anon_shannon_entropy(
        probabilities
    )

    if (is.na(entropy)) {

        return(NA_real_)

    }

    exp(entropy)
}


#### 8. Categorical Frequency Profiling ####

###### 8.1. Empty Frequency Table ####

.anon_empty_frequency_table = function() {

    data.frame(
        category = character(0),
        count = integer(0),
        probability = numeric(0),
        observed = logical(0),
        rare = logical(0),
        stringsAsFactors = FALSE
    )
}


###### 8.2. Determine Category Levels ####

.anon_category_levels = function(x) {

    if (is.factor(x)) {

        return(
            levels(x)
        )

    }

    if (is.logical(x)) {

        return(
            c("FALSE", "TRUE")
        )

    }

    if (is.numeric(x)) {

        observed = x[!is.na(x)]

        return(
            as.character(
                sort(unique(observed))
            )
        )

    }

    sort(
        unique(
            as.character(
                x[!is.na(x)]
            )
        ),
        method = "radix"
    )
}


###### 8.3. Categorical Frequency Table ####

.anon_profile_frequencies = function(
    x,
    config = .anon_profile_config(),
    category_levels = NULL
) {

    if (is.null(category_levels)) {

        category_levels = .anon_category_levels(x)

    }

    if (length(category_levels) == 0L) {

        return(
            .anon_empty_frequency_table()
        )

    }

    observed = as.character(
        x[!is.na(x)]
    )

    positions = match(
        observed,
        category_levels
    )

    if (anyNA(positions)) {

        .anon_error(
            message = paste0(
                "Observed categories are inconsistent ",
                "with the supplied category levels."
            ),
            code = "ANON-M404"
        )

    }

    counts = tabulate(

        positions,

        nbins = length(category_levels)
    )

    n_observed = sum(counts)

    probabilities = if (n_observed > 0L) {

        counts / n_observed

    } else {

        rep(
            NA_real_,
            length(counts)
        )

    }

    rare = rep(
        FALSE,
        length(counts)
    )

    if (n_observed > 0L) {

        rare = (
            counts > 0L &
            (
                counts < config$rare_count |
                probabilities < config$rare_probability
            )
        )

    }

    data.frame(

        category = category_levels,

        count = counts,

        probability = probabilities,

        observed = counts > 0L,

        rare = rare,

        stringsAsFactors = FALSE
    )
}


#### 9. General Categorical Profile ####

.anon_profile_categorical = function(
    x,
    config = .anon_profile_config()
) {

    ###### 9.1. Observation Counts ####

    n = length(x)

    n_missing = sum(is.na(x))

    n_observed = n - n_missing


    ###### 9.2. Frequency Distribution ####

    frequencies = .anon_profile_frequencies(

        x = x,

        config = config
    )


    ###### 9.3. Category Counts ####

    n_categories = nrow(frequencies)

    n_observed_categories = sum(
        frequencies$observed
    )

    n_unused_categories = sum(
        !frequencies$observed
    )

    n_rare_categories = sum(
        frequencies$rare
    )


    ###### 9.4. Category Probabilities ####

    probabilities = if (n_observed > 0L) {

        frequencies$probability

    } else {

        numeric(0)

    }


    ###### 9.5. Distribution Concentration ####

    concentration = list(

        entropy = .anon_shannon_entropy(
            probabilities
        ),

        normalised_entropy =
            .anon_normalised_entropy(
                probabilities
            ),

        hhi = .anon_hhi(
            probabilities
        ),

        effective_categories =
            .anon_effective_categories(
                probabilities
            ),

        maximum_probability = if (
            length(probabilities) > 0L
        ) {

            max(probabilities)

        } else {

            NA_real_

        }
    )


    ###### 9.6. Rare Category Summary ####

    rare = list(

        n_categories = n_rare_categories,

        n_observations = sum(

            frequencies$count[
                frequencies$rare
            ]
        ),

        probability_mass = if (n_observed > 0L) {

            sum(

                frequencies$probability[
                    frequencies$rare
                ]
            )

        } else {

            NA_real_

        },

        count_threshold = config$rare_count,

        probability_threshold =
            config$rare_probability
    )


    ###### 9.7. Return Categorical Profile ####

    list(

        counts = list(
            n = n,
            n_missing = n_missing,
            n_observed = n_observed,
            missing_rate = if (n > 0L) {
                n_missing / n
            } else {
                NA_real_
            }
        ),

        categories = list(

            n_categories = n_categories,

            n_observed = n_observed_categories,

            n_unused = n_unused_categories,

            n_rare = n_rare_categories,

            ordered = is.ordered(x),

            factor = is.factor(x),

            constant = (
                n_observed_categories == 1L
            )
        ),

        frequencies = frequencies,

        concentration = concentration,

        rare = rare
    )
}


#### 10. Continuous Variable Profiling ####

.anon_profile_continuous = function(
    x,
    config = .anon_profile_config()
) {

    list(
        numeric = .anon_profile_numeric(
            x = x,
            config = config
        )
    )
}


#### 11. Discrete Variable Profiling ####

.anon_profile_discrete = function(
    x,
    config = .anon_profile_config()
) {

    numeric_profile = .anon_profile_numeric(

        x = x,

        config = config
    )

    observed = .anon_finite_values(x)

    n_distinct = length(unique(observed))

    frequencies = NULL

    frequencies_available = (
        n_distinct <= config$max_discrete_levels
    )

    if (frequencies_available) {

        frequencies = .anon_profile_frequencies(

            x = observed,

            config = config
        )

    }

    list(

        numeric = numeric_profile,

        discrete = list(

            n_distinct = n_distinct,

            frequencies_available =
                frequencies_available,

            frequency_limit =
                config$max_discrete_levels,

            frequencies = frequencies
        )
    )
}


#### 12. Count Variable Profiling ####

.anon_profile_count = function(
    x,
    config = .anon_profile_config()
) {

    result = .anon_profile_discrete(

        x = x,

        config = config
    )

    values = .anon_finite_values(x)

    mu = result$numeric$central$mean

    zero_rate = result$numeric$support$zero_rate

    ratio = .anon_dispersion_ratio(
        values
    )

    poisson_zero_probability = if (

        !is.na(mu) &&
        is.finite(mu) &&
        mu >= 0

    ) {

        exp(-mu)

    } else {

        NA_real_

    }

    zero_excess = if (

        !is.na(zero_rate) &&
        !is.na(poisson_zero_probability)

    ) {

        zero_rate - poisson_zero_probability

    } else {

        NA_real_

    }

    result$count = list(

        dispersion_ratio = ratio,

        observed_zero_probability = zero_rate,

        poisson_zero_probability =
            poisson_zero_probability,

        zero_probability_difference =
            zero_excess
    )

    result
}


#### 13. Binary Variable Profiling ####

.anon_profile_binary = function(
    x,
    config = .anon_profile_config()
) {

    categorical = .anon_profile_categorical(

        x = x,

        config = config
    )

    frequencies = categorical$frequencies

    k = nrow(frequencies)

    if (k > 2L) {

        .anon_error(
            message = paste0(
                "Binary profiling requires at most ",
                "two category levels."
            ),
            code = "ANON-M405"
        )

    }

    failure = NA_character_

    success = NA_character_

    n_failure = NA_integer_

    n_success = NA_integer_

    probability = NA_real_

    if (k == 2L) {

        failure = frequencies$category[1L]

        success = frequencies$category[2L]

        n_failure = frequencies$count[1L]

        n_success = frequencies$count[2L]

        probability = frequencies$probability[2L]

    }

    list(

        categorical = categorical,

        binary = list(

            failure = failure,

            success = success,

            n_failure = n_failure,

            n_success = n_success,

            probability = probability,

            outcome_mapping_available = (
                k == 2L
            ),

            mapping = if (k == 2L) {

                "second_category"

            } else {

                "undetermined"

            }
        )
    )
}


#### 14. Nominal Variable Profiling ####

.anon_profile_nominal = function(
    x,
    config = .anon_profile_config()
) {

    list(

        categorical = .anon_profile_categorical(

            x = x,

            config = config
        )
    )
}


#### 15. Ordinal Variable Profiling ####

.anon_profile_ordinal = function(
    x,
    config = .anon_profile_config()
) {

    categorical = .anon_profile_categorical(

        x = x,

        config = config
    )

    frequencies = categorical$frequencies

    cumulative = if (
        categorical$counts$n_observed > 0L
    ) {

        cumsum(
            frequencies$probability
        )

    } else {

        rep(
            NA_real_,
            nrow(frequencies)
        )

    }

    frequencies$rank = seq_len(
        nrow(frequencies)
    )

    frequencies$cumulative_probability =
        cumulative

    list(

        categorical = categorical,

        ordinal = list(

            declared_order = is.ordered(x),

            order_source = if (is.factor(x)) {

                "factor_levels"

            } else {

                "numeric_order"

            },

            frequencies = frequencies
        )
    )
}


#### 16. Proportion Variable Profiling ####

.anon_profile_proportion = function(
    x,
    config = .anon_profile_config()
) {

    numeric_profile = .anon_profile_numeric(

        x = x,

        config = config
    )

    values = .anon_finite_values(x)

    n = length(values)

    if (
        n > 0L &&
        any(values < 0 | values > 1)
    ) {

        .anon_error(
            message = paste0(
                "Proportion profiling requires values ",
                "between zero and one."
            ),
            code = "ANON-M406"
        )

    }

    n_zero = sum(values == 0)

    n_one = sum(values == 1)

    interior = values[
        values > 0 & values < 1
    ]

    n_interior = length(interior)

    list(

        numeric = numeric_profile,

        proportion = list(

            n_zero = n_zero,

            n_one = n_one,

            n_interior = n_interior,

            probability_zero = if (n > 0L) {
                n_zero / n
            } else {
                NA_real_
            },

            probability_one = if (n > 0L) {
                n_one / n
            } else {
                NA_real_
            },

            probability_interior = if (n > 0L) {
                n_interior / n
            } else {
                NA_real_
            },

            interior = .anon_profile_numeric(

                x = interior,

                config = config
            )
        )
    )
}


#### 17. Temporal Variable Profiling ####

###### 17.1. Date Variables ####

.anon_profile_date = function(
    x,
    config = .anon_profile_config()
) {

    numeric_profile = .anon_profile_numeric(

        x = as.numeric(x),

        config = config
    )

    list(

        numeric = numeric_profile,

        temporal = list(

            type = "date",

            unit = "days",

            origin = "1970-01-01"
        )
    )
}


###### 17.2. Datetime Variables ####

.anon_profile_datetime = function(
    x,
    config = .anon_profile_config()
) {

    timezone = attr(
        x,
        "tzone",
        exact = TRUE
    )

    if (
        is.null(timezone) ||
        length(timezone) == 0L
    ) {

        timezone = NA_character_

    } else {

        timezone = timezone[1L]

    }

    numeric_profile = .anon_profile_numeric(

        x = as.numeric(
            as.POSIXct(x)
        ),

        config = config
    )

    list(

        numeric = numeric_profile,

        temporal = list(

            type = "datetime",

            unit = "seconds",

            origin = "1970-01-01 UTC",

            timezone = timezone
        )
    )
}


###### 17.3. Duration Variables ####

.anon_profile_duration = function(
    x,
    config = .anon_profile_config()
) {

    unit = attr(
        x,
        "units",
        exact = TRUE
    )

    numeric_profile = .anon_profile_numeric(

        x = as.numeric(x),

        config = config
    )

    list(

        numeric = numeric_profile,

        temporal = list(

            type = "duration",

            unit = unit
        )
    )
}


#### 18. Text Variable Profiling ####

.anon_profile_text = function(
    x,
    config = .anon_profile_config()
) {

    observed = as.character(
        x[!is.na(x)]
    )

    n_observed = length(observed)

    lengths = nchar(

        observed,

        type = "chars",

        allowNA = TRUE,

        keepNA = TRUE
    )

    n_empty = sum(
        observed == ""
    )

    n_whitespace = sum(

        grepl(
            "[[:space:]]",
            observed
        )
    )

    n_multiline = sum(

        grepl(
            "[\r\n]",
            observed
        )
    )

    list(

        text = list(

            n = length(x),

            n_observed = n_observed,

            n_missing = sum(is.na(x)),

            n_empty = n_empty,

            n_with_whitespace = n_whitespace,

            n_multiline = n_multiline,

            empty_rate = if (n_observed > 0L) {

                n_empty / n_observed

            } else {

                NA_real_

            },

            character_lengths = .anon_profile_numeric(

                x = lengths,

                config = config
            ),

            raw_text_retained = FALSE
        )
    )
}


#### 19. Identifier Variable Profiling ####

.anon_profile_identifier = function(x) {

    observed = x[!is.na(x)]

    n_observed = length(observed)

    n_distinct = length(
        unique(observed)
    )

    group_indices = match(

        observed,

        unique(observed)
    )

    repetitions = tabulate(

        group_indices,

        nbins = n_distinct
    )

    list(

        identifier = list(

            n = length(x),

            n_observed = n_observed,

            n_missing = sum(is.na(x)),

            n_distinct = n_distinct,

            n_repeated_identifiers = sum(
                repetitions > 1L
            ),

            n_singleton_identifiers = sum(
                repetitions == 1L
            ),

            n_observations_with_repeated_ids = sum(

                repetitions[
                    repetitions > 1L
                ]
            ),

            maximum_repetitions = if (
                length(repetitions) > 0L
            ) {

                max(repetitions)

            } else {

                NA_integer_

            },

            unique_rate = if (n_observed > 0L) {

                n_distinct / n_observed

            } else {

                NA_real_

            },

            fully_unique = (
                n_observed > 0L &&
                n_distinct == n_observed
            ),

            raw_identifiers_retained = FALSE
        )
    )
}


#### 20. Unknown Variable Profiling ####

.anon_profile_unknown = function(x) {

    characteristics =
        .anon_variable_characteristics(x)

    list(

        unknown = list(

            n = characteristics$n,

            n_observed =
                characteristics$n_observed,

            n_missing =
                characteristics$n_missing,

            n_distinct =
                characteristics$n_distinct,

            all_missing =
                characteristics$all_missing,

            constant =
                characteristics$constant,

            storage_class = class(x),

            storage_type = typeof(x)
        )
    )
}


#### 21. Individual Variable Profiling ####

.anon_profile_variable = function(
    x,
    variable,
    classification = NULL,
    config = .anon_profile_config()
) {

    ###### 21.1. Resolve Statistical Classification ####

    if (is.null(classification)) {

        classification = .anon_detect_type(

            x = x,

            variable = variable
        )

    }

    if (

        !is.list(classification) ||

        !identical(
            classification$variable,
            variable
        ) ||

        !is.character(classification$type) ||

        length(classification$type) != 1L ||

        is.na(classification$type) ||

        !(classification$type %in%
            .anon_supported_types(
                include_unknown = TRUE
            ))
    ) {

        .anon_error(
            message = "Invalid variable classification for profiling.",
            code = "ANON-M407"
        )

    }

    type = classification$type


    ###### 21.2. Identifier Protection ####

    if (isTRUE(classification$potential_identifier)) {

        # Do not retain category labels, numerical support
        # or exact identifier values for potential identifiers.

        profile = .anon_profile_identifier(x)

        profiled_as = "identifier"

    } else {

        ###### 21.3. Statistical Profile Dispatch ####

        profile = switch(

            type,

            continuous = .anon_profile_continuous(
                x, config
            ),

            discrete = .anon_profile_discrete(
                x, config
            ),

            count = .anon_profile_count(
                x, config
            ),

            binary = .anon_profile_binary(
                x, config
            ),

            nominal = .anon_profile_nominal(
                x, config
            ),

            ordinal = .anon_profile_ordinal(
                x, config
            ),

            proportion = .anon_profile_proportion(
                x, config
            ),

            date = .anon_profile_date(
                x, config
            ),

            datetime = .anon_profile_datetime(
                x, config
            ),

            duration = .anon_profile_duration(
                x, config
            ),

            text = .anon_profile_text(
                x, config
            ),

            identifier = .anon_profile_identifier(
                x
            ),

            unknown = .anon_profile_unknown(
                x
            )
        )

        profiled_as = type

    }


    ###### 21.4. Construct Variable Profile ####

    structure(

        list(

            variable = variable,

            type = type,

            profiled_as = profiled_as,

            source = classification$source,

            storage_type = typeof(x),

            storage_class = class(x),

            characteristics =
                classification$characteristics,

            potential_identifier =
                classification$potential_identifier,

            profile = profile,

            local_only = TRUE,

            differential_privacy = FALSE
        ),

        class = c(
            "anonymiser_variable_profile",
            "list"
        )
    )
}


#### 22. Dataset-Level Profiling ####

###### 22.1. Profile Summary Table ####

.anon_profile_summary_table = function(
    profiles
) {

    rows = lapply(

        profiles,

        function(x) {

            data.frame(

                variable = x$variable,

                type = x$type,

                profiled_as = x$profiled_as,

                source = x$source,

                n = x$characteristics$n,

                n_observed =
                    x$characteristics$n_observed,

                n_missing =
                    x$characteristics$n_missing,

                n_distinct =
                    x$characteristics$n_distinct,

                missing_rate =
                    x$characteristics$missing_rate,

                constant =
                    x$characteristics$constant,

                all_missing =
                    x$characteristics$all_missing,

                potential_identifier =
                    x$potential_identifier,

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


###### 22.2. Dataset Profile Summary ####

.anon_profile_summary = function(
    profiles,
    table
) {

    list(

        total = length(profiles),

        numeric = sum(

            table$profiled_as %in% c(
                "continuous",
                "discrete",
                "count",
                "proportion"
            )
        ),

        categorical = sum(

            table$profiled_as %in% c(
                "binary",
                "nominal",
                "ordinal"
            )
        ),

        temporal = sum(

            table$profiled_as %in% c(
                "date",
                "datetime",
                "duration"
            )
        ),

        text = sum(
            table$profiled_as == "text"
        ),

        identifier = sum(
            table$profiled_as == "identifier"
        ),

        unknown = sum(
            table$profiled_as == "unknown"
        ),

        constant = sum(
            table$constant
        ),

        all_missing = sum(
            table$all_missing
        ),

        protected_identifiers = sum(
            table$potential_identifier
        )
    )
}


###### 22.3. Profile Complete Dataset ####

.anon_profile_data = function(
    data,
    types = NULL,
    classification = NULL,
    probs = .anon_profile_quantile_probs(),
    rare_count = 5L,
    rare_probability = 0.01,
    max_discrete_levels = 100L
) {

    .anon_validate_data(data)

    config = .anon_profile_config(

        probs = probs,

        rare_count = rare_count,

        rare_probability = rare_probability,

        max_discrete_levels =
            max_discrete_levels
    )


    ###### 22.3.1. Resolve Variable Classifications ####

    if (!is.null(types) && !is.null(classification)) {

        .anon_error(
            message = paste0(
                "Supply either manual types or an existing ",
                "classification object, not both."
            ),
            code = "ANON-M407"
        )

    }

    if (is.null(classification)) {

        classification = .anon_detect_types(

            data = data,

            types = types
        )

    }

    if (

        !is.list(classification) ||

        !is.list(classification$details) ||

        anyDuplicated(names(
            classification$details
        )) > 0L ||

        !setequal(

            names(data),

            names(classification$details)
        )
    ) {

        .anon_error(
            message = paste0(
                "Dataset and classification contain ",
                "inconsistent variables."
            ),
            code = "ANON-M407"
        )

    }


    ###### 22.3.2. Construct Individual Profiles ####

    profiles = stats::setNames(

        vector(
            "list",
            ncol(data)
        ),

        names(data)
    )

    for (variable in names(data)) {

        profiles[[variable]] = .anon_profile_variable(

            x = data[[variable]],

            variable = variable,

            classification =
                classification$details[[variable]],

            config = config
        )

    }


    ###### 22.3.3. Construct Dataset Profile Table ####

    table = .anon_profile_summary_table(
        profiles
    )


    ###### 22.3.4. Construct Dataset Profile Summary ####

    summary = .anon_profile_summary(

        profiles = profiles,

        table = table
    )


    ###### 22.3.5. Return Dataset Profile ####

    structure(

        list(

            profiles = profiles,

            table = table,

            summary = summary,

            configuration = config,

            metadata = list(

                n = nrow(data),

                p = ncol(data),

                variables = names(data),

                status = "profiled",

                local_only = TRUE,

                differential_privacy = FALSE,

                export_eligible = FALSE
            )
        ),

        class = c(
            "anonymiser_profile",
            "list"
        )
    )
}