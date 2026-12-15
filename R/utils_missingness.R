#### 1. Missingness Configuration ####

.anon_missingness_config = function(
    rare_count = 5L,
    rare_probability = 0.01,
    max_patterns = 1000L,
    max_categories = 50L,
    numeric_bins = 5L,
    dependence_threshold = 0.30,
    infinite_as_missing = FALSE
) {

    rare_count = .anon_validate_numeric(
        value = rare_count,
        argument = "rare_count",
        minimum = 1,
        maximum = .Machine$integer.max,
        integer = TRUE
    )

    rare_probability = .anon_validate_probability(
        value = rare_probability,
        argument = "rare_probability"
    )

    max_patterns = .anon_validate_numeric(
        value = max_patterns,
        argument = "max_patterns",
        minimum = 1,
        maximum = .Machine$integer.max,
        integer = TRUE
    )

    max_categories = .anon_validate_numeric(
        value = max_categories,
        argument = "max_categories",
        minimum = 2,
        maximum = .Machine$integer.max,
        integer = TRUE
    )

    numeric_bins = .anon_validate_numeric(
        value = numeric_bins,
        argument = "numeric_bins",
        minimum = 2,
        maximum = .Machine$integer.max,
        integer = TRUE
    )

    dependence_threshold = .anon_validate_probability(
        value = dependence_threshold,
        argument = "dependence_threshold"
    )

    infinite_as_missing = .anon_validate_logical(
        value = infinite_as_missing,
        argument = "infinite_as_missing"
    )

    list(
        rare_count = as.integer(rare_count),
        rare_probability = rare_probability,
        max_patterns = as.integer(max_patterns),
        max_categories = as.integer(max_categories),
        numeric_bins = as.integer(numeric_bins),
        dependence_threshold = dependence_threshold,
        infinite_as_missing = infinite_as_missing
    )
}


#### 2. Missingness Indicator Construction ####

###### 2.1. Identify Infinite Observations ####

.anon_missingness_infinite = function(x) {

    if (
        is.numeric(x) ||
        inherits(x, "Date") ||
        inherits(x, "POSIXt") ||
        inherits(x, "difftime")
    ) {

        return(
            is.infinite(as.numeric(x))
        )

    }

    rep(FALSE, length(x))
}


###### 2.2. Identify NaN Observations ####

.anon_missingness_nan = function(x) {

    if (
        is.numeric(x) ||
        inherits(x, "Date") ||
        inherits(x, "POSIXt") ||
        inherits(x, "difftime")
    ) {

        return(
            is.nan(as.numeric(x))
        )

    }

    rep(FALSE, length(x))
}


###### 2.3. Individual Missingness Indicators ####

.anon_missingness_indicator = function(
    x,
    infinite_as_missing = FALSE
) {

    infinite_as_missing = .anon_validate_logical(
        value = infinite_as_missing,
        argument = "infinite_as_missing"
    )

    missing = is.na(x)

    if (infinite_as_missing) {

        missing = missing |
            .anon_missingness_infinite(x)

    }

    missing
}


###### 2.4. Missingness Indicator Matrix ####

.anon_missingness_matrix = function(
    data,
    infinite_as_missing = FALSE
) {

    .anon_validate_data(data)

    infinite_as_missing = .anon_validate_logical(
        value = infinite_as_missing,
        argument = "infinite_as_missing"
    )

    result = matrix(
        FALSE,
        nrow = nrow(data),
        ncol = ncol(data),
        dimnames = list(
            NULL,
            names(data)
        )
    )

    for (variable in names(data)) {

        result[, variable] =
            .anon_missingness_indicator(
                x = data[[variable]],
                infinite_as_missing =
                    infinite_as_missing
            )

    }

    result
}


###### 2.5. Validate Missingness Matrix ####

.anon_validate_missingness_matrix = function(
    matrix
) {

    if (
        !is.matrix(matrix) ||
        !is.logical(matrix) ||
        nrow(matrix) == 0L ||
        ncol(matrix) == 0L ||
        anyNA(matrix) ||
        is.null(colnames(matrix)) ||
        anyNA(colnames(matrix)) ||
        any(!nzchar(trimws(colnames(matrix)))) ||
        anyDuplicated(colnames(matrix)) > 0L
    ) {

        .anon_error(
            message = "Invalid missingness indicator matrix.",
            code = "ANON-M413"
        )

    }

    invisible(TRUE)
}


#### 3. Variable-Level Missingness Profiling ####

.anon_missingness_variable_profile = function(
    data,
    matrix = NULL,
    config = .anon_missingness_config()
) {

    .anon_validate_data(data)

    if (is.null(matrix)) {

        matrix = .anon_missingness_matrix(
            data = data,
            infinite_as_missing =
                config$infinite_as_missing
        )

    }

    .anon_validate_missingness_matrix(matrix)

    if (
        nrow(matrix) != nrow(data) ||
        !identical(colnames(matrix), names(data))
    ) {

        .anon_error(
            message = paste0(
                "Missingness matrix and dataset ",
                "have inconsistent dimensions or variables."
            ),
            code = "ANON-M414"
        )

    }

    n = nrow(data)

    n_missing = colSums(matrix)

    n_nan = vapply(
        data,
        function(x) {
            sum(.anon_missingness_nan(x))
        },
        numeric(1)
    )

    n_infinite = vapply(
        data,
        function(x) {
            sum(.anon_missingness_infinite(x))
        },
        numeric(1)
    )

    n_na_only = vapply(
        data,
        function(x) {
            sum(is.na(x)) -
                sum(.anon_missingness_nan(x))
        },
        numeric(1)
    )

    data.frame(
        variable = names(data),
        n = rep(n, ncol(data)),
        n_missing = unname(n_missing),
        n_observed = unname(n - n_missing),
        n_na = unname(n_na_only),
        n_nan = unname(n_nan),
        n_infinite = unname(n_infinite),
        missing_rate = unname(n_missing / n),
        observed_rate = unname(1 - n_missing / n),
        complete = unname(n_missing == 0L),
        all_missing = unname(n_missing == n),
        partially_missing = unname(
            n_missing > 0L &
                n_missing < n
        ),
        stringsAsFactors = FALSE
    )
}


#### 4. Observation-Level Missingness Profiling ####

.anon_missingness_observation_profile = function(
    matrix
) {

    .anon_validate_missingness_matrix(matrix)

    n = nrow(matrix)

    p = ncol(matrix)

    missing_counts = rowSums(matrix)

    frequencies = tabulate(
        missing_counts + 1L,
        nbins = p + 1L
    )

    distribution = data.frame(
        n_missing = 0:p,
        n_observations = frequencies,
        probability = frequencies / n
    )

    list(
        n = n,
        p = p,
        complete_observations =
            sum(missing_counts == 0L),
        incomplete_observations =
            sum(missing_counts > 0L),
        entirely_missing_observations =
            sum(missing_counts == p),
        partially_missing_observations =
            sum(
                missing_counts > 0L &
                    missing_counts < p
            ),
        complete_rate =
            mean(missing_counts == 0L),
        incomplete_rate =
            mean(missing_counts > 0L),
        entirely_missing_rate =
            mean(missing_counts == p),
        mean_missing_cells =
            mean(missing_counts),
        median_missing_cells =
            stats::median(missing_counts),
        minimum_missing_cells =
            min(missing_counts),
        maximum_missing_cells =
            max(missing_counts),
        distribution = distribution
    )
}


#### 5. Joint Missingness Pattern Construction ####

###### 5.1. Encode Missingness Patterns ####

.anon_missingness_patterns = function(
    matrix
) {

    .anon_validate_missingness_matrix(matrix)

    patterns = rep(
        "",
        nrow(matrix)
    )

    for (index in seq_len(ncol(matrix))) {

        patterns = paste0(
            patterns,
            as.integer(matrix[, index])
        )

    }

    patterns
}


###### 5.2. Decode Missingness Pattern ####

.anon_decode_missingness_pattern = function(
    pattern,
    variables
) {

    if (
        !is.character(pattern) ||
        length(pattern) != 1L ||
        is.na(pattern) ||
        nchar(pattern) != length(variables) ||
        !grepl("^[01]+$", pattern)
    ) {

        .anon_error(
            message = "Invalid encoded missingness pattern.",
            code = "ANON-M415"
        )

    }

    values = strsplit(
        pattern,
        split = "",
        fixed = TRUE
    )[[1L]]

    stats::setNames(
        values == "1",
        variables
    )
}


###### 5.3. Joint Pattern Frequencies ####

.anon_missingness_pattern_frequencies = function(
    matrix,
    config = .anon_missingness_config()
) {

    .anon_validate_missingness_matrix(matrix)

    patterns = .anon_missingness_patterns(
        matrix
    )

    frequencies = table(patterns)

    pattern_values = names(frequencies)

    counts = as.integer(frequencies)

    n = nrow(matrix)

    p = ncol(matrix)

    probabilities = counts / n

    n_missing = nchar(
        gsub(
            "0",
            "",
            pattern_values,
            fixed = TRUE
        )
    )

    rare = (
        counts < config$rare_count |
            probabilities < config$rare_probability
    )

    result = data.frame(
        pattern = pattern_values,
        count = counts,
        probability = probabilities,
        n_missing = n_missing,
        complete = n_missing == 0L,
        entirely_missing = n_missing == p,
        rare = rare,
        stringsAsFactors = FALSE
    )

    ordering = order(
        -result$count,
        result$pattern,
        method = "radix"
    )

    result = result[
        ordering,
        ,
        drop = FALSE
    ]

    rownames(result) = NULL

    total_patterns = nrow(result)

    n_retained = min(
        total_patterns,
        config$max_patterns
    )

    retained = result[
        seq_len(n_retained),
        ,
        drop = FALSE
    ]

    list(
        frequencies = retained,
        variables = colnames(matrix),
        summary = list(
            total_patterns = total_patterns,
            retained_patterns = n_retained,
            omitted_patterns =
                total_patterns - n_retained,
            retained_probability =
                sum(retained$probability),
            omitted_probability =
                max(
                    0,
                    1 - sum(retained$probability)
                ),
            rare_patterns =
                sum(result$rare),
            rare_observations =
                sum(result$count[result$rare]),
            rare_probability =
                sum(result$probability[result$rare]),
            singleton_patterns =
                sum(result$count == 1L),
            maximum_pattern_probability =
                max(result$probability),
            complete_pattern_present =
                any(result$complete),
            entirely_missing_pattern_present =
                any(result$entirely_missing),
            entropy =
                .anon_shannon_entropy(
                    result$probability
                ),
            hhi =
                .anon_hhi(
                    result$probability
                )
        ),
        truncated = total_patterns > n_retained
    )
}


#### 6. Pairwise Missingness Probabilities ####

###### 6.1. Joint Missingness Counts ####

.anon_missingness_joint_counts = function(
    matrix
) {

    .anon_validate_missingness_matrix(matrix)

    result = crossprod(
        matrix * 1
    )

    dimnames(result) = list(
        colnames(matrix),
        colnames(matrix)
    )

    result
}


###### 6.2. Joint Missingness Probabilities ####

.anon_missingness_joint_probabilities = function(
    matrix
) {

    .anon_missingness_joint_counts(
        matrix
    ) / nrow(matrix)
}


###### 6.3. Joint Observation Probabilities ####

.anon_missingness_joint_observed = function(
    matrix
) {

    .anon_validate_missingness_matrix(matrix)

    observed = !matrix

    result = crossprod(
        observed * 1
    ) / nrow(matrix)

    dimnames(result) = list(
        colnames(matrix),
        colnames(matrix)
    )

    result
}


###### 6.4. Conditional Missingness Probabilities ####

.anon_missingness_conditional_probabilities = function(
    matrix
) {

    .anon_validate_missingness_matrix(matrix)

    counts = .anon_missingness_joint_counts(
        matrix
    )

    denominator = colSums(matrix)

    p = ncol(matrix)

    result = base::matrix(
        NA_real_,
        nrow = p,
        ncol = p,
        dimnames = list(
            colnames(matrix),
            colnames(matrix)
        )
    )

    for (index in seq_len(p)) {

        if (denominator[index] > 0L) {

            result[, index] =
                counts[, index] /
                denominator[index]

        }

    }

    result
}


###### 6.5. Missingness Conditional on Observation ####

.anon_missingness_given_observed = function(
    matrix
) {

    .anon_validate_missingness_matrix(matrix)

    p = ncol(matrix)

    observed = !matrix

    numerator = crossprod(
        matrix * 1,
        observed * 1
    )

    denominator = colSums(observed)

    result = base::matrix(
        NA_real_,
        nrow = p,
        ncol = p,
        dimnames = list(
            colnames(matrix),
            colnames(matrix)
        )
    )

    for (index in seq_len(p)) {

        if (denominator[index] > 0L) {

            result[, index] =
                numerator[, index] /
                denominator[index]

        }

    }

    result
}


#### 7. Missingness Dependence ####

###### 7.1. Phi Correlations ####

.anon_missingness_correlations = function(
    matrix
) {

    .anon_validate_missingness_matrix(matrix)

    n = nrow(matrix)

    p = ncol(matrix)

    probabilities = colMeans(matrix)

    variance = probabilities *
        (1 - probabilities)

    joint = .anon_missingness_joint_probabilities(
        matrix
    )

    covariance = joint -
        tcrossprod(probabilities)

    denominator = sqrt(
        tcrossprod(variance)
    )

    result = base::matrix(
        NA_real_,
        nrow = p,
        ncol = p,
        dimnames = list(
            colnames(matrix),
            colnames(matrix)
        )
    )

    valid = denominator > 0

    if (n >= 2L) {

        result[valid] =
            covariance[valid] /
            denominator[valid]

        result[valid] = pmax(
            -1,
            pmin(
                1,
                result[valid]
            )
        )

        nonconstant = which(variance > 0)

        if (length(nonconstant) > 0L) {

            result[
                cbind(nonconstant, nonconstant)
            ] = 1

        }

    }

    result
}


###### 7.2. Independence Reference Probabilities ####

.anon_missingness_independence = function(
    matrix
) {

    .anon_validate_missingness_matrix(matrix)

    probabilities = colMeans(matrix)

    result = tcrossprod(probabilities)

    dimnames(result) = list(
        colnames(matrix),
        colnames(matrix)
    )

    result
}


###### 7.3. Excess Joint Missingness ####

.anon_missingness_excess_joint = function(
    matrix
) {

    .anon_missingness_joint_probabilities(
        matrix
    ) -
        .anon_missingness_independence(
            matrix
        )
}


#### 8. Pairwise Missingness Diagnostic Tables ####

###### 8.1. Empty Pairwise Table ####

.anon_empty_missingness_pairwise_table = function() {

    data.frame(
        variable_1 = character(0),
        variable_2 = character(0),
        both_missing = integer(0),
        only_first_missing = integer(0),
        only_second_missing = integer(0),
        both_observed = integer(0),
        joint_missing_probability = numeric(0),
        independence_probability = numeric(0),
        excess_joint_probability = numeric(0),
        first_given_second_missing = numeric(0),
        second_given_first_missing = numeric(0),
        first_given_second_observed = numeric(0),
        second_given_first_observed = numeric(0),
        phi = numeric(0),
        stringsAsFactors = FALSE
    )
}


###### 8.2. Complete Pairwise Diagnostic Table ####

.anon_missingness_pairwise_table = function(
    matrix,
    joint_counts,
    conditional_missing,
    conditional_observed,
    correlations
) {

    p = ncol(matrix)

    n = nrow(matrix)

    variables = colnames(matrix)

    if (p < 2L) {

        return(
            .anon_empty_missingness_pairwise_table()
        )

    }

    probabilities = colMeans(matrix)

    missing_counts = colSums(matrix)

    pairs = utils::combn(
        seq_len(p),
        2L
    )

    rows = lapply(
        seq_len(ncol(pairs)),
        function(index) {

            i = pairs[1L, index]

            j = pairs[2L, index]

            n11 = joint_counts[i, j]

            n10 = missing_counts[i] - n11

            n01 = missing_counts[j] - n11

            n00 = n - n11 - n10 - n01

            expected =
                probabilities[i] *
                probabilities[j]

            data.frame(
                variable_1 = variables[i],
                variable_2 = variables[j],
                both_missing = n11,
                only_first_missing = n10,
                only_second_missing = n01,
                both_observed = n00,
                joint_missing_probability =
                    n11 / n,
                independence_probability =
                    expected,
                excess_joint_probability =
                    n11 / n - expected,
                first_given_second_missing =
                    conditional_missing[i, j],
                second_given_first_missing =
                    conditional_missing[j, i],
                first_given_second_observed =
                    conditional_observed[i, j],
                second_given_first_observed =
                    conditional_observed[j, i],
                phi = correlations[i, j],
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


###### 8.3. Complete Pairwise Missingness Profile ####

.anon_missingness_pairwise = function(
    matrix
) {

    .anon_validate_missingness_matrix(matrix)

    joint_counts =
        .anon_missingness_joint_counts(
            matrix
        )

    conditional_missing =
        .anon_missingness_conditional_probabilities(
            matrix
        )

    conditional_observed =
        .anon_missingness_given_observed(
            matrix
        )

    correlations =
        .anon_missingness_correlations(
            matrix
        )

    table =
        .anon_missingness_pairwise_table(
            matrix = matrix,
            joint_counts = joint_counts,
            conditional_missing =
                conditional_missing,
            conditional_observed =
                conditional_observed,
            correlations = correlations
        )

    list(
        joint_counts = joint_counts,
        joint_probabilities =
            joint_counts / nrow(matrix),
        joint_observed_probabilities =
            .anon_missingness_joint_observed(
                matrix
            ),
        conditional_missing =
            conditional_missing,
        conditional_observed =
            conditional_observed,
        correlations = correlations,
        independence =
            .anon_missingness_independence(
                matrix
            ),
        excess_joint =
            .anon_missingness_excess_joint(
                matrix
            ),
        table = table
    )
}


#### 9. Structural Missingness Diagnostics ####

###### 9.1. Empty Structural Diagnostic Table ####

.anon_empty_missingness_structural_table = function() {

    data.frame(
        variable_1 = character(0),
        variable_2 = character(0),
        relationship = character(0),
        supporting_observations = numeric(0),
        stringsAsFactors = FALSE
    )
}


###### 9.2. Identify Empirical Structural Relationships ####

.anon_missingness_structural = function(
    pairwise
) {

    table = pairwise$table

    if (nrow(table) == 0L) {

        return(
            .anon_empty_missingness_structural_table()
        )

    }

    rows = list()

    for (index in seq_len(nrow(table))) {

        row = table[index, , drop = FALSE]

        n11 = row$both_missing

        n10 = row$only_first_missing

        n01 = row$only_second_missing

        n00 = row$both_observed

        first_variable = row$variable_1

        second_variable = row$variable_2

        add_relationship = function(
            relationship,
            supporting_observations
        ) {

            data.frame(
                variable_1 = first_variable,
                variable_2 = second_variable,
                relationship = relationship,
                supporting_observations =
                    supporting_observations,
                stringsAsFactors = FALSE
            )
        }

        # Exclude trivial implications caused by
        # variables that are always missing or observed.

        first_nonconstant = (
            n11 + n10 > 0 &&
                n01 + n00 > 0
        )

        second_nonconstant = (
            n11 + n01 > 0 &&
                n10 + n00 > 0
        )

        if (
            !first_nonconstant ||
            !second_nonconstant
        ) {

            next

        }

        if (
            n10 == 0 &&
            n01 == 0 &&
            n11 > 0 &&
            n00 > 0
        ) {

            rows[[length(rows) + 1L]] =
                add_relationship(
                    relationship =
                        "identical_missingness",
                    supporting_observations =
                        n11 + n00
                )

        } else {

            if (
                n10 == 0 &&
                n11 > 0
            ) {

                rows[[length(rows) + 1L]] =
                    add_relationship(
                        relationship =
                            "first_missing_implies_second_missing",
                        supporting_observations =
                            n11
                    )

            }

            if (
                n01 == 0 &&
                n11 > 0
            ) {

                rows[[length(rows) + 1L]] =
                    add_relationship(
                        relationship =
                            "second_missing_implies_first_missing",
                        supporting_observations =
                            n11
                    )

            }

        }

        if (
            n11 == 0 &&
            n10 > 0 &&
            n01 > 0
        ) {

            rows[[length(rows) + 1L]] =
                add_relationship(
                    relationship =
                        "mutually_exclusive_missingness",
                    supporting_observations =
                        n10 + n01
                )

        }

        if (
            n00 == 0 &&
            n10 > 0 &&
            n01 > 0
        ) {

            rows[[length(rows) + 1L]] =
                add_relationship(
                    relationship =
                        "mutually_exclusive_observation",
                    supporting_observations =
                        n10 + n01
                )

        }

    }

    if (length(rows) == 0L) {

        return(
            .anon_empty_missingness_structural_table()
        )

    }

    result = do.call(
        rbind,
        rows
    )

    rownames(result) = NULL

    result
}


#### 10. Conditional Missingness Grouping ####

###### 10.1. Validate Conditioning Variables ####

.anon_validate_missingness_conditioning = function(
    data,
    target,
    predictor
) {

    .anon_validate_data(data)

    target = .anon_validate_selection(
        selection = target,
        available = names(data),
        argument = "target"
    )

    predictor = .anon_validate_selection(
        selection = predictor,
        available = names(data),
        argument = "predictor"
    )

    if (
        length(target) != 1L ||
        length(predictor) != 1L ||
        identical(target, predictor)
    ) {

        .anon_error(
            message = paste0(
                "Conditional missingness requires two ",
                "different individual variables."
            ),
            code = "ANON-M416"
        )

    }

    list(
        target = target,
        predictor = predictor
    )
}


###### 10.2. Numerical Conditioning Groups ####

.anon_missingness_numeric_groups = function(
    x,
    config = .anon_missingness_config()
) {

    x = as.numeric(x)

    valid = is.finite(x)

    groups = rep(
        NA_character_,
        length(x)
    )

    values = x[valid]

    if (length(values) == 0L) {

        return(
            list(
                groups = groups,
                grouping = "unavailable",
                n_groups = 0L
            )
        )

    }

    breaks = unique(
        as.numeric(
            stats::quantile(
                values,
                probs = seq(
                    0,
                    1,
                    length.out =
                        config$numeric_bins + 1L
                ),
                type = 7L,
                names = FALSE
            )
        )
    )

    if (length(breaks) == 1L) {

        groups[valid] = "Group 1"

        return(
            list(
                groups = groups,
                grouping = "constant_numeric",
                n_groups = 1L
            )
        )

    }

    labels = paste0(
        "Group ",
        seq_len(length(breaks) - 1L)
    )

    groups[valid] = as.character(
        cut(
            values,
            breaks = breaks,
            labels = labels,
            include.lowest = TRUE
        )
    )

    list(
        groups = groups,
        grouping = "quantile_groups",
        n_groups = length(
            unique(groups[!is.na(groups)])
        )
    )
}


###### 10.3. Categorical Conditioning Groups ####

.anon_missingness_categorical_groups = function(
    x,
    config = .anon_missingness_config()
) {

    groups = as.character(x)

    groups[is.na(x)] = NA_character_

    n_groups = length(
        unique(groups[!is.na(groups)])
    )

    if (n_groups > config$max_categories) {

        return(
            list(
                groups = NULL,
                grouping = "high_cardinality",
                n_groups = n_groups
            )
        )

    }

    list(
        groups = groups,
        grouping = "categorical",
        n_groups = n_groups
    )
}


###### 10.4. Resolve Conditioning Groups ####

.anon_missingness_groups = function(
    x,
    classification,
    config = .anon_missingness_config()
) {

    type = classification$type

    if (
        isTRUE(classification$potential_identifier) ||
        type %in% c(
            "identifier",
            "text",
            "unknown"
        )
    ) {

        return(
            list(
                groups = NULL,
                grouping = "protected_or_unsupported",
                n_groups = 0L
            )
        )

    }

    if (
        type %in% c(
            "continuous",
            "discrete",
            "count",
            "proportion",
            "date",
            "datetime",
            "duration"
        )
    ) {

        return(
            .anon_missingness_numeric_groups(
                x = x,
                config = config
            )
        )

    }

    .anon_missingness_categorical_groups(
        x = x,
        config = config
    )
}


#### 11. Conditional Missingness Profiling ####

###### 11.1. Empty Conditional Table ####

.anon_empty_missingness_conditional_table = function() {

    data.frame(
        group = character(0),
        n = integer(0),
        n_missing = integer(0),
        n_observed = integer(0),
        missing_rate = numeric(0),
        observed_rate = numeric(0),
        overall_missing_rate = numeric(0),
        missing_rate_difference = numeric(0),
        rare_group = logical(0),
        stringsAsFactors = FALSE
    )
}


###### 11.2. Construct Conditional Frequency Table ####

.anon_missingness_conditional_table = function(
    missing,
    groups,
    config = .anon_missingness_config()
) {

    valid = !is.na(groups)

    if (!any(valid)) {

        return(
            .anon_empty_missingness_conditional_table()
        )

    }

    overall = mean(
        missing[valid]
    )

    observed_groups = unique(
        groups[valid]
    )

    rows = lapply(
        observed_groups,
        function(group) {

            index = which(
                !is.na(groups) &
                    groups == group
            )

            n = length(index)

            n_missing = sum(
                missing[index]
            )

            rate = n_missing / n

            data.frame(
                group = group,
                n = n,
                n_missing = n_missing,
                n_observed = n - n_missing,
                missing_rate = rate,
                observed_rate = 1 - rate,
                overall_missing_rate = overall,
                missing_rate_difference =
                    rate - overall,
                rare_group = (
                    n < config$rare_count ||
                    n / sum(valid) <
                        config$rare_probability
                ),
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


###### 11.3. Conditional Missingness Profile ####

.anon_missingness_conditional = function(
    data,
    target,
    predictor,
    types = NULL,
    config = .anon_missingness_config()
) {

    arguments =
        .anon_validate_missingness_conditioning(
            data = data,
            target = target,
            predictor = predictor
        )

    target = arguments$target

    predictor = arguments$predictor

    classification = .anon_detect_types(
        data = data,
        types = types
    )

    predictor_classification =
        classification$details[[predictor]]

    missing = .anon_missingness_indicator(
        x = data[[target]],
        infinite_as_missing =
            config$infinite_as_missing
    )

    grouping = .anon_missingness_groups(
        x = data[[predictor]],
        classification =
            predictor_classification,
        config = config
    )

    if (!is.null(grouping$groups)) {

        predictor_missing =
            .anon_missingness_indicator(
                x = data[[predictor]],
                infinite_as_missing =
                    config$infinite_as_missing
            )

        grouping$groups[predictor_missing] =
            NA_character_

    }

    if (
        is.null(grouping$groups) ||
        !any(!is.na(grouping$groups))
    ) {

        table =
            .anon_empty_missingness_conditional_table()

        status = "not_available"

        n_conditioned = 0L

    } else {

        table =
            .anon_missingness_conditional_table(
                missing = missing,
                groups = grouping$groups,
                config = config
            )

        status = "profiled"

        n_conditioned = sum(
            !is.na(grouping$groups)
        )

    }

    maximum_difference = if (
        nrow(table) > 0L
    ) {

        max(
            abs(table$missing_rate_difference)
        )

    } else {

        NA_real_

    }

    rate_range = if (
        nrow(table) > 0L
    ) {

        diff(
            range(table$missing_rate)
        )

    } else {

        NA_real_

    }

    structure(
        list(
            target = target,
            predictor = predictor,
            predictor_type =
                predictor_classification$type,
            grouping = grouping$grouping,
            table = table,
            summary = list(
                n = nrow(data),
                n_conditioned = n_conditioned,
                n_excluded =
                    nrow(data) - n_conditioned,
                n_groups = nrow(table),
                overall_target_missing_rate =
                    mean(missing),
                maximum_absolute_difference =
                    maximum_difference,
                missing_rate_range =
                    rate_range,
                rare_groups =
                    sum(table$rare_group)
            ),
            metadata = list(
                status = status,
                local_only = TRUE,
                mechanism_identified = FALSE,
                differential_privacy = FALSE,
                export_eligible = FALSE
            )
        ),
        class = c(
            "anonymiser_conditional_missingness",
            "list"
        )
    )
}


#### 12. Missingness Dependence Diagnostics ####

.anon_missingness_diagnostics = function(
    pairwise,
    config = .anon_missingness_config()
) {

    table = pairwise$table

    defined = !is.na(table$phi)

    dependent = defined &
        abs(table$phi) >=
            config$dependence_threshold

    positive = dependent &
        table$phi > 0

    negative = dependent &
        table$phi < 0

    selected = table[
        dependent,
        ,
        drop = FALSE
    ]

    if (nrow(selected) > 0L) {

        selected = selected[
            order(
                -abs(selected$phi),
                method = "radix"
            ),
            ,
            drop = FALSE
        ]

        rownames(selected) = NULL

    }

    maximum = if (any(defined)) {

        max(
            abs(table$phi[defined])
        )

    } else {

        NA_real_

    }

    list(
        table = selected,
        structural =
            .anon_missingness_structural(
                pairwise
            ),
        summary = list(
            total_pairs = nrow(table),
            defined_correlations =
                sum(defined),
            undefined_correlations =
                sum(!defined),
            dependent_pairs =
                sum(dependent),
            positive_dependence =
                sum(positive),
            negative_dependence =
                sum(negative),
            maximum_absolute_correlation =
                maximum,
            dependence_threshold =
                config$dependence_threshold,
            formal_independence_test_performed =
                FALSE,
            mechanism_identified = FALSE
        )
    )
}


#### 13. Dataset-Level Missingness Summary ####

.anon_missingness_summary = function(
    matrix,
    variables,
    observations,
    patterns,
    diagnostics
) {

    n = nrow(matrix)

    p = ncol(matrix)

    total_cells = as.double(n) *
        as.double(p)

    total_missing = sum(matrix)

    list(
        n = n,
        p = p,
        total_cells = total_cells,
        total_missing = total_missing,
        total_observed =
            total_cells - total_missing,
        missing_rate =
            total_missing / total_cells,
        observed_rate =
            1 - total_missing / total_cells,
        variables_with_missingness =
            sum(variables$n_missing > 0),
        complete_variables =
            sum(variables$complete),
        entirely_missing_variables =
            sum(variables$all_missing),
        partially_missing_variables =
            sum(variables$partially_missing),
        complete_observations =
            observations$complete_observations,
        incomplete_observations =
            observations$incomplete_observations,
        entirely_missing_observations =
            observations$entirely_missing_observations,
        complete_observation_rate =
            observations$complete_rate,
        n_nan = sum(variables$n_nan),
        n_infinite = sum(variables$n_infinite),
        total_patterns =
            patterns$summary$total_patterns,
        rare_patterns =
            patterns$summary$rare_patterns,
        dependent_pairs =
            diagnostics$summary$dependent_pairs,
        structural_relationships =
            nrow(diagnostics$structural),
        mechanism = "undetermined"
    )
}


#### 14. Complete Dataset Missingness Profile ####

.anon_profile_missingness = function(
    data,
    rare_count = 5L,
    rare_probability = 0.01,
    max_patterns = 1000L,
    max_categories = 50L,
    numeric_bins = 5L,
    dependence_threshold = 0.30,
    infinite_as_missing = FALSE
) {

    ###### 14.1. Validate Dataset and Configuration ####

    .anon_validate_data(data)

    config = .anon_missingness_config(
        rare_count = rare_count,
        rare_probability = rare_probability,
        max_patterns = max_patterns,
        max_categories = max_categories,
        numeric_bins = numeric_bins,
        dependence_threshold =
            dependence_threshold,
        infinite_as_missing =
            infinite_as_missing
    )


    ###### 14.2. Construct Temporary Indicator Matrix ####

    matrix = .anon_missingness_matrix(
        data = data,
        infinite_as_missing =
            config$infinite_as_missing
    )


    ###### 14.3. Variable-Level Profile ####

    variables =
        .anon_missingness_variable_profile(
            data = data,
            matrix = matrix,
            config = config
        )


    ###### 14.4. Observation-Level Profile ####

    observations =
        .anon_missingness_observation_profile(
            matrix
        )


    ###### 14.5. Joint Missingness Patterns ####

    patterns =
        .anon_missingness_pattern_frequencies(
            matrix = matrix,
            config = config
        )


    ###### 14.6. Pairwise Missingness Profile ####

    pairwise =
        .anon_missingness_pairwise(
            matrix
        )


    ###### 14.7. Dependence Diagnostics ####

    diagnostics =
        .anon_missingness_diagnostics(
            pairwise = pairwise,
            config = config
        )


    ###### 14.8. Dataset Summary ####

    summary =
        .anon_missingness_summary(
            matrix = matrix,
            variables = variables,
            observations = observations,
            patterns = patterns,
            diagnostics = diagnostics
        )


    ###### 14.9. Return Aggregate Profile ####

    structure(
        list(
            variables = variables,
            observations = observations,
            patterns = patterns,
            pairwise = pairwise,
            diagnostics = diagnostics,
            summary = summary,
            configuration = config,
            metadata = list(
                status = "profiled",
                local_only = TRUE,
                original_data_retained = FALSE,
                indicator_matrix_retained = FALSE,
                observation_indices_retained = FALSE,
                mechanism_identified = FALSE,
                missingness_generated = FALSE,
                differential_privacy = FALSE,
                export_eligible = FALSE
            )
        ),
        class = c(
            "anonymiser_missingness_profile",
            "list"
        )
    )
}