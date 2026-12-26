######################################### AnonymiseR #########################################
############################## Record-Level Disclosure Assessment ############################


#### 1. Disclosure-Risk Configuration ####

###### 1.1. Default Configuration ####

.anon_disclosure_config = function(
    min_coverage = 1,
    dcr_threshold = 0.05,
    nndr_threshold = 0.10,
    rare_max_count = 2L,
    max_pairs = 1000000,
    quantiles = c(0.05, 0.25, 0.50, 0.75, 0.95)
) {

    .anon_disclosure_validate_number(
        min_coverage,
        "min_coverage",
        minimum = 0,
        maximum = 1,
        strictly_positive = TRUE
    )

    .anon_disclosure_validate_number(
        dcr_threshold,
        "dcr_threshold",
        minimum = 0,
        maximum = 1
    )

    .anon_disclosure_validate_number(
        nndr_threshold,
        "nndr_threshold",
        minimum = 0,
        maximum = 1
    )

    .anon_disclosure_validate_number(
        rare_max_count,
        "rare_max_count",
        minimum = 1,
        integer = TRUE
    )

    .anon_disclosure_validate_number(
        max_pairs,
        "max_pairs",
        minimum = 1,
        integer = TRUE
    )

    if (
        !is.numeric(quantiles) ||
        length(quantiles) == 0L ||
        any(!is.finite(quantiles)) ||
        any(quantiles < 0 | quantiles > 1) ||
        anyDuplicated(quantiles)
    ) {

        stop(
            "Invalid disclosure quantiles.",
            call. = FALSE
        )
    }

    structure(
        list(
            min_coverage = min_coverage,
            dcr_threshold = dcr_threshold,
            nndr_threshold = nndr_threshold,
            rare_max_count = rare_max_count,
            max_pairs = max_pairs,
            quantiles = sort(quantiles)
        ),
        class = "anonymiser_disclosure_config"
    )
}


###### 1.2. Numerical Configuration Validation ####

.anon_disclosure_validate_number = function(
    value,
    argument,
    minimum = -Inf,
    maximum = Inf,
    strictly_positive = FALSE,
    integer = FALSE
) {

    valid =
        is.numeric(value) &&
        length(value) == 1L &&
        is.finite(value) &&
        value >= minimum &&
        value <= maximum

    if (valid && strictly_positive) {

        valid = value > 0
    }

    if (valid && integer) {

        valid = value == floor(value)
    }

    if (!valid) {

        stop(
            paste0(
                "Invalid disclosure configuration: ",
                argument,
                "."
            ),
            call. = FALSE
        )
    }

    invisible(TRUE)
}


###### 1.3. Configuration Revalidation ####

.anon_disclosure_validate_config = function(
    config
) {

    if (
        !inherits(
            config,
            "anonymiser_disclosure_config"
        )
    ) {

        stop(
            "Invalid disclosure configuration.",
            call. = FALSE
        )
    }

    do.call(
        .anon_disclosure_config,
        unclass(config)
    )
}


#### 2. Disclosure Variable Preparation ####

###### 2.1. Numerical Variable Preparation ####

.anon_disclosure_numeric = function(
    x
) {

    result = .anon_utility_numeric_values(x)

    result[!is.finite(result)] = NA_real_

    result
}


###### 2.2. Categorical Variable Preparation ####

.anon_disclosure_categorical = function(
    x,
    family
) {

    if (identical(family, "numeric")) {

        result = as.numeric(x)

        result[!is.finite(result)] = NA_real_

        return(result)
    }

    if (identical(family, "logical")) {

        return(as.logical(x))
    }

    as.character(x)
}


###### 2.3. Variable Compatibility ####

.anon_disclosure_compatibility = function(
    original,
    synthetic,
    family
) {

    if (identical(family, "numeric")) {

        original_family =
            .anon_utility_numeric_family(original)

        synthetic_family =
            .anon_utility_numeric_family(synthetic)

    } else if (identical(family, "categorical")) {

        original_family =
            .anon_utility_categorical_family(original)

        synthetic_family =
            .anon_utility_categorical_family(synthetic)

    } else {

        return(FALSE)
    }

    !is.null(original_family) &&
        identical(
            original_family,
            synthetic_family
        )
}


###### 2.4. Numerical Reference Scaling ####

.anon_disclosure_numeric_scale = function(
    x
) {

    observed = x[is.finite(x)]

    if (length(observed) == 0L) {

        return(NULL)
    }

    bounds = range(observed)

    scale = max(abs(bounds))

    if (scale == 0) {

        scale = 1
    }

    list(
        constant = bounds[1] == bounds[2],
        scale = scale,
        range = diff(bounds / scale)
    )
}


###### 2.5. Complete Variable Preparation ####

.anon_disclosure_prepare = function(
    original,
    synthetic,
    variables = NULL,
    types = NULL
) {

    selected = .anon_utility_selection(
        original = original,
        synthetic = synthetic,
        variables = variables
    )

    detected = .anon_detect_types(
        data = original,
        types = types
    )

    original_values = list()

    synthetic_values = list()

    specifications = list()

    diagnostics = data.frame(
        variable = selected,
        family = rep(NA_character_, length(selected)),
        status = rep(NA_character_, length(selected)),
        stringsAsFactors = FALSE
    )

    for (i in seq_along(selected)) {

        variable = selected[i]

        family = .anon_utility_eligibility(
            detected$details[[variable]]
        )

        diagnostics$family[i] = family

        if (
            !family %in% c(
                "numeric",
                "categorical"
            )
        ) {

            diagnostics$status[i] = family

            next
        }

        x = original[[variable]]

        y = synthetic[[variable]]

        if (
            !.anon_disclosure_compatibility(
                original = x,
                synthetic = y,
                family = family
            )
        ) {

            diagnostics$status[i] = "incompatible"

            next
        }

        if (identical(family, "numeric")) {

            x = .anon_disclosure_numeric(x)

            y = .anon_disclosure_numeric(y)

            specifications[[variable]] = list(
                family = family,
                scaling = .anon_disclosure_numeric_scale(x)
            )

        } else {

            categorical_family =
                .anon_utility_categorical_family(x)

            x = .anon_disclosure_categorical(
                x,
                categorical_family
            )

            y = .anon_disclosure_categorical(
                y,
                categorical_family
            )

            specifications[[variable]] = list(
                family = family
            )
        }

        if (all(is.na(x))) {

            diagnostics$status[i] =
                "no_reference_observations"

            specifications[[variable]] = NULL

            next
        }

        original_values[[variable]] = x

        synthetic_values[[variable]] = y

        diagnostics$status[i] = "eligible"
    }

    list(
        original = original_values,
        synthetic = synthetic_values,
        specifications = specifications,
        variables = names(original_values),
        diagnostics = diagnostics,
        n_original = nrow(original),
        n_synthetic = nrow(synthetic)
    )
}


#### 3. Gower Distance ####

###### 3.1. Numerical Gower Component ####

.anon_disclosure_numeric_distance = function(
    x,
    y,
    scaling
) {

    result = rep(
        NA_real_,
        length(x)
    )

    if (is.na(y)) {

        return(result)
    }

    valid = !is.na(x)

    if (!any(valid)) {

        return(result)
    }

    if (
        scaling$constant ||
        scaling$range == 0
    ) {

        result[valid] = as.numeric(
            x[valid] != y
        )

        return(result)
    }

    distance = abs(
        x[valid] / scaling$scale -
            y / scaling$scale
    ) / scaling$range

    result[valid] = pmin(
        distance,
        1
    )

    result
}


###### 3.2. Categorical Gower Component ####

.anon_disclosure_categorical_distance = function(
    x,
    y
) {

    result = rep(
        NA_real_,
        length(x)
    )

    if (is.na(y)) {

        return(result)
    }

    valid = !is.na(x)

    result[valid] = as.numeric(
        x[valid] != y
    )

    result
}


###### 3.3. Mixed-Type Record Comparison ####

.anon_disclosure_compare_record = function(
    prepared,
    row,
    min_coverage = 1
) {

    n = prepared$n_original

    p = length(prepared$variables)

    total_distance = numeric(n)

    compared = integer(n)

    exact = rep(TRUE, n)

    for (variable in prepared$variables) {

        x = prepared$original[[variable]]

        y = prepared$synthetic[[variable]][row]

        specification =
            prepared$specifications[[variable]]

        if (identical(specification$family, "numeric")) {

            component =
                .anon_disclosure_numeric_distance(
                    x = x,
                    y = y,
                    scaling = specification$scaling
                )

        } else {

            component =
                .anon_disclosure_categorical_distance(
                    x = x,
                    y = y
                )
        }

        valid = !is.na(component)

        total_distance[valid] =
            total_distance[valid] +
            component[valid]

        compared[valid] =
            compared[valid] + 1L

        equal = rep(FALSE, n)

        equal[valid] = x[valid] == y

        exact = exact & equal
    }

    distance = rep(NA_real_, n)

    coverage = numeric(n)

    if (p > 0L) {

        coverage = compared / p

        eligible =
            compared > 0L &
            coverage >= min_coverage

        distance[eligible] =
            total_distance[eligible] /
            compared[eligible]

    } else {

        exact[] = FALSE
    }

    list(
        distance = distance,
        coverage = coverage,
        exact_count = sum(exact)
    )
}


#### 4. Nearest-Neighbour Diagnostics ####

###### 4.1. Distance to Closest Record ####

.anon_disclosure_dcr = function(
    distances
) {

    distances =
        distances[is.finite(distances)]

    if (length(distances) == 0L) {

        return(NA_real_)
    }

    min(distances)
}


###### 4.2. Nearest-Neighbour Distance Ratio ####

.anon_disclosure_nndr = function(
    distances
) {

    distances =
        distances[is.finite(distances)]

    if (length(distances) < 2L) {

        return(NA_real_)
    }

    ordered = sort(
        distances,
        partial = c(1L, 2L)
    )

    first = ordered[1L]

    second = ordered[2L]

    if (second == 0) {

        return(NA_real_)
    }

    first / second
}


###### 4.3. Distance Coverage ####

.anon_disclosure_closest_coverage = function(
    distances,
    coverage
) {

    valid = is.finite(distances)

    if (!any(valid)) {

        return(NA_real_)
    }

    closest = min(distances[valid])

    matched =
        valid &
        distances == closest

    # Conservative coverage in the presence of ties

    min(coverage[matched])
}


#### 5. Duplicate and Rare Record Diagnostics ####

###### 5.1. Complete Record Identification ####

.anon_disclosure_complete_records = function(
    values,
    n
) {

    if (length(values) == 0L) {

        return(rep(FALSE, n))
    }

    Reduce(
        `&`,
        lapply(
            values,
            function(x) !is.na(x)
        )
    )
}


###### 5.2. Exact Duplicate Group Frequencies ####

.anon_disclosure_duplicate_groups = function(
    values,
    n
) {

    complete =
        .anon_disclosure_complete_records(
            values,
            n
        )

    n_complete = sum(complete)

    if (n_complete == 0L) {

        return(integer(0))
    }

    observed = lapply(
        values,
        function(x) x[complete]
    )

    # Sort without converting numerical observations
    # to character strings.

    ordering = do.call(
        order,
        c(
            unname(observed),
            list(method = "radix")
        )
    )

    sorted = lapply(
        observed,
        function(x) x[ordering]
    )

    if (n_complete == 1L) {

        return(1L)
    }

    equal_previous = Reduce(
        `&`,
        lapply(
            sorted,
            function(x) {

                x[-1L] ==
                    x[-length(x)]
            }
        )
    )

    new_group = c(
        TRUE,
        !equal_previous
    )

    tabulate(
        cumsum(new_group)
    )
}


###### 5.3. Aggregated Duplicate Diagnostics ####

.anon_disclosure_duplicates = function(
    values,
    n
) {

    groups =
        .anon_disclosure_duplicate_groups(
            values,
            n
        )

    n_complete = sum(groups)

    duplicate_rows = sum(
        groups[groups > 1L]
    )

    list(
        n_total = n,
        n_complete = n_complete,
        n_incomplete = n - n_complete,
        n_unique_records = length(groups),
        n_duplicate_groups = sum(groups > 1L),
        n_duplicate_rows = duplicate_rows,
        n_excess_duplicates = sum(
            pmax(groups - 1L, 0L)
        ),
        duplicate_rate = if (n_complete > 0L) {
            duplicate_rows / n_complete
        } else {
            NA_real_
        }
    )
}


###### 5.4. Exact and Rare Match Indicators ####

.anon_disclosure_match_summary = function(
    matches,
    rare_max_count = 2L
) {

    valid = !is.na(matches)

    assessed = matches[valid]

    n_assessed = length(assessed)

    if (n_assessed == 0L) {

        return(
            list(
                n_assessed = 0L,
                n_exact_matches = NA_integer_,
                exact_match_rate = NA_real_,
                n_unique_original_matches = NA_integer_,
                n_rare_matches = NA_integer_,
                rare_match_rate = NA_real_,
                n_matched_pairs = NA_real_
            )
        )
    }

    exact = assessed > 0L

    rare =
        exact &
        assessed <= rare_max_count

    list(
        n_assessed = n_assessed,
        n_exact_matches = sum(exact),
        exact_match_rate = mean(exact),
        n_unique_original_matches = sum(
            assessed == 1L
        ),
        n_rare_matches = sum(rare),
        rare_match_rate = mean(rare),
        n_matched_pairs = sum(
            as.double(assessed)
        )
    )
}


#### 6. Aggregated Distance Diagnostics ####

###### 6.1. Distance Distribution Summary ####

.anon_disclosure_distance_summary = function(
    distances,
    threshold,
    quantiles
) {

    observed =
        distances[is.finite(distances)]

    n = length(observed)

    if (n == 0L) {

        empty_quantiles = rep(
            NA_real_,
            length(quantiles)
        )

        names(empty_quantiles) = paste0(
            quantiles * 100,
            "%"
        )

        return(
            list(
                n_assessed = 0L,
                n_unassessed = length(distances),
                minimum = NA_real_,
                maximum = NA_real_,
                mean = NA_real_,
                median = NA_real_,
                sd = NA_real_,
                quantiles = empty_quantiles,
                threshold = threshold,
                n_below_threshold = NA_integer_,
                rate_below_threshold = NA_real_
            )
        )
    }

    list(
        n_assessed = n,
        n_unassessed = length(distances) - n,
        minimum = min(observed),
        maximum = max(observed),
        mean = mean(observed),
        median = stats::median(observed),
        sd = if (n > 1L) {
            stats::sd(observed)
        } else {
            NA_real_
        },
        quantiles = stats::quantile(
            observed,
            probs = quantiles
        ),
        threshold = threshold,
        n_below_threshold = sum(
            observed < threshold
        ),
        rate_below_threshold = mean(
            observed < threshold
        )
    )
}


###### 6.2. Record-Level Comparison Engine ####

.anon_disclosure_compare_records = function(
    prepared,
    config
) {

    n = prepared$n_synthetic

    exact_matches = rep(
        NA_integer_,
        n
    )

    dcr = rep(
        NA_real_,
        n
    )

    nndr = rep(
        NA_real_,
        n
    )

    coverage = rep(
        NA_real_,
        n
    )

    pairs =
        as.double(prepared$n_original) *
        as.double(n)

    status = "assessed"

    if (length(prepared$variables) == 0L) {

        status = "no_eligible_variables"

    } else if (pairs > config$max_pairs) {

        status = "pair_limit_exceeded"

    } else {

        original_complete =
            .anon_disclosure_complete_records(
                prepared$original,
                prepared$n_original
            )

        synthetic_complete =
            .anon_disclosure_complete_records(
                prepared$synthetic,
                prepared$n_synthetic
            )

        for (i in seq_len(n)) {

            comparison =
                .anon_disclosure_compare_record(
                    prepared = prepared,
                    row = i,
                    min_coverage = config$min_coverage
                )

            dcr[i] =
                .anon_disclosure_dcr(
                    comparison$distance
                )

            nndr[i] =
                .anon_disclosure_nndr(
                    comparison$distance
                )

            coverage[i] =
                .anon_disclosure_closest_coverage(
                    distances = comparison$distance,
                    coverage = comparison$coverage
                )

            if (
                synthetic_complete[i] &&
                any(original_complete)
            ) {

                exact_matches[i] =
                    comparison$exact_count
            }
        }

        if (
            !any(is.finite(dcr)) &&
            !any(!is.na(exact_matches))
        ) {

            status = "insufficient_comparable_records"

        } else if (
            anyNA(dcr) ||
            anyNA(exact_matches) ||
            any(
                prepared$diagnostics$status !=
                    "eligible"
            ) ||
            any(coverage < 1, na.rm = TRUE)
        ) {

            status = "partially_assessed"
        }
    }

    # Return aggregate diagnostics only.

    list(
        status = status,
        n_candidate_pairs = pairs,

        exact_matches =
            .anon_disclosure_match_summary(
                matches = exact_matches,
                rare_max_count = config$rare_max_count
            ),

        dcr =
            .anon_disclosure_distance_summary(
                distances = dcr,
                threshold = config$dcr_threshold,
                quantiles = config$quantiles
            ),

        nndr =
            .anon_disclosure_distance_summary(
                distances = nndr,
                threshold = config$nndr_threshold,
                quantiles = config$quantiles
            ),

        coverage =
            .anon_disclosure_distance_summary(
                distances = coverage,
                threshold = 1,
                quantiles = config$quantiles
            ),

        nndr_unavailable_despite_dcr = sum(
            is.finite(dcr) &
                is.na(nndr)
        )
    )
}


#### 7. Complete Record-Level Disclosure Assessment ####

###### 7.1. Record-Level Assessment Engine ####

.anon_assess_record_disclosure = function(
    original,
    synthetic,
    variables = NULL,
    types = NULL,
    config = .anon_disclosure_config()
) {

    .anon_validate_data(original)

    .anon_validate_data(synthetic)

    config =
        .anon_disclosure_validate_config(
            config
        )

    prepared =
        .anon_disclosure_prepare(
            original = original,
            synthetic = synthetic,
            variables = variables,
            types = types
        )

    original_duplicates =
        .anon_disclosure_duplicates(
            values = prepared$original,
            n = prepared$n_original
        )

    synthetic_duplicates =
        .anon_disclosure_duplicates(
            values = prepared$synthetic,
            n = prepared$n_synthetic
        )

    comparison =
        .anon_disclosure_compare_records(
            prepared = prepared,
            config = config
        )

    structure(
        list(
            status = comparison$status,

            assessment = list(
                n_original = nrow(original),
                n_synthetic = nrow(synthetic),
                n_selected_variables = nrow(
                    prepared$diagnostics
                ),
                n_eligible_variables = length(
                    prepared$variables
                ),
                n_candidate_pairs =
                    comparison$n_candidate_pairs,
                scope = "selected_eligible_variables"
            ),

            variables = prepared$diagnostics,

            original_only_variables = setdiff(
                names(original),
                names(synthetic)
            ),

            synthetic_only_variables = setdiff(
                names(synthetic),
                names(original)
            ),

            exact_matches =
                comparison$exact_matches,

            duplicates = list(
                original = original_duplicates,
                synthetic = synthetic_duplicates
            ),

            dcr = comparison$dcr,

            nndr = comparison$nndr,

            coverage = comparison$coverage,

            nndr_unavailable_despite_dcr =
                comparison$nndr_unavailable_despite_dcr,

            configuration = config,

            privacy = list(
                local_only = TRUE,
                aggregate_only = TRUE,
                original_records_returned = FALSE,
                synthetic_records_returned = FALSE,
                matching_indices_returned = FALSE,
                individual_distances_returned = FALSE,
                anonymity_guaranteed = FALSE,
                differential_privacy_guaranteed = FALSE
            )
        ),
        class = "anonymiser_record_disclosure"
    )
}


#### 8. Disclosure Capability Metadata ####

###### 8.1. Default Disclosure Metadata ####

.anon_disclosure_metadata = function() {

    list(
        available = TRUE,
        performed = FALSE,
        status = "not_performed",
        local_only = TRUE,
        record_level_available = TRUE,
        exact_match_available = TRUE,
        duplicate_detection_available = TRUE,
        rare_match_available = TRUE,
        distance_available = TRUE,
        dcr_available = TRUE,
        nndr_available = TRUE,
        identity_available = FALSE,
        attribute_available = FALSE,
        record_level_assessed = FALSE,
        diagnostics = NULL
    )
}