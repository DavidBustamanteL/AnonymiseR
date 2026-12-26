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

        identity_available = TRUE,
        attribute_available = TRUE,
        equivalence_classes_available = TRUE,
        k_anonymity_available = TRUE,
        l_diversity_available = TRUE,
        t_closeness_available = TRUE,
        reference_linkage_available = TRUE,
        attribute_concentration_available = TRUE,
        preserved_disclosure_available = TRUE,

        integrated_assessment_available = TRUE,
        identifier_overlap_available = TRUE,
        preliminary_warning_integration_available = TRUE,
        assessment_coverage_available = TRUE,
        risk_classification_available = TRUE,
        privacy_utility_tradeoff_available = TRUE,
        release_recommendations_available = TRUE,

        record_level_assessed = FALSE,
        identity_assessed = FALSE,
        attribute_assessed = FALSE,
        integrated_assessed = FALSE,

        release_authorised = FALSE,

        diagnostics = NULL
    )
}


#### 9. Identity and Attribute Disclosure Configuration ####

###### 9.1. Default Configuration ####

.anon_identity_config = function(
    k = 5L,
    l = 2L,
    t = 0.20,
    dominance_threshold = 0.80,
    min_sensitive_coverage = 1,
    max_t_work = 1000000
) {

    .anon_disclosure_validate_number(
        k,
        "k",
        minimum = 1,
        integer = TRUE
    )

    .anon_disclosure_validate_number(
        l,
        "l",
        minimum = 1,
        integer = TRUE
    )

    .anon_disclosure_validate_number(
        t,
        "t",
        minimum = 0,
        maximum = 1
    )

    .anon_disclosure_validate_number(
        dominance_threshold,
        "dominance_threshold",
        minimum = 0,
        maximum = 1,
        strictly_positive = TRUE
    )

    .anon_disclosure_validate_number(
        min_sensitive_coverage,
        "min_sensitive_coverage",
        minimum = 0,
        maximum = 1,
        strictly_positive = TRUE
    )

    .anon_disclosure_validate_number(
        max_t_work,
        "max_t_work",
        minimum = 1,
        integer = TRUE
    )

    structure(
        list(
            k = k,
            l = l,
            t = t,
            dominance_threshold = dominance_threshold,
            min_sensitive_coverage = min_sensitive_coverage,
            max_t_work = max_t_work
        ),
        class = "anonymiser_identity_config"
    )
}


###### 9.2. Configuration Revalidation ####

.anon_identity_validate_config = function(
    config
) {

    if (
        !inherits(
            config,
            "anonymiser_identity_config"
        )
    ) {

        stop(
            "Invalid identity disclosure configuration.",
            call. = FALSE
        )
    }

    do.call(
        .anon_identity_config,
        unclass(config)
    )
}


#### 10. Disclosure Variable Roles ####

###### 10.1. Role Selection Validation ####

.anon_identity_validate_role = function(
    variables,
    available,
    argument
) {

    if (is.null(variables)) {

        return(character(0))
    }

    if (
        !is.character(variables) ||
        anyNA(variables) ||
        any(!nzchar(variables))
    ) {

        stop(
            paste0(
                "Invalid disclosure variable selection: ",
                argument,
                "."
            ),
            call. = FALSE
        )
    }

    if (anyDuplicated(variables)) {

        stop(
            paste0(
                "Duplicated variables in ",
                argument,
                "."
            ),
            call. = FALSE
        )
    }

    unknown = setdiff(
        variables,
        available
    )

    if (length(unknown) > 0L) {

        stop(
            paste0(
                "Unknown or unavailable variables in ",
                argument,
                ": ",
                paste(unknown, collapse = ", "),
                "."
            ),
            call. = FALSE
        )
    }

    available[available %in% variables]
}


###### 10.2. Disclosure Role Preparation ####

.anon_identity_roles = function(
    original,
    synthetic,
    quasi_identifiers = NULL,
    sensitive = NULL,
    preserved = NULL
) {

    available = intersect(
        names(original),
        names(synthetic)
    )

    quasi_identifiers =
        .anon_identity_validate_role(
            quasi_identifiers,
            available,
            "quasi_identifiers"
        )

    sensitive =
        .anon_identity_validate_role(
            sensitive,
            available,
            "sensitive"
        )

    preserved =
        .anon_identity_validate_role(
            preserved,
            available,
            "preserved"
        )

    overlap = intersect(
        quasi_identifiers,
        sensitive
    )

    if (length(overlap) > 0L) {

        stop(
            paste0(
                "Variables cannot simultaneously be ",
                "quasi-identifiers and sensitive attributes: ",
                paste(overlap, collapse = ", "),
                "."
            ),
            call. = FALSE
        )
    }

    list(
        quasi_identifiers = quasi_identifiers,
        sensitive = sensitive,
        preserved = preserved
    )
}


###### 10.3. Quasi-Identifier Candidate Detection ####

.anon_identity_candidates = function(
    prepared,
    roles
) {

    result = prepared$diagnostics

    result$eligible_candidate =
        result$status == "eligible"

    result$selected_quasi_identifier =
        result$variable %in%
        roles$quasi_identifiers

    result$selected_sensitive =
        result$variable %in%
        roles$sensitive

    result$preserved =
        result$variable %in%
        roles$preserved

    result
}


###### 10.4. Explicit Role Eligibility ####

.anon_identity_validate_eligibility = function(
    prepared,
    roles
) {

    requested = union(
        roles$quasi_identifiers,
        roles$sensitive
    )

    unavailable = setdiff(
        requested,
        prepared$variables
    )

    if (length(unavailable) > 0L) {

        stop(
            paste0(
                "Ineligible disclosure variables: ",
                paste(unavailable, collapse = ", "),
                "."
            ),
            call. = FALSE
        )
    }

    invisible(TRUE)
}


#### 11. Equivalence Class Construction ####

###### 11.1. Exact Equivalence Class Identifiers ####

.anon_equivalence_ids = function(
    values,
    n
) {

    ids = rep(
        NA_integer_,
        n
    )

    complete =
        .anon_disclosure_complete_records(
            values,
            n
        )

    n_complete = sum(complete)

    if (n_complete == 0L) {

        return(ids)
    }

    observed = lapply(
        values,
        function(x) x[complete]
    )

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

        groups = 1L

    } else {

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

        groups = cumsum(
            c(
                TRUE,
                !equal_previous
            )
        )
    }

    ids[
        which(complete)[ordering]
    ] = groups

    ids
}


###### 11.2. Shared Original and Synthetic Classes ####

.anon_equivalence_shared = function(
    original_values,
    synthetic_values,
    n_original,
    n_synthetic
) {

    combined = Map(
        function(x, y) c(x, y),
        original_values,
        synthetic_values
    )

    ids = .anon_equivalence_ids(
        values = combined,
        n = n_original + n_synthetic
    )

    original_ids =
        ids[seq_len(n_original)]

    synthetic_ids =
        ids[
            n_original +
                seq_len(n_synthetic)
        ]

    n_groups = max(
        c(0L, ids),
        na.rm = TRUE
    )

    original_counts = tabulate(
        original_ids[!is.na(original_ids)],
        nbins = n_groups
    )

    synthetic_counts = tabulate(
        synthetic_ids[!is.na(synthetic_ids)],
        nbins = n_groups
    )

    list(
        original_ids = original_ids,
        synthetic_ids = synthetic_ids,
        original_counts = original_counts,
        synthetic_counts = synthetic_counts,
        n_groups = n_groups
    )
}


###### 11.3. Equivalence Class Grouping ####

.anon_equivalence_groups = function(
    ids
) {

    valid = !is.na(ids)

    split(
        which(valid),
        ids[valid],
        drop = TRUE
    )
}


###### 11.4. Aggregated Threshold Diagnostics ####

.anon_disclosure_flag_summary = function(
    flagged,
    weights
) {

    assessed =
        !is.na(flagged) &
        weights > 0

    n_assessed = sum(assessed)

    assessed_rows = sum(
        weights[assessed]
    )

    if (n_assessed == 0L) {

        return(
            list(
                n_assessed_classes = 0L,
                n_assessed_rows = 0L,
                n_flagged_classes = NA_integer_,
                n_flagged_rows = NA_integer_,
                flagged_class_rate = NA_real_,
                flagged_row_rate = NA_real_
            )
        )
    }

    violations =
        assessed & !is.na(flagged) & flagged

    flagged_rows = sum(
        weights[violations]
    )

    list(
        n_assessed_classes = n_assessed,
        n_assessed_rows = assessed_rows,

        n_flagged_classes =
            sum(violations),

        n_flagged_rows =
            flagged_rows,

        flagged_class_rate =
            sum(violations) / n_assessed,

        flagged_row_rate =
            flagged_rows / assessed_rows
    )
}


#### 12. Identity Disclosure Diagnostics ####

###### 12.1. k-Anonymity Assessment ####

.anon_assess_k_anonymity = function(
    counts,
    n_total,
    k = 5L
) {

    sizes = counts[counts > 0L]

    n_complete = sum(sizes)

    threshold =
        .anon_disclosure_flag_summary(
            flagged = sizes < k,
            weights = sizes
        )

    if (length(sizes) == 0L) {

        return(
            list(
                status = "not_assessed",
                k = k,
                n_total = n_total,
                n_complete = 0L,
                n_incomplete = n_total,
                coverage = 0,
                n_classes = 0L,
                minimum_class_size = NA_integer_,
                maximum_class_size = NA_integer_,
                median_class_size = NA_real_,
                n_unique_records = NA_integer_,
                unique_record_rate = NA_real_,
                mean_reciprocal_class_size = NA_real_,
                threshold_satisfied = NA,
                violations = threshold
            )
        )
    }

    list(
        status = if (n_complete == n_total) {
            "assessed"
        } else {
            "partially_assessed"
        },

        k = k,

        n_total = n_total,

        n_complete = n_complete,

        n_incomplete =
            n_total - n_complete,

        coverage =
            n_complete / n_total,

        n_classes =
            length(sizes),

        minimum_class_size =
            min(sizes),

        maximum_class_size =
            max(sizes),

        median_class_size =
            stats::median(sizes),

        n_unique_records =
            sum(sizes == 1L),

        unique_record_rate =
            sum(sizes == 1L) / n_complete,

        mean_reciprocal_class_size =
            length(sizes) / n_complete,

        threshold_satisfied = if (
            any(sizes < k)
        ) {
            FALSE
        } else if (n_complete < n_total) {
            NA
        } else {
            TRUE
        },

        violations = threshold
    )
}


###### 12.2. Original Reference Linkage ####

.anon_assess_reference_linkage = function(
    shared,
    k = 5L
) {

    synthetic_ids =
        shared$synthetic_ids

    n_total = length(synthetic_ids)

    complete = !is.na(synthetic_ids)

    n_complete = sum(complete)

    reference_available =
        sum(shared$original_counts) > 0L

    if (
        n_complete == 0L ||
        !reference_available
    ) {

        return(
            list(
                status = "not_assessed",
                n_synthetic = n_total,
                n_complete = n_complete,
                n_assessed = 0L,
                n_matched = NA_integer_,
                n_unmatched = NA_integer_,
                match_rate = NA_real_,
                n_unique_matches = NA_integer_,
                unique_match_rate = NA_real_,
                n_below_k = NA_integer_,
                below_k_rate = NA_real_,
                mean_reciprocal_class_size = NA_real_
            )
        )
    }

    reference_sizes =
        shared$original_counts[
            synthetic_ids[complete]
        ]

    matched =
        reference_sizes > 0L

    matched_sizes =
        reference_sizes[matched]

    n_matched = sum(matched)

    list(
        status = if (
            n_complete == n_total &&
            !anyNA(shared$original_ids)
        ) {
            "assessed"
        } else {
            "partially_assessed"
        },

        n_synthetic = n_total,

        n_complete = n_complete,

        n_assessed = n_complete,

        n_matched = n_matched,

        n_unmatched =
            sum(!matched),

        match_rate =
            mean(matched),

        n_unique_matches =
            sum(matched_sizes == 1L),

        unique_match_rate = if (
            n_matched > 0L
        ) {
            mean(matched_sizes == 1L)
        } else {
            NA_real_
        },

        n_below_k =
            sum(matched_sizes < k),

        below_k_rate = if (
            n_matched > 0L
        ) {
            mean(matched_sizes < k)
        } else {
            NA_real_
        },

        mean_reciprocal_class_size = if (
            n_matched > 0L
        ) {
            mean(1 / matched_sizes)
        } else {
            NA_real_
        }
    )
}


#### 13. Sensitive Attribute Disclosure Diagnostics ####

###### 13.1. Categorical Attribute Diversity ####

.anon_attribute_diversity = function(
    x
) {

    x = x[!is.na(x)]

    if (length(x) == 0L) {

        return(
            list(
                distinct = NA_integer_,
                entropy = NA_real_,
                effective_diversity = NA_real_,
                dominance = NA_real_
            )
        )
    }

    probabilities = tabulate(
        match(
            x,
            unique(x)
        )
    ) / length(x)

    entropy = -sum(
        probabilities *
            log(probabilities)
    )

    list(
        distinct =
            length(probabilities),

        entropy =
            entropy,

        effective_diversity =
            exp(entropy),

        dominance =
            max(probabilities)
    )
}


###### 13.2. Sensitive Attribute Reference Distribution ####

.anon_attribute_reference = function(
    x,
    family
) {

    observed = x[!is.na(x)]

    support = sort(
        unique(observed)
    )

    probabilities = if (
        length(observed) > 0L
    ) {

        tabulate(
            match(observed, support),
            nbins = length(support)
        ) / length(observed)

    } else {

        numeric(0)
    }

    scaling = if (
        identical(family, "numeric")
    ) {

        .anon_disclosure_numeric_scale(
            observed
        )

    } else {

        NULL
    }

    list(
        family = family,
        support = support,
        probabilities = probabilities,
        scaling = scaling,
        n_observed = length(observed)
    )
}


###### 13.3. Categorical t-Closeness ####

.anon_attribute_t_categorical = function(
    x,
    reference
) {

    x = x[!is.na(x)]

    if (
        length(x) == 0L ||
        reference$n_observed == 0L
    ) {

        return(NA_real_)
    }

    positions = match(
        x,
        reference$support
    )

    if (anyNA(positions)) {

        return(NA_real_)
    }

    active = sort(
        unique(positions)
    )

    probabilities = tabulate(
        match(positions, active),
        nbins = length(active)
    ) / length(x)

    distance = 1 - sum(
        pmin(
            probabilities,
            reference$probabilities[active]
        )
    )

    min(
        max(distance, 0),
        1
    )
}


###### 13.4. Numerical t-Closeness ####

.anon_attribute_t_numeric = function(
    x,
    reference
) {

    x = x[!is.na(x)]

    if (
        length(x) == 0L ||
        reference$n_observed == 0L
    ) {

        return(NA_real_)
    }

    positions = match(
        x,
        reference$support
    )

    if (anyNA(positions)) {

        return(NA_real_)
    }

    if (
        length(reference$support) == 1L
    ) {

        return(0)
    }

    if (
        is.null(reference$scaling) ||
        reference$scaling$range <= 0
    ) {

        return(NA_real_)
    }

    probabilities = tabulate(
        positions,
        nbins = length(
            reference$support
        )
    ) / length(x)

    cumulative_difference = abs(
        cumsum(
            probabilities -
                reference$probabilities
        )
    )

    support_scaled =
        reference$support /
        reference$scaling$scale

    intervals =
        diff(support_scaled) /
        reference$scaling$range

    distance = sum(
        cumulative_difference[
            -length(cumulative_difference)
        ] * intervals
    )

    min(
        max(distance, 0),
        1
    )
}


###### 13.5. Equivalence Class Attribute Assessment ####

.anon_assess_attribute_classes = function(
    x,
    ids,
    family,
    config,
    linked_counts = NULL
) {

    groups =
        .anon_equivalence_groups(ids)

    sizes = lengths(groups)

    n_groups = length(groups)

    coverage = rep(
        NA_real_,
        n_groups
    )

    distinct = rep(
        NA_real_,
        n_groups
    )

    entropy = rep(
        NA_real_,
        n_groups
    )

    effective_diversity = rep(
        NA_real_,
        n_groups
    )

    dominance = rep(
        NA_real_,
        n_groups
    )

    closeness = rep(
        NA_real_,
        n_groups
    )

    reference =
        .anon_attribute_reference(
            x = x,
            family = family
        )

    categorical =
        identical(family, "categorical")

    numeric_t_available =
        !categorical &&
        as.double(n_groups) *
            length(reference$support) <=
            config$max_t_work

    for (i in seq_along(groups)) {

        values = x[groups[[i]]]

        observed =
            values[!is.na(values)]

        coverage[i] =
            length(observed) /
            length(values)

        if (
            coverage[i] <
                config$min_sensitive_coverage ||
            length(observed) == 0L
        ) {

            next
        }

        if (categorical) {

            diversity =
                .anon_attribute_diversity(
                    observed
                )

            distinct[i] =
                diversity$distinct

            entropy[i] =
                diversity$entropy

            effective_diversity[i] =
                diversity$effective_diversity

            dominance[i] =
                diversity$dominance

            closeness[i] =
                .anon_attribute_t_categorical(
                    observed,
                    reference
                )

        } else if (numeric_t_available) {

            closeness[i] =
                .anon_attribute_t_numeric(
                    observed,
                    reference
                )
        }
    }

    list(
        coverage = coverage,
        sizes = sizes,
        distinct = distinct,
        entropy = entropy,
        effective_diversity = effective_diversity,
        dominance = dominance,
        closeness = closeness,

        t_work_limited =
            !categorical &&
            !numeric_t_available,

        linked_weights = if (
            !is.null(linked_counts)
        ) {

            linked_counts[
                as.integer(names(groups))
            ]

        } else {

            NULL
        }
    )
}


###### 13.6. Aggregated Attribute Metric Summary ####

.anon_attribute_metric_summary = function(
    values,
    weights
) {

    valid =
        is.finite(values) &
        weights > 0

    if (!any(valid)) {

        return(
            list(
                n_assessed_classes = 0L,
                n_assessed_rows = 0L,
                minimum = NA_real_,
                maximum = NA_real_,
                mean = NA_real_,
                weighted_mean = NA_real_
            )
        )
    }

    list(
        n_assessed_classes =
            sum(valid),

        n_assessed_rows =
            sum(weights[valid]),

        minimum =
            min(values[valid]),

        maximum =
            max(values[valid]),

        mean =
            mean(values[valid]),

        weighted_mean =
            stats::weighted.mean(
                values[valid],
                weights[valid]
            )
    )
}


###### 13.7. Complete Sensitive Attribute Assessment ####

.anon_assess_sensitive_attribute = function(
    x,
    ids,
    family,
    config,
    linked_counts = NULL
) {

    classes =
        .anon_assess_attribute_classes(
            x = x,
            ids = ids,
            family = family,
            config = config,
            linked_counts = linked_counts
        )

    sizes = classes$sizes

    covered =
        !is.na(classes$coverage) &
        classes$coverage >=
            config$min_sensitive_coverage

    n_covered = sum(covered)

    categorical =
        identical(family, "categorical")

    qualified_dominance =
        classes$dominance >=
        config$dominance_threshold

    linked_concentration = if (
        !is.null(classes$linked_weights) &&
        categorical
    ) {

        .anon_disclosure_flag_summary(
            flagged = qualified_dominance,
            weights = classes$linked_weights
        )

    } else {

        NULL
    }

    status = if (
        n_covered == 0L
    ) {

        "not_assessed"

    } else if (
        n_covered < length(sizes) ||
        anyNA(ids) ||
        classes$t_work_limited ||
        anyNA(classes$closeness)
    ) {

        "partially_assessed"

    } else {

        "assessed"
    }

    list(
        status = status,

        family = family,

        n_total = length(x),

        n_sensitive_observed =
            sum(!is.na(x)),

        n_complete_quasi_identifiers =
            sum(!is.na(ids)),

        n_classes =
            length(sizes),

        n_covered_classes =
            n_covered,

        n_covered_rows =
            sum(sizes[covered]),

        coverage =
            .anon_attribute_metric_summary(
                classes$coverage,
                sizes
            ),

        distinct_l_diversity = list(
            applicable = categorical,

            threshold = config$l,

            distribution =
                .anon_attribute_metric_summary(
                    classes$distinct,
                    sizes
                ),

            violations =
                .anon_disclosure_flag_summary(
                    flagged =
                        classes$distinct < config$l,
                    weights = sizes
                )
        ),

        entropy_l_diversity = list(
            applicable = categorical,

            threshold = log(config$l),

            entropy =
                .anon_attribute_metric_summary(
                    classes$entropy,
                    sizes
                ),

            effective_diversity =
                .anon_attribute_metric_summary(
                    classes$effective_diversity,
                    sizes
                ),

            violations =
                .anon_disclosure_flag_summary(
                    flagged =
                        classes$entropy <
                        log(config$l) - 1e-12,
                    weights = sizes
                )
        ),

        t_closeness = list(
            metric = if (categorical) {
                "total_variation"
            } else {
                "normalised_wasserstein"
            },

            reference = "dataset_marginal",

            threshold = config$t,

            work_limit_exceeded =
                classes$t_work_limited,

            distribution =
                .anon_attribute_metric_summary(
                    classes$closeness,
                    sizes
                ),

            violations =
                .anon_disclosure_flag_summary(
                    flagged =
                        classes$closeness > config$t,
                    weights = sizes
                )
        ),

        concentration = list(
            applicable = categorical,

            threshold =
                config$dominance_threshold,

            distribution =
                .anon_attribute_metric_summary(
                    classes$dominance,
                    sizes
                ),

            violations =
                .anon_disclosure_flag_summary(
                    flagged =
                        qualified_dominance,
                    weights = sizes
                )
        ),

        linked_concentration =
            linked_concentration
    )
}


#### 14. Preserved Variable Disclosure Assessment ####

###### 14.1. Preserved Variable Compatibility ####

.anon_preserved_prepare = function(
    original,
    synthetic,
    variables
) {

    original_values = list()

    synthetic_values = list()

    diagnostics = data.frame(
        variable = variables,
        status = rep(
            NA_character_,
            length(variables)
        ),
        stringsAsFactors = FALSE
    )

    for (i in seq_along(variables)) {

        variable = variables[i]

        x = original[[variable]]

        y = synthetic[[variable]]

        numeric_family =
            .anon_utility_numeric_family(x)

        categorical_family =
            .anon_utility_categorical_family(x)

        if (
            !is.null(numeric_family) &&
            .anon_disclosure_compatibility(
                x,
                y,
                family = "numeric"
            )
        ) {

            original_values[[variable]] =
                .anon_disclosure_numeric(x)

            synthetic_values[[variable]] =
                .anon_disclosure_numeric(y)

        } else if (
            !is.null(categorical_family) &&
            .anon_disclosure_compatibility(
                x,
                y,
                family = "categorical"
            )
        ) {

            original_values[[variable]] =
                .anon_disclosure_categorical(
                    x,
                    categorical_family
                )

            synthetic_values[[variable]] =
                .anon_disclosure_categorical(
                    y,
                    categorical_family
                )

        } else {

            diagnostics$status[i] =
                "incompatible"

            next
        }

        diagnostics$status[i] =
            "eligible"
    }

    list(
        original = original_values,
        synthetic = synthetic_values,
        diagnostics = diagnostics
    )
}


###### 14.2. Preserved Value Overlap Assessment ####

.anon_preserved_overlap = function(
    original_values,
    synthetic_values,
    n_original,
    n_synthetic,
    k
) {

    shared =
        .anon_equivalence_shared(
            original_values = original_values,
            synthetic_values = synthetic_values,
            n_original = n_original,
            n_synthetic = n_synthetic
        )

    .anon_assess_reference_linkage(
        shared = shared,
        k = k
    )
}


###### 14.3. Complete Preserved Variable Assessment ####

.anon_assess_preserved_disclosure = function(
    original,
    synthetic,
    roles,
    candidates,
    config
) {

    variables =
        roles$preserved

    prepared =
        .anon_preserved_prepare(
            original = original,
            synthetic = synthetic,
            variables = variables
        )

    diagnostics =
        prepared$diagnostics

    diagnostics$potential_identifier =
        diagnostics$variable %in%
        candidates$variable[
            candidates$status ==
                "identifier_excluded"
        ]

    diagnostics$quasi_identifier =
        diagnostics$variable %in%
        roles$quasi_identifiers

    diagnostics$sensitive =
        diagnostics$variable %in%
        roles$sensitive

    diagnostics$n_assessed =
        rep(0L, length(variables))

    diagnostics$n_original_value_matches =
        rep(NA_integer_, length(variables))

    diagnostics$original_value_match_rate =
        rep(NA_real_, length(variables))

    diagnostics$n_unique_original_matches =
        rep(NA_integer_, length(variables))

    for (i in seq_along(variables)) {

        if (
            diagnostics$status[i] !=
                "eligible"
        ) {

            next
        }

        variable = variables[i]

        overlap =
            .anon_preserved_overlap(
                original_values =
                    prepared$original[variable],

                synthetic_values =
                    prepared$synthetic[variable],

                n_original =
                    nrow(original),

                n_synthetic =
                    nrow(synthetic),

                k =
                    config$k
            )

        diagnostics$status[i] =
            overlap$status

        diagnostics$n_assessed[i] =
            overlap$n_assessed

        diagnostics$n_original_value_matches[i] =
            overlap$n_matched

        diagnostics$original_value_match_rate[i] =
            overlap$match_rate

        diagnostics$n_unique_original_matches[i] =
            overlap$n_unique_matches
    }

    joint = NULL

    joint_status = "not_requested"

    if (length(variables) > 0L) {

        if (
            length(prepared$original) ==
                length(variables)
        ) {

            joint =
                .anon_preserved_overlap(
                    original_values =
                        prepared$original,

                    synthetic_values =
                        prepared$synthetic,

                    n_original =
                        nrow(original),

                    n_synthetic =
                        nrow(synthetic),

                    k =
                        config$k
                )

            joint_status = joint$status

        } else {

            joint_status =
                "incompatible_variables"
        }
    }

    list(
        requested =
            length(variables) > 0L,

        n_preserved =
            length(variables),

        n_potential_identifiers =
            sum(
                diagnostics$potential_identifier
            ),

        n_quasi_identifiers =
            sum(
                diagnostics$quasi_identifier
            ),

        n_sensitive =
            sum(
                diagnostics$sensitive
            ),

        variables =
            diagnostics,

        joint_status =
            joint_status,

        joint_overlap =
            joint
    )
}


#### 15. Complete Identity and Attribute Disclosure Assessment ####

###### 15.1. Complete Assessment Engine ####

.anon_assess_identity_disclosure = function(
    original,
    synthetic,
    quasi_identifiers = NULL,
    sensitive = NULL,
    preserved = NULL,
    types = NULL,
    config = .anon_identity_config()
) {

    .anon_validate_data(original)

    .anon_validate_data(synthetic)

    config =
        .anon_identity_validate_config(
            config
        )

    roles =
        .anon_identity_roles(
            original = original,
            synthetic = synthetic,
            quasi_identifiers = quasi_identifiers,
            sensitive = sensitive,
            preserved = preserved
        )

    prepared =
        .anon_disclosure_prepare(
            original = original,
            synthetic = synthetic,
            types = types
        )

    .anon_identity_validate_eligibility(
        prepared = prepared,
        roles = roles
    )

    candidates =
        .anon_identity_candidates(
            prepared = prepared,
            roles = roles
        )

    shared =
        .anon_equivalence_shared(
            original_values =
                prepared$original[
                    roles$quasi_identifiers
                ],

            synthetic_values =
                prepared$synthetic[
                    roles$quasi_identifiers
                ],

            n_original =
                nrow(original),

            n_synthetic =
                nrow(synthetic)
        )

    original_identity =
        .anon_assess_k_anonymity(
            counts = shared$original_counts,
            n_total = nrow(original),
            k = config$k
        )

    synthetic_identity =
        .anon_assess_k_anonymity(
            counts = shared$synthetic_counts,
            n_total = nrow(synthetic),
            k = config$k
        )

    reference_linkage =
        .anon_assess_reference_linkage(
            shared = shared,
            k = config$k
        )

    attributes = list()

    for (variable in roles$sensitive) {

        family =
            prepared$specifications[[variable]]$family

        attributes[[variable]] = list(
            original =
                .anon_assess_sensitive_attribute(
                    x =
                        prepared$original[[variable]],

                    ids =
                        shared$original_ids,

                    family =
                        family,

                    config =
                        config,

                    linked_counts =
                        shared$synthetic_counts
                ),

            synthetic =
                .anon_assess_sensitive_attribute(
                    x =
                        prepared$synthetic[[variable]],

                    ids =
                        shared$synthetic_ids,

                    family =
                        family,

                    config =
                        config
                )
        )
    }

    preserved_assessment =
        .anon_assess_preserved_disclosure(
            original = original,
            synthetic = synthetic,
            roles = roles,
            candidates = candidates,
            config = config
        )

    attribute_complete = all(
        vapply(
            attributes,
            function(x) {

                identical(
                    x$original$status,
                    "assessed"
                ) &&
                identical(
                    x$synthetic$status,
                    "assessed"
                )
            },
            logical(1)
        )
    )

    status = if (
        length(roles$quasi_identifiers) == 0L
    ) {

        "no_quasi_identifiers"

    } else if (
        original_identity$n_complete == 0L &&
        synthetic_identity$n_complete == 0L
    ) {

        "insufficient_comparable_records"

    } else if (
        original_identity$status != "assessed" ||
        synthetic_identity$status != "assessed" ||
        reference_linkage$status != "assessed" ||
        !attribute_complete ||
        (
            preserved_assessment$requested &&
            preserved_assessment$joint_status !=
                "assessed"
        )
    ) {

        "partially_assessed"

    } else {

        "assessed"
    }

    structure(
        list(
            status = status,

            roles = roles,

            candidates = candidates,

            identity = list(
                original =
                    original_identity,

                synthetic =
                    synthetic_identity,

                reference_linkage =
                    reference_linkage
            ),

            attributes = attributes,

            preserved = preserved_assessment,

            configuration = config,

            privacy = list(
                local_only = TRUE,
                aggregate_only = TRUE,
                equivalence_class_ids_returned = FALSE,
                original_records_returned = FALSE,
                synthetic_records_returned = FALSE,
                sensitive_values_returned = FALSE,
                matching_indices_returned = FALSE,
                anonymity_guaranteed = FALSE,
                differential_privacy_guaranteed = FALSE
            )
        ),
        class = "anonymiser_identity_disclosure"
    )
}


#### 16. Integrated Privacy Assessment Configuration ####

###### 16.1. Default Integrated Privacy Configuration ####

.anon_integrated_privacy_config = function(
    max_exact_match_rate = 0,
    max_rare_match_rate = 0,
    max_low_dcr_rate = 0.05,
    max_low_nndr_rate = 0.05,
    max_k_violation_rate = 0,
    max_unique_linkage_rate = 0,
    max_reference_k_violation_rate = 0,
    max_l_violation_rate = 0,
    max_t_violation_rate = 0.05,
    max_concentration_rate = 0.05,
    max_preserved_unique_match_rate = 0,
    min_assessment_coverage = 1,
    min_utility_score = 80
) {

    rates = list(
        max_exact_match_rate = max_exact_match_rate,
        max_rare_match_rate = max_rare_match_rate,
        max_low_dcr_rate = max_low_dcr_rate,
        max_low_nndr_rate = max_low_nndr_rate,
        max_k_violation_rate = max_k_violation_rate,
        max_unique_linkage_rate = max_unique_linkage_rate,
        max_reference_k_violation_rate =
            max_reference_k_violation_rate,
        max_l_violation_rate = max_l_violation_rate,
        max_t_violation_rate = max_t_violation_rate,
        max_concentration_rate = max_concentration_rate,
        max_preserved_unique_match_rate =
            max_preserved_unique_match_rate,
        min_assessment_coverage = min_assessment_coverage
    )

    for (argument in names(rates)) {

        .anon_disclosure_validate_number(
            value = rates[[argument]],
            argument = argument,
            minimum = 0,
            maximum = 1,
            strictly_positive = identical(
                argument,
                "min_assessment_coverage"
            )
        )
    }

    .anon_disclosure_validate_number(
        value = min_utility_score,
        argument = "min_utility_score",
        minimum = 0,
        maximum = 100
    )

    structure(
        c(
            rates,
            list(
                min_utility_score = min_utility_score
            )
        ),
        class = "anonymiser_integrated_privacy_config"
    )
}


###### 16.2. Integrated Configuration Revalidation ####

.anon_integrated_privacy_validate_config = function(
    config
) {

    if (
        !inherits(
            config,
            "anonymiser_integrated_privacy_config"
        )
    ) {

        stop(
            "Invalid integrated privacy configuration.",
            call. = FALSE
        )
    }

    do.call(
        .anon_integrated_privacy_config,
        unclass(config)
    )
}


#### 17. Structured Integrated Privacy Findings ####

###### 17.1. Empty Findings Table ####

.anon_integrated_empty_findings = function() {

    data.frame(
        code = character(0),
        domain = character(0),
        variable = character(0),
        metric = character(0),
        severity = character(0),
        status = character(0),
        observed = numeric(0),
        threshold = numeric(0),
        n_assessed = numeric(0),
        recommendation = character(0),
        stringsAsFactors = FALSE
    )
}


###### 17.2. Numerical Diagnostic Availability ####

.anon_integrated_numeric_value = function(
    value
) {

    if (
        !is.numeric(value) ||
        length(value) != 1L ||
        !is.finite(value)
    ) {

        return(NA_real_)
    }

    as.numeric(value)
}


###### 17.3. Safe Diagnostic Rate ####

.anon_integrated_rate = function(
    numerator,
    denominator
) {

    numerator =
        .anon_integrated_numeric_value(
            numerator
        )

    denominator =
        .anon_integrated_numeric_value(
            denominator
        )

    if (
        is.na(numerator) ||
        is.na(denominator) ||
        denominator <= 0 ||
        numerator < 0 ||
        numerator > denominator
    ) {

        return(NA_real_)
    }

    numerator / denominator
}


###### 17.4. Structured Threshold Finding ####

.anon_integrated_finding = function(
    code,
    domain,
    metric,
    observed,
    threshold,
    severity,
    recommendation,
    variable = NA_character_,
    n_assessed = NA_real_,
    applicable = TRUE
) {

    observed =
        .anon_integrated_numeric_value(
            observed
        )

    n_assessed =
        .anon_integrated_numeric_value(
            n_assessed
        )

    status = if (!applicable) {

        "not_applicable"

    } else if (is.na(observed)) {

        "unavailable"

    } else if (observed > threshold) {

        "flagged"

    } else {

        "clear"
    }

    data.frame(
        code = code,
        domain = domain,
        variable = variable,
        metric = metric,
        severity = severity,
        status = status,
        observed = observed,
        threshold = threshold,
        n_assessed = n_assessed,
        recommendation = recommendation,
        stringsAsFactors = FALSE
    )
}


###### 17.5. Assessment Coverage Finding ####

.anon_integrated_coverage_finding = function(
    code,
    domain,
    metric,
    coverage,
    threshold,
    recommendation,
    variable = NA_character_
) {

    coverage =
        .anon_integrated_numeric_value(
            coverage
        )

    data.frame(
        code = code,
        domain = domain,
        variable = variable,
        metric = metric,
        severity = "INFO",

        status = if (
            !is.na(coverage) &&
            coverage >= threshold
        ) {

            "clear"

        } else {

            "unavailable"
        },

        observed = coverage,
        threshold = threshold,
        n_assessed = NA_real_,
        recommendation = recommendation,
        stringsAsFactors = FALSE
    )
}


###### 17.6. Findings Collection ####

.anon_integrated_collect_findings = function(
    ...
) {

    findings = list(...)

    combined = do.call(
        rbind,
        c(
            list(
                .anon_integrated_empty_findings()
            ),
            findings
        )
    )

    rownames(combined) = NULL

    unique(combined)
}


###### 17.7. Findings Severity Classification ####

.anon_integrated_risk_level = function(
    findings
) {

    flagged =
        findings$severity[
            findings$status == "flagged"
        ]

    if ("CRITICAL" %in% flagged) {

        return("critical")
    }

    if ("HIGH" %in% flagged) {

        return("high")
    }

    if (
        any(
            flagged %in% c(
                "MEDIUM",
                "LOW"
            )
        )
    ) {

        return("moderate")
    }

    if (
        nrow(findings) == 0L ||
        any(
            findings$status == "unavailable"
        ) ||
        !any(findings$status == "clear")
    ) {

        return("undetermined")
    }

    "no_threshold_exceedance"
}


###### 17.8. Aggregated Findings Summary ####

.anon_integrated_findings_summary = function(
    findings
) {

    flagged =
        findings$status == "flagged"

    list(
        n_findings = nrow(findings),

        n_flagged = sum(flagged),

        n_clear = sum(
            findings$status == "clear"
        ),

        n_unavailable = sum(
            findings$status == "unavailable"
        ),

        n_not_applicable = sum(
            findings$status == "not_applicable"
        ),

        n_critical = sum(
            flagged &
                findings$severity == "CRITICAL"
        ),

        n_high = sum(
            flagged &
                findings$severity == "HIGH"
        ),

        n_medium = sum(
            flagged &
                findings$severity == "MEDIUM"
        ),

        n_low = sum(
            flagged &
                findings$severity == "LOW"
        ),

        coverage_requirements_met =
            nrow(findings) > 0L &&
            any(
                findings$status %in%
                    c("clear", "flagged")
            ) &&
            !any(
                findings$status == "unavailable"
            ),

        risk_level =
            .anon_integrated_risk_level(
                findings
            )
    )
}


#### 18. Preliminary Privacy Warning Integration ####

###### 18.1. Preliminary Warning Summary ####

.anon_integrated_preliminary_warnings = function(
    warnings = NULL
) {

    if (is.null(warnings)) {

        return(
            list(
                supplied = FALSE,
                n_warnings = NA_integer_,
                n_blocking = NA_integer_,
                n_critical = NA_integer_,
                n_high = NA_integer_,
                n_medium = NA_integer_,
                n_low = NA_integer_,
                n_info = NA_integer_
            )
        )
    }

    if (
        !is.list(warnings) ||
        !all(
            vapply(
                warnings,
                inherits,
                logical(1),
                what = "anonymiser_privacy_warning"
            )
        )
    ) {

        stop(
            "Invalid preliminary privacy warnings.",
            call. = FALSE
        )
    }

    warnings =
        .anon_sort_warnings(
            warnings
        )

    list(
        supplied = TRUE,

        n_warnings = length(warnings),

        n_blocking = length(
            .anon_filter_warnings(
                warnings = warnings,
                blocking = TRUE
            )
        ),

        n_critical = length(
            .anon_filter_warnings(
                warnings = warnings,
                severity = "CRITICAL"
            )
        ),

        n_high = length(
            .anon_filter_warnings(
                warnings = warnings,
                severity = "HIGH"
            )
        ),

        n_medium = length(
            .anon_filter_warnings(
                warnings = warnings,
                severity = "MEDIUM"
            )
        ),

        n_low = length(
            .anon_filter_warnings(
                warnings = warnings,
                severity = "LOW"
            )
        ),

        n_info = length(
            .anon_filter_warnings(
                warnings = warnings,
                severity = "INFO"
            )
        )
    )
}


###### 18.2. Preliminary Warning Findings ####

.anon_integrated_preliminary_findings = function(
    preliminary
) {

    if (!preliminary$supplied) {

        return(
            .anon_integrated_coverage_finding(
                code = "ANON-D201",
                domain = "preliminary",
                metric = "preliminary_warning_assessment",
                coverage = NA_real_,
                threshold = 1,
                recommendation = paste(
                    "Supply the preliminary",
                    "privacy warning assessment."
                )
            )
        )
    }

    .anon_integrated_collect_findings(

        .anon_integrated_finding(
            code = "ANON-D202",
            domain = "preliminary",
            metric = "blocking_warnings",
            observed = preliminary$n_blocking,
            threshold = 0,
            severity = "CRITICAL",
            recommendation = paste(
                "Resolve all blocking",
                "privacy warnings."
            )
        ),

        .anon_integrated_finding(
            code = "ANON-D203",
            domain = "preliminary",
            metric = "critical_warnings",
            observed = preliminary$n_critical,
            threshold = 0,
            severity = "CRITICAL",
            recommendation = paste(
                "Resolve all critical",
                "privacy warnings."
            )
        ),

        .anon_integrated_finding(
            code = "ANON-D204",
            domain = "preliminary",
            metric = "high_warnings",
            observed = preliminary$n_high,
            threshold = 0,
            severity = "HIGH",
            recommendation = paste(
                "Resolve all high-severity",
                "privacy warnings."
            )
        ),

        .anon_integrated_finding(
            code = "ANON-D205",
            domain = "preliminary",
            metric = "medium_warnings",
            observed = preliminary$n_medium,
            threshold = 0,
            severity = "MEDIUM",
            recommendation = paste(
                "Review all medium-severity",
                "privacy warnings."
            )
        ),

        .anon_integrated_finding(
            code = "ANON-D206",
            domain = "preliminary",
            metric = "low_warnings",
            observed = preliminary$n_low,
            threshold = 0,
            severity = "LOW",
            recommendation = paste(
                "Review remaining",
                "low-severity privacy warnings."
            )
        )
    )
}


#### 19. Integrated Record-Level Disclosure Findings ####

###### 19.1. Exact and Rare Match Findings ####

.anon_integrated_match_findings = function(
    disclosure,
    config
) {

    matches =
        disclosure$exact_matches

    .anon_integrated_collect_findings(

        .anon_integrated_finding(
            code = "ANON-D207",
            domain = "record",
            metric = "exact_match_rate",
            observed = matches$exact_match_rate,
            threshold = config$max_exact_match_rate,
            severity = "HIGH",
            n_assessed = matches$n_assessed,
            recommendation = paste(
                "Review exact matches and verify",
                "that original observations are",
                "not unintentionally reproduced."
            )
        ),

        .anon_integrated_finding(
            code = "ANON-D208",
            domain = "record",
            metric = "rare_match_rate",
            observed = matches$rare_match_rate,
            threshold = config$max_rare_match_rate,
            severity = "HIGH",
            n_assessed = matches$n_assessed,
            recommendation = paste(
                "Reduce reproduction of rare",
                "original-record combinations."
            )
        )
    )
}


###### 19.2. Record Distance Findings ####

.anon_integrated_distance_findings = function(
    disclosure,
    config
) {

    .anon_integrated_collect_findings(

        .anon_integrated_finding(
            code = "ANON-D209",
            domain = "record",
            metric = "low_dcr_rate",
            observed =
                disclosure$dcr$rate_below_threshold,
            threshold = config$max_low_dcr_rate,
            severity = "HIGH",
            n_assessed =
                disclosure$dcr$n_assessed,
            recommendation = paste(
                "Review synthetic observations",
                "with unusually low original-record",
                "distances."
            )
        ),

        .anon_integrated_finding(
            code = "ANON-D210",
            domain = "record",
            metric = "low_nndr_rate",
            observed =
                disclosure$nndr$rate_below_threshold,
            threshold = config$max_low_nndr_rate,
            severity = "HIGH",
            n_assessed =
                disclosure$nndr$n_assessed,
            recommendation = paste(
                "Review unusually close",
                "nearest-neighbour matches."
            )
        )
    )
}


###### 19.3. Record-Level Assessment Coverage ####

.anon_integrated_record_coverage = function(
    disclosure,
    config
) {

    n_original =
        disclosure$assessment$n_original

    n_synthetic =
        disclosure$assessment$n_synthetic

    coverage = c(

        original_complete =
            .anon_integrated_rate(
                disclosure$duplicates$
                    original$n_complete,
                n_original
            ),

        exact_match =
            .anon_integrated_rate(
                disclosure$exact_matches$n_assessed,
                n_synthetic
            ),

        dcr =
            .anon_integrated_rate(
                disclosure$dcr$n_assessed,
                n_synthetic
            ),

        nndr =
            .anon_integrated_rate(
                disclosure$nndr$n_assessed,
                n_synthetic
            ),

        comparison =
            disclosure$coverage$minimum
    )

    findings = lapply(
        names(coverage),
        function(metric) {

            .anon_integrated_coverage_finding(
                code = "ANON-D211",
                domain = "record",
                metric = paste0(
                    metric,
                    "_coverage"
                ),
                coverage = coverage[[metric]],
                threshold =
                    config$min_assessment_coverage,
                recommendation = paste(
                    "Improve record comparison coverage",
                    "or explicitly review the limitations",
                    "of incomplete comparisons."
                )
            )
        }
    )

    do.call(
        .anon_integrated_collect_findings,
        findings
    )
}


###### 19.4. Complete Record-Level Findings ####

.anon_integrated_record_findings = function(
    disclosure,
    config
) {

    .anon_integrated_collect_findings(

        .anon_integrated_match_findings(
            disclosure,
            config
        ),

        .anon_integrated_distance_findings(
            disclosure,
            config
        ),

        .anon_integrated_record_coverage(
            disclosure,
            config
        )
    )
}


#### 20. Integrated Identity and Attribute Disclosure Findings ####

###### 20.1. Synthetic k-Anonymity Findings ####

.anon_integrated_k_findings = function(
    identity,
    config
) {

    synthetic =
        identity$identity$synthetic

    .anon_integrated_finding(
        code = "ANON-D212",
        domain = "identity",
        metric = "synthetic_k_violation_rate",
        observed =
            synthetic$violations$flagged_row_rate,
        threshold =
            config$max_k_violation_rate,
        severity = "MEDIUM",
        n_assessed =
            synthetic$violations$n_assessed_rows,
        recommendation = paste(
            "Review small synthetic equivalence",
            "classes and the quasi-identifier",
            "specification."
        )
    )
}


###### 20.2. Original Reference Linkage Findings ####

.anon_integrated_linkage_findings = function(
    identity,
    config
) {

    linkage =
        identity$identity$reference_linkage

    no_matches =
        isTRUE(linkage$n_assessed > 0) &&
        isTRUE(linkage$n_matched == 0)

    .anon_integrated_collect_findings(

        .anon_integrated_finding(
            code = "ANON-D213",
            domain = "identity",
            metric = "unique_reference_match_rate",
            observed = linkage$unique_match_rate,
            threshold =
                config$max_unique_linkage_rate,
            severity = "HIGH",
            n_assessed = linkage$n_matched,
            applicable = !no_matches,
            recommendation = paste(
                "Reduce synthetic quasi-identifier",
                "combinations that uniquely match",
                "original observations."
            )
        ),

        .anon_integrated_finding(
            code = "ANON-D214",
            domain = "identity",
            metric = "reference_k_violation_rate",
            observed = linkage$below_k_rate,
            threshold =
                config$max_reference_k_violation_rate,
            severity = "HIGH",
            n_assessed = linkage$n_matched,
            applicable = !no_matches,
            recommendation = paste(
                "Review synthetic records linked",
                "to small original equivalence classes."
            )
        )
    )
}


###### 20.3. Identity Assessment Coverage ####

.anon_integrated_identity_coverage = function(
    identity,
    config
) {

    original =
        identity$identity$original

    synthetic =
        identity$identity$synthetic

    linkage =
        identity$identity$reference_linkage

    coverage = c(
        original =
            original$coverage,

        synthetic =
            synthetic$coverage,

        linkage =
            .anon_integrated_rate(
                linkage$n_assessed,
                linkage$n_synthetic
            )
    )

    findings = lapply(
        names(coverage),
        function(metric) {

            .anon_integrated_coverage_finding(
                code = "ANON-D215",
                domain = "identity",
                metric = paste0(
                    metric,
                    "_identity_coverage"
                ),
                coverage = coverage[[metric]],
                threshold =
                    config$min_assessment_coverage,
                recommendation = paste(
                    "Specify appropriate",
                    "quasi-identifiers and improve",
                    "identity assessment coverage."
                )
            )
        }
    )

    do.call(
        .anon_integrated_collect_findings,
        findings
    )
}


###### 20.4. Sensitive Attribute Findings ####

.anon_integrated_attribute_findings = function(
    attribute,
    variable,
    config
) {

    synthetic =
        attribute$synthetic

    original =
        attribute$original

    categorical =
        identical(
            synthetic$family,
            "categorical"
        )

    linked =
        original$linked_concentration

    linked_available =
        categorical &&
        !is.null(linked) &&
        isTRUE(linked$n_assessed_rows > 0)

    findings =
        .anon_integrated_collect_findings(

            .anon_integrated_finding(
                code = "ANON-D216",
                domain = "attribute",
                variable = variable,
                metric = "distinct_l_violation_rate",
                observed =
                    synthetic$distinct_l_diversity$
                        violations$flagged_row_rate,
                threshold =
                    config$max_l_violation_rate,
                severity = "MEDIUM",
                applicable = categorical,
                n_assessed =
                    synthetic$distinct_l_diversity$
                        violations$n_assessed_rows,
                recommendation = paste(
                    "Review insufficient sensitive",
                    "attribute diversity."
                )
            ),

            .anon_integrated_finding(
                code = "ANON-D217",
                domain = "attribute",
                variable = variable,
                metric = "entropy_l_violation_rate",
                observed =
                    synthetic$entropy_l_diversity$
                        violations$flagged_row_rate,
                threshold =
                    config$max_l_violation_rate,
                severity = "MEDIUM",
                applicable = categorical,
                n_assessed =
                    synthetic$entropy_l_diversity$
                        violations$n_assessed_rows,
                recommendation = paste(
                    "Review imbalanced sensitive",
                    "attribute distributions."
                )
            ),

            .anon_integrated_finding(
                code = "ANON-D218",
                domain = "attribute",
                variable = variable,
                metric = "t_closeness_violation_rate",
                observed =
                    synthetic$t_closeness$
                        violations$flagged_row_rate,
                threshold =
                    config$max_t_violation_rate,
                severity = "MEDIUM",
                n_assessed =
                    synthetic$t_closeness$
                        violations$n_assessed_rows,
                recommendation = paste(
                    "Review sensitive attribute",
                    "distributions within",
                    "synthetic equivalence classes."
                )
            ),

            .anon_integrated_finding(
                code = "ANON-D219",
                domain = "attribute",
                variable = variable,
                metric = "attribute_concentration_rate",
                observed =
                    synthetic$concentration$
                        violations$flagged_row_rate,
                threshold =
                    config$max_concentration_rate,
                severity = "MEDIUM",
                applicable = categorical,
                n_assessed =
                    synthetic$concentration$
                        violations$n_assessed_rows,
                recommendation = paste(
                    "Review equivalence classes",
                    "dominated by a sensitive value."
                )
            )
        )

    if (linked_available) {

        findings =
            .anon_integrated_collect_findings(
                findings,

                .anon_integrated_finding(
                    code = "ANON-D220",
                    domain = "attribute",
                    variable = variable,
                    metric =
                        "linked_original_concentration_rate",
                    observed =
                        linked$flagged_row_rate,
                    threshold =
                        config$max_concentration_rate,
                    severity = "HIGH",
                    n_assessed =
                        linked$n_assessed_rows,
                    recommendation = paste(
                        "Review synthetic records",
                        "linked to original groups",
                        "with concentrated sensitive values."
                    )
                )
            )
    }

    findings
}


###### 20.5. Sensitive Attribute Assessment Coverage ####

.anon_integrated_attribute_coverage = function(
    attribute,
    variable,
    config
) {

    findings = lapply(
        c("original", "synthetic"),

        function(dataset) {

            result =
                attribute[[dataset]]

            coverage = min(

                .anon_integrated_rate(
                    result$n_covered_rows,
                    result$n_total
                ),

                .anon_integrated_rate(
                    result$t_closeness$
                        distribution$n_assessed_rows,
                    result$n_total
                ),

                result$coverage$minimum
            )

            .anon_integrated_coverage_finding(
                code = "ANON-D221",
                domain = "attribute",
                variable = variable,
                metric = paste0(
                    dataset,
                    "_attribute_coverage"
                ),
                coverage = coverage,
                threshold =
                    config$min_assessment_coverage,
                recommendation = paste(
                    "Improve sensitive attribute",
                    "assessment coverage."
                )
            )
        }
    )

    do.call(
        .anon_integrated_collect_findings,
        findings
    )
}


###### 20.6. Complete Identity and Attribute Findings ####

.anon_integrated_identity_findings = function(
    identity,
    config,
    sensitive_declared = FALSE
) {

    findings =
        .anon_integrated_collect_findings(

            .anon_integrated_k_findings(
                identity,
                config
            ),

            .anon_integrated_linkage_findings(
                identity,
                config
            ),

            .anon_integrated_identity_coverage(
                identity,
                config
            )
        )

    if (!sensitive_declared) {

        findings =
            .anon_integrated_collect_findings(
                findings,

                .anon_integrated_coverage_finding(
                    code = "ANON-D222",
                    domain = "attribute",
                    metric =
                        "sensitive_attribute_specification",
                    coverage = NA_real_,
                    threshold = 1,
                    recommendation = paste(
                        "Specify sensitive attributes",
                        "or explicitly declare that none",
                        "require assessment."
                    )
                )
            )
    }

    for (variable in names(identity$attributes)) {

        attribute =
            identity$attributes[[variable]]

        findings =
            .anon_integrated_collect_findings(
                findings,

                .anon_integrated_attribute_findings(
                    attribute,
                    variable,
                    config
                ),

                .anon_integrated_attribute_coverage(
                    attribute,
                    variable,
                    config
                )
            )
    }

    findings
}


#### 21. Integrated Identifier and Preserved Variable Assessment ####

###### 21.1. Potential Identifier Candidates ####

.anon_integrated_identifier_candidates = function(
    data,
    types = NULL
) {

    detected =
        .anon_detect_types(
            data = data,
            types = types
        )

    table =
        detected$types

    selected =
        table$potential_identifier %in% TRUE |
        table$type %in% "identifier"

    table$variable[selected]
}


###### 21.2. Independent Identifier Overlap Assessment ####

.anon_integrated_identifier_assessment = function(
    original,
    synthetic,
    types = NULL
) {

    original_identifiers =
        .anon_integrated_identifier_candidates(
            original,
            types
        )

    synthetic_identifiers =
        .anon_integrated_identifier_candidates(
            synthetic
        )

    variables = intersect(
        names(synthetic),
        union(
            original_identifiers,
            synthetic_identifiers
        )
    )

    result = data.frame(
        variable = variables,

        status = rep(
            NA_character_,
            length(variables)
        ),

        n_assessed = rep(
            0L,
            length(variables)
        ),

        n_matches = rep(
            NA_integer_,
            length(variables)
        ),

        match_rate = rep(
            NA_real_,
            length(variables)
        ),

        stringsAsFactors = FALSE
    )

    for (i in seq_along(variables)) {

        variable =
            variables[i]

        if (
            !variable %in%
                names(original)
        ) {

            result$status[i] =
                "no_reference"

            next
        }

        prepared =
            .anon_preserved_prepare(
                original = original,
                synthetic = synthetic,
                variables = variable
            )

        if (
            length(prepared$original) == 0L
        ) {

            result$status[i] =
                "incompatible"

            next
        }

        overlap =
            .anon_preserved_overlap(
                original_values =
                    prepared$original,

                synthetic_values =
                    prepared$synthetic,

                n_original =
                    nrow(original),

                n_synthetic =
                    nrow(synthetic),

                k =
                    1L
            )

        result$status[i] =
            overlap$status

        result$n_assessed[i] =
            overlap$n_assessed

        result$n_matches[i] =
            overlap$n_matched

        result$match_rate[i] =
            overlap$match_rate
    }

    result
}


###### 21.3. Identifier Disclosure Findings ####

.anon_integrated_identifier_findings = function(
    identifiers,
    n_synthetic,
    config
) {

    findings =
        .anon_integrated_finding(
            code = "ANON-D223",
            domain = "identifier",
            metric = "potential_identifiers_present",
            observed = nrow(identifiers),
            threshold = 0,
            severity = "MEDIUM",
            recommendation = paste(
                "Verify that remaining potential",
                "identifiers are generated identifiers",
                "rather than original personal identifiers."
            )
        )

    for (i in seq_len(nrow(identifiers))) {

        result =
            identifiers[i, , drop = FALSE]

        findings =
            .anon_integrated_collect_findings(
                findings,

                .anon_integrated_finding(
                    code = "ANON-D224",
                    domain = "identifier",
                    variable = result$variable,
                    metric = "identifier_overlap_rate",
                    observed = result$match_rate,
                    threshold = 0,
                    severity = "CRITICAL",
                    n_assessed = result$n_assessed,
                    recommendation = paste(
                        "Remove or regenerate potential",
                        "identifiers overlapping original",
                        "identifier values."
                    )
                ),

                .anon_integrated_coverage_finding(
                    code = "ANON-D225",
                    domain = "identifier",
                    variable = result$variable,
                    metric = "identifier_coverage",
                    coverage =
                        .anon_integrated_rate(
                            result$n_assessed,
                            n_synthetic
                        ),
                    threshold =
                        config$min_assessment_coverage,
                    recommendation = paste(
                        "Complete the potential identifier",
                        "overlap assessment."
                    )
                )
            )
    }

    findings
}


###### 21.4. Preserved Variable Findings ####

.anon_integrated_preserved_findings = function(
    identity,
    config,
    n_synthetic,
    preserved_declared = FALSE
) {

    preserved =
        identity$preserved

    findings =
        .anon_integrated_empty_findings()

    if (!preserved_declared) {

        findings =
            .anon_integrated_coverage_finding(
                code = "ANON-D226",
                domain = "preserved",
                metric = "preserved_variable_specification",
                coverage = NA_real_,
                threshold = 1,
                recommendation = paste(
                    "Specify preserved variables",
                    "or explicitly declare that no",
                    "original variables were preserved."
                )
            )
    }

    if (!preserved$requested) {

        return(findings)
    }

    overlap =
        preserved$joint_overlap

    findings =
        .anon_integrated_collect_findings(
            findings,

            .anon_integrated_finding(
                code = "ANON-D227",
                domain = "preserved",
                metric = "unique_preserved_match_rate",
                observed =
                    .anon_integrated_rate(
                        overlap$n_unique_matches,
                        overlap$n_assessed
                    ),
                threshold =
                    config$max_preserved_unique_match_rate,
                severity = "HIGH",
                n_assessed = overlap$n_assessed,
                recommendation = paste(
                    "Review preserved-variable combinations",
                    "that uniquely identify original records."
                )
            ),

            .anon_integrated_finding(
                code = "ANON-D228",
                domain = "preserved",
                metric = "preserved_sensitive_variables",
                observed = preserved$n_sensitive,
                threshold = 0,
                severity = "MEDIUM",
                recommendation = paste(
                    "Review whether original sensitive",
                    "values should remain unchanged."
                )
            ),

            .anon_integrated_coverage_finding(
                code = "ANON-D229",
                domain = "preserved",
                metric = "preserved_overlap_coverage",
                coverage =
                    .anon_integrated_rate(
                        overlap$n_assessed,
                        n_synthetic
                    ),
                threshold =
                    config$min_assessment_coverage,
                recommendation = paste(
                    "Complete the joint preserved-variable",
                    "overlap assessment."
                )
            )
        )

    findings
}


###### 21.5. Synthetic Variable Assessment Scope ####

.anon_integrated_scope = function(
    synthetic,
    record,
    identifiers
) {

    eligible =
        record$variables$variable[
            record$variables$status == "eligible"
        ]

    identifier_variables =
        identifiers$variable

    assessed_scope = union(
        eligible,
        identifier_variables
    )

    unassessed = setdiff(
        names(synthetic),
        assessed_scope
    )

    list(
        n_synthetic_variables =
            ncol(synthetic),

        n_record_variables =
            length(eligible),

        n_identifier_variables =
            length(identifier_variables),

        unassessed_variables =
            unassessed,

        complete_scope =
            length(unassessed) == 0L
    )
}


###### 21.6. Scope Coverage Finding ####

.anon_integrated_scope_finding = function(
    scope
) {

    .anon_integrated_coverage_finding(
        code = "ANON-D230",
        domain = "scope",
        metric = "synthetic_variable_scope",

        coverage = as.numeric(
            scope$complete_scope
        ),

        threshold = 1,

        recommendation = paste(
            "Review synthetic variables excluded",
            "from both record-level and potential",
            "identifier assessments."
        )
    )
}


#### 22. Privacy-Utility Trade-Off Assessment ####

###### 22.1. Statistical Utility Summary ####

.anon_integrated_utility_summary = function(
    utility = NULL,
    config
) {

    unavailable = list(
        supplied = FALSE,
        status = "not_assessed",
        score = NA_real_,
        original_status = NA_character_,
        weight_coverage = NA_real_,
        threshold = config$min_utility_score,
        threshold_satisfied = NA
    )

    if (is.null(utility)) {

        return(unavailable)
    }

    if (
        !inherits(
            utility,
            "anonymiser_statistical_utility"
        )
    ) {

        stop(
            "Invalid statistical utility assessment.",
            call. = FALSE
        )
    }

    overall =
        utility$overall

    score =
        .anon_integrated_numeric_value(
            overall$score
        )

    coverage =
        .anon_integrated_numeric_value(
            overall$weight_coverage
        )

    original_status = if (
        is.character(overall$status) &&
        length(overall$status) == 1L &&
        !is.na(overall$status)
    ) {

        overall$status

    } else {

        NA_character_
    }

    valid_score =
        !is.na(score) &&
        score >= 0 &&
        score <= 100

    partial =
        (
            !is.na(original_status) &&
            grepl(
                "partial",
                original_status,
                ignore.case = TRUE
            )
        ) ||
        (
            !is.na(coverage) &&
            coverage < 1
        )

    complete =
        !partial &&
        (
            (
                !is.na(original_status) &&
                tolower(original_status) %in% c(
                    "complete",
                    "complete_score",
                    "fully_assessed",
                    "assessed"
                )
            ) ||
            (
                !is.na(coverage) &&
                coverage == 1
            )
        )

    status = if (!valid_score) {

        "unavailable"

    } else if (partial) {

        "partial"

    } else if (!complete) {

        "unverified"

    } else {

        "assessed"
    }

    list(
        supplied = TRUE,

        status = status,

        score = if (valid_score) {
            score
        } else {
            NA_real_
        },

        original_status =
            original_status,

        weight_coverage =
            coverage,

        threshold =
            config$min_utility_score,

        threshold_satisfied = if (
            identical(status, "assessed")
        ) {

            score >= config$min_utility_score

        } else {

            NA
        }
    )
}


###### 22.2. Privacy-Utility Trade-Off Classification ####

.anon_integrated_tradeoff = function(
    risk_level,
    coverage_requirements_met,
    utility
) {

    status = if (
        risk_level %in%
            c("critical", "high")
    ) {

        "privacy_risk_takes_precedence"

    } else if (!coverage_requirements_met) {

        "privacy_assessment_incomplete"

    } else if (
        identical(
            risk_level,
            "moderate"
        )
    ) {

        "privacy_review_required"

    } else if (
        !identical(
            utility$status,
            "assessed"
        )
    ) {

        "utility_assessment_unavailable"

    } else if (
        !isTRUE(
            utility$threshold_satisfied
        )
    ) {

        "insufficient_statistical_utility"

    } else {

        "configured_thresholds_satisfied"
    }

    list(
        status = status,

        privacy_risk_level =
            risk_level,

        privacy_coverage_requirements_met =
            coverage_requirements_met,

        utility_status =
            utility$status,

        utility_score =
            utility$score,

        utility_threshold =
            utility$threshold,

        utility_threshold_satisfied =
            utility$threshold_satisfied,

        combined_score =
            NULL,

        utility_can_offset_privacy_risk =
            FALSE,

        release_authorised =
            FALSE
    )
}


#### 23. Integrated Release Recommendations ####

###### 23.1. Release Recommendation Classification ####

.anon_integrated_release_recommendation = function(
    summary
) {

    status = if (
        summary$risk_level %in%
            c("critical", "high")
    ) {

        "do_not_release"

    } else if (
        !summary$coverage_requirements_met
    ) {

        "assessment_incomplete"

    } else if (
        identical(
            summary$risk_level,
            "moderate"
        )
    ) {

        "review_required"

    } else {

        "manual_review_required"
    }

    recommendation = switch(
        status,

        do_not_release = paste(
            "Address high or critical disclosure",
            "findings before external sharing."
        ),

        assessment_incomplete = paste(
            "Complete unavailable privacy assessments",
            "before evaluating external sharing."
        ),

        review_required = paste(
            "Review and address the identified",
            "disclosure concerns before sharing."
        ),

        manual_review_required = paste(
            "No configured disclosure thresholds were",
            "exceeded within the assessed scope.",
            "Independent contextual privacy review",
            "remains necessary before sharing."
        )
    )

    list(
        status = status,

        recommendation =
            recommendation,

        blocking = identical(
            status,
            "do_not_release"
        ),

        assessment_incomplete =
            !summary$coverage_requirements_met,

        manual_review_required =
            TRUE,

        release_authorised =
            FALSE,

        anonymity_guaranteed =
            FALSE,

        legal_compliance_established =
            FALSE
    )
}


###### 23.2. Prioritised Privacy Recommendations ####

.anon_integrated_recommendations = function(
    findings
) {

    relevant =
        findings$status %in%
        c(
            "flagged",
            "unavailable"
        )

    selected =
        findings[relevant, , drop = FALSE]

    if (nrow(selected) == 0L) {

        return(
            data.frame(
                priority = integer(0),
                code = character(0),
                domain = character(0),
                variable = character(0),
                recommendation = character(0),
                stringsAsFactors = FALSE
            )
        )
    }

    ranks = match(
        selected$severity,
        c(
            "CRITICAL",
            "HIGH",
            "MEDIUM",
            "LOW",
            "INFO"
        )
    )

    ranks[is.na(ranks)] = 6L

    ordering =
        order(
            ranks,
            selected$code
        )

    selected =
        selected[ordering, , drop = FALSE]

    selected = unique(
        selected[
            ,
            c(
                "code",
                "domain",
                "variable",
                "recommendation"
            ),
            drop = FALSE
        ]
    )

    result = data.frame(
        priority = seq_len(
            nrow(selected)
        ),
        selected,
        row.names = NULL,
        stringsAsFactors = FALSE
    )

    result
}


#### 24. Complete Integrated Privacy Assessment ####

###### 24.1. Integrated Assessment Engine ####

.anon_assess_integrated_privacy = function(
    original,
    synthetic,
    variables = NULL,
    quasi_identifiers = NULL,
    sensitive = NULL,
    preserved = NULL,
    types = NULL,
    preliminary_warnings = NULL,
    utility = NULL,
    assess_utility = TRUE,
    record_config = .anon_disclosure_config(),
    identity_config = .anon_identity_config(),
    config = .anon_integrated_privacy_config()
) {

    .anon_validate_data(original)

    .anon_validate_data(synthetic)

    if (
        !is.logical(assess_utility) ||
        length(assess_utility) != 1L ||
        is.na(assess_utility)
    ) {

        stop(
            "Invalid assess_utility argument.",
            call. = FALSE
        )
    }

    config =
        .anon_integrated_privacy_validate_config(
            config
        )

    preliminary =
        .anon_integrated_preliminary_warnings(
            preliminary_warnings
        )

    record =
        .anon_assess_record_disclosure(
            original = original,
            synthetic = synthetic,
            variables = variables,
            types = types,
            config = record_config
        )

    identity =
        .anon_assess_identity_disclosure(
            original = original,
            synthetic = synthetic,
            quasi_identifiers = quasi_identifiers,
            sensitive = sensitive,
            preserved = preserved,
            types = types,
            config = identity_config
        )

    identifiers =
        .anon_integrated_identifier_assessment(
            original = original,
            synthetic = synthetic,
            types = types
        )

    scope =
        .anon_integrated_scope(
            synthetic = synthetic,
            record = record,
            identifiers = identifiers
        )

    findings =
        .anon_integrated_collect_findings(

            .anon_integrated_preliminary_findings(
                preliminary
            ),

            .anon_integrated_record_findings(
                record,
                config
            ),

            .anon_integrated_identity_findings(
                identity = identity,
                config = config,
                sensitive_declared =
                    !is.null(sensitive)
            ),

            .anon_integrated_identifier_findings(
                identifiers = identifiers,
                n_synthetic = nrow(synthetic),
                config = config
            ),

            .anon_integrated_preserved_findings(
                identity = identity,
                config = config,
                n_synthetic = nrow(synthetic),
                preserved_declared =
                    !is.null(preserved)
            ),

            .anon_integrated_scope_finding(
                scope
            )
        )

    summary =
        .anon_integrated_findings_summary(
            findings
        )

    if (
        is.null(utility) &&
        assess_utility
    ) {

        utility =
            .anon_assess_statistical_utility(
                original = original,
                synthetic = synthetic,
                variables = variables,
                types = types
            )
    }

    utility_summary =
        .anon_integrated_utility_summary(
            utility = utility,
            config = config
        )

    tradeoff =
        .anon_integrated_tradeoff(
            risk_level =
                summary$risk_level,

            coverage_requirements_met =
                summary$coverage_requirements_met,

            utility =
                utility_summary
        )

    release =
        .anon_integrated_release_recommendation(
            summary
        )

    recommendations =
        .anon_integrated_recommendations(
            findings
        )

    structure(
        list(
            status = if (
                summary$coverage_requirements_met
            ) {

                "assessed"

            } else {

                "partially_assessed"
            },

            assessment = list(
                n_original = nrow(original),
                n_synthetic = nrow(synthetic),
                scope = scope
            ),

            risk_level =
                summary$risk_level,

            summary =
                summary,

            findings =
                findings,

            preliminary =
                preliminary,

            record =
                record,

            identity =
                identity,

            identifiers =
                identifiers,

            utility =
                utility_summary,

            tradeoff =
                tradeoff,

            release =
                release,

            recommendations =
                recommendations,

            configuration =
                config,

            privacy = list(
                local_only = TRUE,
                aggregate_only = TRUE,
                original_records_returned = FALSE,
                synthetic_records_returned = FALSE,
                matching_indices_returned = FALSE,
                fitted_models_returned = FALSE,
                original_warning_objects_returned = FALSE,
                differential_privacy_guaranteed = FALSE,
                anonymity_guaranteed = FALSE,
                legal_compliance_established = FALSE,
                release_authorised = FALSE
            ),

            limitations = c(
                paste(
                    "Privacy thresholds are configurable",
                    "diagnostic criteria, not formal",
                    "anonymity guarantees."
                ),

                paste(
                    "Incomplete assessments cannot establish",
                    "the absence of disclosure risk."
                ),

                paste(
                    "Original-value overlap may occur",
                    "without intentional record reproduction."
                ),

                paste(
                    "High statistical utility cannot",
                    "compensate for disclosure risk."
                ),

                paste(
                    "Aggregate diagnostic results may",
                    "themselves contain sensitive information."
                ),

                paste(
                    "External sharing requires independent",
                    "contextual review and authorisation."
                )
            )
        ),

        class = "anonymiser_integrated_privacy"
    )
}