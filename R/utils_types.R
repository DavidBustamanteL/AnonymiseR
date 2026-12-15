#### 1. Supported Statistical Types ####

.anon_supported_types = function(
    include_unknown = FALSE
) {

    types = c(
        "continuous",
        "discrete",
        "count",
        "binary",
        "nominal",
        "ordinal",
        "proportion",
        "date",
        "datetime",
        "duration",
        "text",
        "identifier"
    )

    if (include_unknown) {

        types = c(
            types,
            "unknown"
        )

    }

    types
}


#### 2. Variable Name Normalisation ####

.anon_normalise_variable_name = function(
    variable
) {

    variable = gsub(
        "([a-z0-9])([A-Z])",
        "\\1_\\2",
        variable
    )

    variable = tolower(variable)

    variable = gsub(
        "[^[:alnum:]]+",
        "_",
        variable
    )

    variable = gsub(
        "^_+|_+$",
        "",
        variable
    )

    variable
}


#### 3. Variable Characteristics ####

###### 3.1. Numerical Characteristics ####

.anon_numeric_characteristics = function(
    x,
    tolerance = sqrt(.Machine$double.eps)
) {

    result = list(
        n_infinite = 0L,
        has_infinite = FALSE,
        n_finite = NA_integer_,
        integer_valued = NA,
        non_negative = NA,
        bounded_01 = NA,
        zero_rate = NA_real_,
        zero_inflated_candidate = FALSE
    )

    if (
        !is.numeric(x) ||
        is.factor(x) ||
        inherits(
            x,
            c(
                "Date",
                "POSIXt",
                "difftime"
            )
        )
    ) {

        return(result)

    }

    result$n_infinite = as.integer(
        sum(is.infinite(x))
    )

    result$has_infinite = result$n_infinite > 0L

    finite_values = x[
        is.finite(x)
    ]

    result$n_finite = length(
        finite_values
    )

    if (length(finite_values) == 0L) {

        return(result)

    }

    result$integer_valued = all(
        abs(
            finite_values -
                round(finite_values)
        ) <= tolerance
    )

    result$non_negative = all(
        finite_values >= 0
    )

    result$bounded_01 = all(
        finite_values >= 0 &
        finite_values <= 1
    )

    result$zero_rate = mean(
        finite_values == 0
    )

    result$zero_inflated_candidate = (
        isTRUE(result$integer_valued) &&
        isTRUE(result$non_negative) &&
        length(unique(finite_values)) > 2L &&
        result$zero_rate >= 0.30
    )

    result
}


###### 3.2. General Variable Characteristics ####

.anon_variable_characteristics = function(
    x
) {

    n = length(x)

    missing = is.na(x)

    observed = x[
        !missing
    ]

    n_missing = sum(missing)

    n_observed = length(observed)

    n_distinct = length(
        unique(observed)
    )

    missing_rate = if (n > 0L) {

        n_missing / n

    } else {

        NA_real_

    }

    unique_rate = if (n_observed > 0L) {

        n_distinct / n_observed

    } else {

        NA_real_

    }

    numerical = .anon_numeric_characteristics(
        x
    )

    c(

        list(
            n = n,

            n_missing = n_missing,

            n_observed = n_observed,

            n_distinct = n_distinct,

            missing_rate = missing_rate,

            unique_rate = unique_rate,

            constant = (
                n_observed > 0L &&
                n_distinct == 1L
            ),

            all_missing = n_observed == 0L,

            has_missing = n_missing > 0L,

            unique = (
                n_observed > 0L &&
                n_distinct == n_observed
            ),

            high_cardinality = (
                n_distinct >= 20L &&
                !is.na(unique_rate) &&
                unique_rate >= 0.50
            )
        ),

        numerical

    )
}


#### 4. Potential Identifier Detection ####

###### 4.1. Identifier Name Heuristics ####

.anon_identifier_name = function(
    variable
) {

    variable = .anon_normalise_variable_name(
        variable
    )

    identifier_pattern = paste0(
        "(^|_)",
        "(",
        paste(
            c(
                "id",
                "identifier",
                "uuid",
                "guid",
                "ssn",
                "passport",
                "email",
                "phone",
                "telephone"
            ),
            collapse = "|"
        ),
        ")",
        "(_|$)"
    )

    grepl(
        identifier_pattern,
        variable
    )
}


###### 4.2. Sequential Identifier Detection ####

.anon_sequential_identifier = function(
    x
) {

    if (
        !is.numeric(x) ||
        is.factor(x)
    ) {

        return(FALSE)

    }

    x = x[
        is.finite(x)
    ]

    if (length(x) < 10L) {

        return(FALSE)

    }

    if (
        anyDuplicated(x) > 0L ||
        !all(x == round(x))
    ) {

        return(FALSE)

    }

    sorted_values = sort(x)

    all(
        diff(sorted_values) == 1
    )
}


###### 4.3. Combined Identifier Assessment ####

.anon_detect_identifier = function(
    x,
    variable,
    characteristics = NULL
) {

    if (is.null(characteristics)) {

        characteristics =
            .anon_variable_characteristics(x)

    }

    name_match = .anon_identifier_name(
        variable
    )

    sequential = FALSE

    if (
        is.numeric(x) &&
        !inherits(
            x,
            c(
                "Date",
                "POSIXt",
                "difftime"
            )
        )
    ) {

        sequential =
            .anon_sequential_identifier(x)

    }

    high_cardinality_character = (
        is.character(x) &&
        characteristics$high_cardinality
    )

    reasons = character(0)

    if (name_match) {

        reasons = c(
            reasons,
            "identifier_name"
        )

    }

    if (sequential) {

        reasons = c(
            reasons,
            "sequential_unique_integers"
        )

    }

    if (high_cardinality_character) {

        reasons = c(
            reasons,
            "high_cardinality_character"
        )

    }

    potential_identifier = length(
        reasons
    ) > 0L

    list(
        potential_identifier =
            potential_identifier,

        name_match = name_match,

        sequential = sequential,

        high_cardinality_character =
            high_cardinality_character,

        reasons = reasons
    )
}


#### 5. Classification Result ####

.anon_type_result = function(
    type,
    reason,
    ambiguous = FALSE,
    alternatives = character(0)
) {

    list(
        type = type,

        reason = reason,

        ambiguous = ambiguous,

        alternatives = alternatives
    )
}


#### 6. Temporal Variable Detection ####

.anon_detect_temporal_type = function(
    x
) {

    if (inherits(x, "Date")) {

        return(
            .anon_type_result(
                type = "date",
                reason = "date_class"
            )
        )

    }

    if (inherits(x, "POSIXt")) {

        return(
            .anon_type_result(
                type = "datetime",
                reason = "datetime_class"
            )
        )

    }

    if (inherits(x, "difftime")) {

        return(
            .anon_type_result(
                type = "duration",
                reason = "difftime_class"
            )
        )

    }

    NULL
}


#### 7. Factor Variable Detection ####

.anon_detect_factor_type = function(
    x
) {

    if (is.ordered(x)) {

        return(
            .anon_type_result(
                type = "ordinal",
                reason = "ordered_factor_class"
            )
        )

    }

    if (nlevels(x) == 2L) {

        return(
            .anon_type_result(
                type = "binary",
                reason = "two_factor_levels"
            )
        )

    }

    .anon_type_result(
        type = "nominal",
        reason = "unordered_factor_class"
    )
}


#### 8. Character Variable Detection ####

.anon_detect_character_type = function(
    x,
    characteristics
) {

    if (characteristics$all_missing) {

        return(
            .anon_type_result(
                type = "unknown",
                reason = "all_missing_character",
                ambiguous = TRUE,
                alternatives = c(
                    "nominal",
                    "text",
                    "identifier"
                )
            )
        )

    }

    observed = x[
        !is.na(x)
    ]

    if (characteristics$n_distinct <= 2L) {

        return(
            .anon_type_result(
                type = if (
                    characteristics$n_distinct == 2L
                ) {

                    "binary"

                } else {

                    "nominal"

                },

                reason = "low_cardinality_character",

                ambiguous = TRUE,

                alternatives = c(
                    "nominal",
                    "text"
                )
            )
        )

    }

    character_lengths = nchar(
        observed,
        type = "chars"
    )

    contains_whitespace = grepl(
        "[[:space:]]",
        observed
    )

    long_text = median(
        character_lengths
    ) >= 40

    text_like = (
        long_text ||
        (
            median(character_lengths) >= 15 &&
            mean(contains_whitespace) >= 0.50 &&
            characteristics$high_cardinality
        )
    )

    if (text_like) {

        return(
            .anon_type_result(
                type = "text",
                reason = "free_text_characteristics",
                ambiguous = TRUE,
                alternatives = "nominal"
            )
        )

    }

    .anon_type_result(
        type = "nominal",
        reason = "categorical_character",
        ambiguous =
            characteristics$high_cardinality,
        alternatives = if (
            characteristics$high_cardinality
        ) {

            c(
                "text",
                "identifier"
            )

        } else {

            character(0)

        }
    )
}


#### 9. Numerical Variable Detection ####

###### 9.1. Discrete Measurement Name Heuristics ####

.anon_discrete_name = function(
    variable
) {

    variable = .anon_normalise_variable_name(
        variable
    )

    grepl(
        paste0(
            "(^|_)",
            "(age|year|month|day|alter|jahr)",
            "(_|$)"
        ),
        variable
    )
}


###### 9.2. Count Variable Name Heuristics ####

.anon_count_name = function(
    variable
) {

    variable = .anon_normalise_variable_name(
        variable
    )

    grepl(
        paste0(
            "(^|_)",
            "(",
            paste(
                c(
                    "count",
                    "counts",
                    "number",
                    "children",
                    "visits",
                    "events",
                    "incidents",
                    "accidents",
                    "anzahl",
                    "kinder"
                ),
                collapse = "|"
            ),
            ")",
            "(_|$)"
        ),
        variable
    )
}


###### 9.3. Proportion Name Heuristics ####

.anon_proportion_name = function(
    variable
) {

    variable = .anon_normalise_variable_name(
        variable
    )

    grepl(
        paste0(
            "(^|_)",
            "(",
            paste(
                c(
                    "proportion",
                    "share",
                    "rate",
                    "ratio",
                    "probability",
                    "fraction",
                    "anteil",
                    "quote"
                ),
                collapse = "|"
            ),
            ")",
            "(_|$)"
        ),
        variable
    )
}


###### 9.4. Combined Numerical Detection ####

.anon_detect_numeric_type = function(
    x,
    variable,
    characteristics
) {

    if (
        characteristics$all_missing ||
        is.na(characteristics$n_finite) ||
        characteristics$n_finite == 0L
    ) {

        return(
            .anon_type_result(
                type = "unknown",
                reason = "no_finite_numeric_values",
                ambiguous = TRUE,
                alternatives = c(
                    "continuous",
                    "discrete",
                    "count",
                    "binary",
                    "proportion"
                )
            )
        )

    }

    finite_values = x[
        is.finite(x)
    ]

    distinct_values = unique(
        finite_values
    )

    binary_values = (
        length(distinct_values) == 2L &&
        all(distinct_values %in% c(0, 1))
    )

    if (binary_values) {

        return(
            .anon_type_result(
                type = "binary",
                reason = "numeric_zero_one"
            )
        )

    }

    if (
        isTRUE(characteristics$integer_valued) &&
        .anon_discrete_name(variable)
    ) {

        return(
            .anon_type_result(
                type = "discrete",
                reason = "discrete_measurement_name"
            )
        )

    }

    if (
        isTRUE(characteristics$integer_valued) &&
        isTRUE(characteristics$non_negative) &&
        .anon_count_name(variable)
    ) {

        return(
            .anon_type_result(
                type = "count",
                reason = "non_negative_integer_count_name",
                ambiguous = TRUE,
                alternatives = "discrete"
            )
        )

    }

    if (
        isTRUE(characteristics$bounded_01) &&
        !isTRUE(characteristics$integer_valued) &&
        .anon_proportion_name(variable)
    ) {

        return(
            .anon_type_result(
                type = "proportion",
                reason = "bounded_numeric_proportion_name",
                ambiguous = TRUE,
                alternatives = "continuous"
            )
        )

    }

    if (isTRUE(characteristics$integer_valued)) {

        alternatives = c(
            "continuous",
            "ordinal",
            "nominal"
        )

        if (isTRUE(characteristics$non_negative)) {

            alternatives = c(
                alternatives,
                "count"
            )

        }

        return(
            .anon_type_result(
                type = "discrete",
                reason = "integer_valued_numeric",
                ambiguous = TRUE,
                alternatives = alternatives
            )
        )

    }

    .anon_type_result(
        type = "continuous",
        reason = "non_integer_numeric",
        ambiguous = isTRUE(
            characteristics$bounded_01
        ),
        alternatives = if (
            isTRUE(characteristics$bounded_01)
        ) {

            "proportion"

        } else {

            character(0)

        }
    )
}


#### 10. Manual Variable-Type Specifications ####

###### 10.1. Individual Type Validation ####

.anon_validate_type = function(
    type,
    variable
) {

    supported = .anon_supported_types()

    if (
        !is.character(type) ||
        length(type) != 1L ||
        is.na(type) ||
        !(type %in% supported)
    ) {

        .anon_error(
            message = paste0(
                "Invalid statistical type for variable '",
                variable,
                "'. Allowed types are: ",
                paste(
                    supported,
                    collapse = ", "
                ),
                "."
            ),
            code = "ANON-T801",
            details = list(
                variable = variable,
                supported_types = supported
            )
        )

    }

    type
}


###### 10.2. Type Specification Validation ####

.anon_validate_types = function(
    types,
    available
) {

    types = .anon_validate_named_specification(
        specification = types,
        available = available,
        argument = "types"
    )

    if (length(types) == 0L) {

        return(list())

    }

    result = vector(
        mode = "list",
        length = length(types)
    )

    names(result) = names(types)

    for (variable in names(types)) {

        result[[variable]] = .anon_validate_type(
            type = types[[variable]],
            variable = variable
        )

    }

    result
}


###### 10.3. Type Compatibility ####

.anon_validate_type_compatibility = function(
    x,
    type,
    variable,
    characteristics = NULL
) {

    if (is.null(characteristics)) {

        characteristics =
            .anon_variable_characteristics(x)

    }

    numerical = (
        is.numeric(x) &&
        !is.factor(x) &&
        !inherits(
            x,
            c(
                "Date",
                "POSIXt",
                "difftime"
            )
        )
    )

    compatible = switch(

        type,

        continuous = numerical,

        discrete = (
            numerical &&
            (
                is.na(characteristics$integer_valued) ||
                isTRUE(characteristics$integer_valued)
            )
        ),

        count = (
            numerical &&
            (
                is.na(characteristics$integer_valued) ||
                isTRUE(characteristics$integer_valued)
            ) &&
            (
                is.na(characteristics$non_negative) ||
                isTRUE(characteristics$non_negative)
            )
        ),

        binary = (
            characteristics$n_distinct <= 2L &&
            (
                !is.factor(x) ||
                nlevels(x) <= 2L
            )
        ),

        nominal = (
            numerical ||
            is.character(x) ||
            is.factor(x) ||
            is.logical(x)
        ),

        ordinal = (
            is.factor(x) ||
            (
                numerical &&
                (
                    is.na(characteristics$integer_valued) ||
                    isTRUE(characteristics$integer_valued)
                )
            )
        ),

        proportion = (
            numerical &&
            (
                is.na(characteristics$bounded_01) ||
                isTRUE(characteristics$bounded_01)
            )
        ),

        date = inherits(x, "Date"),

        datetime = inherits(x, "POSIXt"),

        duration = inherits(x, "difftime"),

        text = (
            is.character(x) ||
            is.factor(x)
        ),

        identifier = (
            numerical ||
            is.character(x) ||
            is.factor(x)
        ),

        FALSE
    )

    if (!isTRUE(compatible)) {

        .anon_error(
            message = paste0(
                "Statistical type '",
                type,
                "' is incompatible with variable '",
                variable,
                "'."
            ),
            code = "ANON-T802",
            details = list(
                variable = variable,
                requested_type = type,
                storage_class = class(x)
            )
        )

    }

    invisible(TRUE)
}


#### 11. Individual Variable Classification ####

.anon_detect_type = function(
    x,
    variable,
    override = NULL
) {

    ###### 11.1. Variable Characteristics ####

    characteristics =
        .anon_variable_characteristics(x)

    identifier = .anon_detect_identifier(
        x = x,
        variable = variable,
        characteristics = characteristics
    )


    ###### 11.2. Manual Type Override ####

    if (!is.null(override)) {

        override = .anon_validate_type(
            type = override,
            variable = variable
        )

        .anon_validate_type_compatibility(
            x = x,
            type = override,
            variable = variable,
            characteristics = characteristics
        )

        classification = .anon_type_result(
            type = override,
            reason = "manual_override"
        )

        source = "manual"


    ###### 11.3. Automatic Classification ####

    } else {

        source = "automatic"

        temporal = .anon_detect_temporal_type(x)

        if (!is.null(temporal)) {

            classification = temporal

        } else if (is.ordered(x)) {

            classification = .anon_detect_factor_type(x)

        } else if (
            identifier$name_match &&
            (
                is.character(x) ||
                is.factor(x) ||
                is.numeric(x)
            )
        ) {

            classification = .anon_type_result(
                type = "identifier",
                reason = "identifier_name_heuristic",
                ambiguous = TRUE,
                alternatives = c(
                    "nominal",
                    "discrete",
                    "text"
                )
            )

        } else if (is.factor(x)) {

            classification = .anon_detect_factor_type(x)

        } else if (is.logical(x)) {

            classification = .anon_type_result(
                type = "binary",
                reason = "logical_class"
            )

        } else if (is.character(x)) {

            classification = .anon_detect_character_type(
                x = x,
                characteristics = characteristics
            )

        } else if (is.numeric(x)) {

            classification = .anon_detect_numeric_type(
                x = x,
                variable = variable,
                characteristics = characteristics
            )

        } else {

            classification = .anon_type_result(
                type = "unknown",
                reason = "unsupported_classification",
                ambiguous = TRUE
            )

        }

    }


    ###### 11.4. Classification Output ####

    list(
        variable = variable,

        type = classification$type,

        source = source,

        reason = classification$reason,

        ambiguous = classification$ambiguous,

        alternatives = classification$alternatives,

        storage_type = typeof(x),

        storage_class = class(x),

        characteristics = characteristics,

        potential_identifier = (
            identifier$potential_identifier ||
            classification$type == "identifier"
        ),

        identifier_reasons = identifier$reasons
    )
}


#### 12. Dataset-Level Type Detection ####

###### 12.1. Construct Type Summary Table ####

.anon_type_summary_table = function(
    classifications
) {

    rows = lapply(

        classifications,

        function(x) {

            data.frame(

                variable = x$variable,

                type = x$type,

                source = x$source,

                storage_type = x$storage_type,

                storage_class = paste(
                    x$storage_class,
                    collapse = ", "
                ),

                n = x$characteristics$n,

                n_observed =
                    x$characteristics$n_observed,

                n_missing =
                    x$characteristics$n_missing,

                n_distinct =
                    x$characteristics$n_distinct,

                missing_rate =
                    x$characteristics$missing_rate,

                unique_rate =
                    x$characteristics$unique_rate,

                constant =
                    x$characteristics$constant,

                all_missing =
                    x$characteristics$all_missing,

                has_infinite =
                    x$characteristics$has_infinite,

                integer_valued =
                    x$characteristics$integer_valued,

                non_negative =
                    x$characteristics$non_negative,

                bounded_01 =
                    x$characteristics$bounded_01,

                zero_rate =
                    x$characteristics$zero_rate,

                unique =
                    x$characteristics$unique,

                high_cardinality =
                    x$characteristics$high_cardinality,

                potential_identifier =
                    x$potential_identifier,

                zero_inflated_candidate =
                    x$characteristics$zero_inflated_candidate,

                ambiguous =
                    x$ambiguous,

                reason =
                    x$reason,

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


###### 12.2. Combined Dataset Classification ####

.anon_detect_types = function(
    data,
    types = NULL
) {

    .anon_validate_data(data)

    available = names(data)

    types = .anon_validate_types(
        types = types,
        available = available
    )

    classifications = vector(
        mode = "list",
        length = length(available)
    )

    names(classifications) = available

    for (variable in available) {

        override = if (
            variable %in% names(types)
        ) {

            types[[variable]]

        } else {

            NULL

        }

        classifications[[variable]] =
            .anon_detect_type(
                x = data[[variable]],
                variable = variable,
                override = override
            )

    }

    type_table = .anon_type_summary_table(
        classifications
    )

    type_counts = table(
        factor(
            type_table$type,
            levels = .anon_supported_types(
                include_unknown = TRUE
            )
        )
    )

    list(

        types = type_table,

        details = classifications,

        counts = type_counts,

        overrides = types,

        summary = list(

            total = nrow(type_table),

            automatic = sum(
                type_table$source == "automatic"
            ),

            manual = sum(
                type_table$source == "manual"
            ),

            ambiguous = sum(
                type_table$ambiguous
            ),

            potential_identifiers = sum(
                type_table$potential_identifier
            ),

            constant = sum(
                type_table$constant
            ),

            all_missing = sum(
                type_table$all_missing
            ),

            unknown = sum(
                type_table$type == "unknown"
            )
        )

    )
}