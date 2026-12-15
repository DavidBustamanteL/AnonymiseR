#### 1. Dataset Validation ####

.anon_validate_data = function(data) {

    if (!is.data.frame(data)) {

        .anon_error(
            message = "Input data must be a data frame.",
            code = "ANON-S301"
        )

    }

    if (nrow(data) == 0L) {

        .anon_error(
            message = "Input data must contain at least one observation.",
            code = "ANON-S302"
        )

    }

    if (ncol(data) == 0L) {

        .anon_error(
            message = "Input data must contain at least one variable.",
            code = "ANON-S303"
        )

    }

    .anon_validate_columns(data)

    invisible(TRUE)
}


#### 2. Column Validation ####

###### 2.1. Column Names ####

.anon_validate_column_names = function(data) {

    column_names = names(data)

    if (
        is.null(column_names) ||
        length(column_names) != ncol(data)
    ) {

        .anon_error(
            message = "Input data must have valid column names.",
            code = "ANON-S304"
        )

    }

    if (
        anyNA(column_names) ||
        any(!nzchar(trimws(column_names)))
    ) {

        .anon_error(
            message = "Column names cannot be missing or empty.",
            code = "ANON-S305"
        )

    }

    if (anyDuplicated(column_names) > 0L) {

        duplicated_names = unique(
            column_names[duplicated(column_names)]
        )

        .anon_error(
            message = "Duplicated column names are not allowed.",
            code = "ANON-S306",
            details = list(
                variables = duplicated_names
            )
        )

    }

    invisible(TRUE)
}


###### 2.2. Column Structures ####

.anon_validate_column_structure = function(
    x,
    variable
) {

    if (!is.null(dim(x))) {

        .anon_error(
            message = paste0(
                "Matrix and array columns are not currently supported: ",
                variable,
                "."
            ),
            code = "ANON-S307",
            details = list(
                variable = variable
            )
        )

    }

    if (
        is.list(x) &&
        !inherits(x, "POSIXlt")
    ) {

        .anon_error(
            message = paste0(
                "List columns are not currently supported: ",
                variable,
                "."
            ),
            code = "ANON-S308",
            details = list(
                variable = variable
            )
        )

    }

    if (
        is.complex(x) ||
        is.raw(x)
    ) {

        .anon_error(
            message = paste0(
                "Unsupported column type: ",
                variable,
                "."
            ),
            code = "ANON-S309",
            details = list(
                variable = variable,
                type = typeof(x)
            )
        )

    }

    supported = (
        is.numeric(x) ||
        is.logical(x) ||
        is.character(x) ||
        is.factor(x) ||
        inherits(x, "Date") ||
        inherits(x, "POSIXt") ||
        inherits(x, "difftime")
    )

    if (!supported) {

        .anon_error(
            message = paste0(
                "Unsupported column type: ",
                variable,
                "."
            ),
            code = "ANON-S309",
            details = list(
                variable = variable,
                type = typeof(x),
                class = class(x)
            )
        )

    }

    invisible(TRUE)
}


###### 2.3. Combined Column Validation ####

.anon_validate_columns = function(data) {

    .anon_validate_column_names(data)

    for (variable in names(data)) {

        .anon_validate_column_structure(
            x = data[[variable]],
            variable = variable
        )

    }

    invisible(TRUE)
}


#### 3. Sample Size Validation ####

.anon_validate_n = function(
    n,
    data
) {

    if (is.null(n)) {

        return(nrow(data))

    }

    if (
        !is.numeric(n) ||
        length(n) != 1L ||
        is.na(n) ||
        !is.finite(n) ||
        n <= 0 ||
        n != floor(n) ||
        n > .Machine$integer.max
    ) {

        .anon_error(
            message = paste0(
                "Sample size 'n' must be a positive ",
                "whole number within the supported integer range."
            ),
            code = "ANON-S310",
            details = list(
                argument = "n"
            )
        )

    }

    as.integer(n)
}


#### 4. Random Seed Validation ####

.anon_validate_seed = function(seed) {

    if (is.null(seed)) {

        return(NULL)

    }

    if (
        !is.numeric(seed) ||
        length(seed) != 1L ||
        is.na(seed) ||
        !is.finite(seed) ||
        seed != floor(seed) ||
        seed < 0 ||
        seed > .Machine$integer.max
    ) {

        .anon_error(
            message = paste0(
                "Seed must be NULL or a non-negative ",
                "whole number within the supported integer range."
            ),
            code = "ANON-S311",
            details = list(
                argument = "seed"
            )
        )

    }

    as.integer(seed)
}


#### 5. Argument Choice Validation ####

.anon_validate_choice = function(
    value,
    choices,
    argument
) {

    if (
        !is.character(value) ||
        length(value) != 1L ||
        is.na(value) ||
        !(value %in% choices)
    ) {

        .anon_error(
            message = paste0(
                "Invalid value for '",
                argument,
                "'. Allowed values are: ",
                paste(choices, collapse = ", "),
                "."
            ),
            code = "ANON-S312",
            details = list(
                argument = argument,
                choices = choices
            )
        )

    }

    value
}


#### 6. Logical Argument Validation ####

.anon_validate_logical = function(
    value,
    argument
) {

    if (
        !is.logical(value) ||
        length(value) != 1L ||
        is.na(value)
    ) {

        .anon_error(
            message = paste0(
                "Argument '",
                argument,
                "' must be TRUE or FALSE."
            ),
            code = "ANON-S313",
            details = list(
                argument = argument
            )
        )

    }

    value
}


#### 7. Numerical Argument Validation ####

.anon_validate_numeric = function(
    value,
    argument,
    minimum = -Inf,
    maximum = Inf,
    allow_null = FALSE,
    finite = TRUE,
    integer = FALSE
) {

    if (
        is.null(value) &&
        allow_null
    ) {

        return(NULL)

    }

    if (
        !is.numeric(value) ||
        length(value) != 1L ||
        is.na(value) ||
        (finite && !is.finite(value)) ||
        value < minimum ||
        value > maximum ||
        (
            integer &&
            (
                !is.finite(value) ||
                value != floor(value)
            )
        )
    ) {

        .anon_error(
            message = paste0(
                "Invalid numerical value for '",
                argument,
                "'."
            ),
            code = "ANON-S314",
            details = list(
                argument = argument,
                minimum = minimum,
                maximum = maximum,
                integer = integer,
                finite = finite
            )
        )

    }

    value
}


#### 8. Probability Validation ####

.anon_validate_probability = function(
    value,
    argument,
    allow_zero = TRUE,
    allow_one = TRUE
) {

    valid = (
        is.numeric(value) &&
        length(value) == 1L &&
        !is.na(value) &&
        is.finite(value) &&
        value >= 0 &&
        value <= 1
    )

    if (valid) {

        if (!allow_zero && value == 0) {

            valid = FALSE

        }

        if (!allow_one && value == 1) {

            valid = FALSE

        }

    }

    if (!valid) {

        lower = if (allow_zero) "[" else "("

        upper = if (allow_one) "]" else ")"

        .anon_error(
            message = paste0(
                "Argument '",
                argument,
                "' must be a probability in ",
                lower,
                "0, 1",
                upper,
                "."
            ),
            code = "ANON-S315",
            details = list(
                argument = argument,
                allow_zero = allow_zero,
                allow_one = allow_one
            )
        )

    }

    value
}


#### 9. Numerical Boundary Validation ####

.anon_validate_bounds = function(
    lower,
    upper,
    argument = "bounds",
    allow_infinite = TRUE,
    allow_equal = FALSE
) {

    lower_valid = (
        is.numeric(lower) &&
        length(lower) == 1L &&
        !is.na(lower)
    )

    upper_valid = (
        is.numeric(upper) &&
        length(upper) == 1L &&
        !is.na(upper)
    )

    valid = lower_valid && upper_valid

    if (valid) {

        if (!allow_infinite) {

            valid = (
                is.finite(lower) &&
                is.finite(upper)
            )

        }

    }

    if (valid) {

        valid = if (allow_equal) {

            lower <= upper

        } else {

            lower < upper

        }

    }

    if (!valid) {

        .anon_error(
            message = paste0(
                "Invalid numerical boundaries for '",
                argument,
                "'."
            ),
            code = "ANON-S316",
            details = list(
                argument = argument,
                allow_infinite = allow_infinite,
                allow_equal = allow_equal
            )
        )

    }

    c(
        lower = lower,
        upper = upper
    )
}


#### 10. Combined Input Validation ####

.anon_validate_inputs = function(
    data,
    n = NULL,
    seed = NULL
) {

    ###### 10.1. Dataset Validation ####

    .anon_validate_data(data)


    ###### 10.2. Sample Size Validation ####

    n = .anon_validate_n(
        n = n,
        data = data
    )


    ###### 10.3. Random Seed Validation ####

    seed = .anon_validate_seed(seed)


    ###### 10.4. Validated Output ####

    list(
        n = n,
        seed = seed,
        n_original = nrow(data),
        p_original = ncol(data),
        variables = names(data)
    )
}


#### 11. Supported Public Argument Choices ####

###### 11.1. Generation Strategies ####

.anon_supported_methods = function() {

    c(
        "auto",
        "independent",
        "conditional",
        "copula"
    )
}


###### 11.2. Dataset Structures ####

.anon_supported_structures = function() {

    c(
        "auto",
        "cross_sectional",
        "panel",
        "grouped",
        "hierarchical"
    )
}


###### 11.3. Missing-Value Strategies ####

.anon_supported_missing = function() {

    c(
        "preserve",
        "model",
        "complete"
    )
}


###### 11.4. Privacy Frameworks ####

.anon_supported_privacy = function() {

    c(
        "standard",
        "differential"
    )
}


#### 12. Differential Privacy Argument Validation ####

.anon_validate_dp_arguments = function(
    privacy,
    epsilon = NULL,
    delta = NULL
) {

    privacy = .anon_validate_choice(
        value = privacy,
        choices = .anon_supported_privacy(),
        argument = "privacy"
    )

    ###### 12.1. Standard Privacy Framework ####

    if (privacy == "standard") {

        if (
            !is.null(epsilon) ||
            !is.null(delta)
        ) {

            .anon_error(
                message = paste0(
                    "Arguments 'epsilon' and 'delta' ",
                    "require privacy = 'differential'."
                ),
                code = "ANON-D701"
            )

        }

        return(
            list(
                epsilon = NULL,
                delta = NULL
            )
        )

    }


    ###### 12.2. Differential Privacy Framework ####

    if (is.null(epsilon)) {

        .anon_error(
            message = paste0(
                "Differential privacy requires ",
                "a positive epsilon value."
            ),
            code = "ANON-D702"
        )

    }

    epsilon = .anon_validate_numeric(
        value = epsilon,
        argument = "epsilon",
        minimum = 0,
        finite = TRUE
    )

    if (epsilon <= 0) {

        .anon_error(
            message = "'epsilon' must be strictly positive.",
            code = "ANON-D702"
        )

    }

    if (is.null(delta)) {

        delta = 0

    }

    delta = .anon_validate_probability(
        value = delta,
        argument = "delta",
        allow_zero = TRUE,
        allow_one = FALSE
    )

    list(
        epsilon = epsilon,
        delta = delta
    )
}


#### 13. Constraint Specification Validation ####

.anon_validate_constraints = function(
    constraints
) {

    if (is.null(constraints)) {

        return(NULL)

    }

    if (
        !is.list(constraints) ||
        is.data.frame(constraints) ||
        !is.null(dim(constraints))
    ) {

        .anon_error(
            message = paste0(
                "Argument 'constraints' must be ",
                "NULL or a list."
            ),
            code = "ANON-C501"
        )

    }

    constraints
}


#### 14. Development Feature Availability ####

###### 14.1. Unsupported Feature Error ####

.anon_feature_unavailable = function(
    feature
) {

    .anon_error(
        message = paste0(
            "Feature '",
            feature,
            "' is not yet implemented."
        ),
        code = "ANON-G013",
        details = list(
            feature = feature
        )
    )
}


###### 14.2. Validate Available Features ####

.anon_validate_feature_availability = function(
    structure,
    missing,
    constraints,
    privacy
) {

    if (
        !(structure %in% c(
            "auto",
            "cross_sectional"
        ))
    ) {

        .anon_feature_unavailable(
            feature = paste0(
                "structure:",
                structure
            )
        )

    }

    if (missing != "preserve") {

        .anon_feature_unavailable(
            feature = paste0(
                "missing:",
                missing
            )
        )

    }

    if (
        !is.null(constraints) &&
        length(constraints) > 0L
    ) {

        .anon_feature_unavailable(
            feature = "constraints"
        )

    }

    if (privacy == "differential") {

        .anon_feature_unavailable(
            feature = "differential_privacy"
        )

    }

    invisible(TRUE)
}


#### 15. Public Argument Validation ####

.anon_validate_public_arguments = function(
    data,
    n = NULL,
    method = "auto",
    structure = "auto",
    missing = "preserve",
    constraints = NULL,
    privacy = "standard",
    epsilon = NULL,
    delta = NULL,
    seed = NULL,
    warn = TRUE
) {

    ###### 15.1. Basic Input Validation ####

    inputs = .anon_validate_inputs(
        data = data,
        n = n,
        seed = seed
    )


    ###### 15.2. Generation Strategy ####

    method = .anon_validate_choice(
        value = method,
        choices = .anon_supported_methods(),
        argument = "method"
    )


    ###### 15.3. Dataset Structure ####

    structure = .anon_validate_choice(
        value = structure,
        choices = .anon_supported_structures(),
        argument = "structure"
    )


    ###### 15.4. Missing-Value Strategy ####

    missing = .anon_validate_choice(
        value = missing,
        choices = .anon_supported_missing(),
        argument = "missing"
    )


    ###### 15.5. Constraint Specification ####

    constraints = .anon_validate_constraints(
        constraints
    )


    ###### 15.6. Privacy Framework ####

    privacy = .anon_validate_choice(
        value = privacy,
        choices = .anon_supported_privacy(),
        argument = "privacy"
    )


    ###### 15.7. Differential Privacy Parameters ####

    dp = .anon_validate_dp_arguments(
        privacy = privacy,
        epsilon = epsilon,
        delta = delta
    )


    ###### 15.8. Warning Controls ####

    warn = .anon_validate_logical(
        value = warn,
        argument = "warn"
    )


    ###### 15.9. Feature Availability ####

    .anon_validate_feature_availability(
        structure = structure,
        missing = missing,
        constraints = constraints,
        privacy = privacy
    )


    ###### 15.10. Validated Arguments ####

    list(

        n = inputs$n,

        seed = inputs$seed,

        n_original = inputs$n_original,

        p_original = inputs$p_original,

        variables = inputs$variables,

        method = method,

        structure = structure,

        missing = missing,

        constraints = constraints,

        privacy = privacy,

        epsilon = dp$epsilon,

        delta = dp$delta,

        warn = warn
    )
}