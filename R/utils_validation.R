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