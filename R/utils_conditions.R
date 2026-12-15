#### 1. Condition Validation ####

.anon_validate_condition = function(
    message,
    code
) {

    if (
        !is.character(message) ||
        length(message) != 1L ||
        is.na(message) ||
        !nzchar(trimws(message))
    ) {
        stop(
            "Condition message must be a non-empty character string.",
            call. = FALSE
        )
    }

    if (
        !is.character(code) ||
        length(code) != 1L ||
        is.na(code) ||
        !grepl("^ANON-[A-Z][0-9]{3}$", code)
    ) {
        stop(
            "Invalid AnonymiseR condition code.",
            call. = FALSE
        )
    }

    invisible(TRUE)
}


#### 2. Condition Formatting ####

.anon_format_condition = function(
    message,
    code
) {

    .anon_validate_condition(
        message = message,
        code = code
    )

    paste0(
        "[AnonymiseR | ",
        code,
        "] ",
        message
    )
}


#### 3. Error Handling ####

.anon_error = function(
    message,
    code = "ANON-G001",
    details = NULL,
    call = NULL
) {

    condition = structure(
        list(
            message = .anon_format_condition(
                message = message,
                code = code
            ),
            call = call,
            code = code,
            details = details
        ),
        class = c(
            "anonymiser_error",
            "anonymiser_condition",
            "error",
            "condition"
        )
    )

    stop(condition)
}


#### 4. Warning Handling ####

.anon_warning = function(
    message,
    code = "ANON-G002",
    details = NULL,
    call = NULL
) {

    condition = structure(
        list(
            message = .anon_format_condition(
                message = message,
                code = code
            ),
            call = call,
            code = code,
            details = details
        ),
        class = c(
            "anonymiser_warning",
            "anonymiser_condition",
            "warning",
            "condition"
        )
    )

    warning(condition)

    invisible(condition)
}


#### 5. Informational Messages ####

.anon_message = function(
    message,
    code = "ANON-G003",
    details = NULL,
    call = NULL
) {

    condition = structure(
        list(
            message = paste0(
                .anon_format_condition(
                    message = message,
                    code = code
                ),
                "\n"
            ),
            call = call,
            code = code,
            details = details
        ),
        class = c(
            "anonymiser_message",
            "anonymiser_condition",
            "message",
            "condition"
        )
    )

    message(condition)

    invisible(condition)
}