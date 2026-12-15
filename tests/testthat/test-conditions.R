#### 1. Condition Validation ####

test_that("Valid condition parameters are accepted", {

    expect_true(
        .anon_validate_condition(
            message = "Test condition.",
            code = "ANON-G001"
        )
    )

})


test_that("Invalid condition messages are rejected", {

    invalid_messages = list(
        NULL,
        NA_character_,
        "",
        " ",
        123,
        character(0),
        c("First", "Second")
    )

    for (value in invalid_messages) {

        expect_error(
            .anon_validate_condition(
                message = value,
                code = "ANON-G001"
            ),
            "Condition message must be"
        )

    }

})


test_that("Invalid condition codes are rejected", {

    invalid_codes = list(
        NULL,
        NA_character_,
        "",
        "INVALID",
        "ANON-G01",
        "ANON-G0001",
        "ANON-g001",
        123,
        character(0),
        c("ANON-G001", "ANON-G002")
    )

    for (value in invalid_codes) {

        expect_error(
            .anon_validate_condition(
                message = "Test condition.",
                code = value
            ),
            "Invalid AnonymiseR condition code"
        )

    }

})


#### 2. Condition Formatting ####

test_that("Condition messages are formatted correctly", {

    result = .anon_format_condition(
        message = "Test condition.",
        code = "ANON-G001"
    )

    expect_identical(
        result,
        "[AnonymiseR | ANON-G001] Test condition."
    )

})


#### 3. Error Handling ####

test_that("Errors contain the correct custom class", {

    expect_error(
        .anon_error("Test error."),
        class = "anonymiser_error"
    )

})


test_that("Errors contain the correct message", {

    expect_error(
        .anon_error("Test error."),
        "[AnonymiseR | ANON-G001] Test error.",
        fixed = TRUE
    )

})


test_that("Errors contain machine-readable metadata", {

    result = tryCatch(

        .anon_error(
            message = "Invalid input.",
            code = "ANON-S301",
            details = list(
                variable = "income"
            )
        ),

        anonymiser_error = function(e) e
    )

    expect_s3_class(
        result,
        "anonymiser_error"
    )

    expect_s3_class(
        result,
        "anonymiser_condition"
    )

    expect_identical(
        result$code,
        "ANON-S301"
    )

    expect_identical(
        result$details$variable,
        "income"
    )

})


#### 4. Warning Handling ####

test_that("Warnings contain the correct custom class", {

    expect_warning(
        .anon_warning("Test warning."),
        class = "anonymiser_warning"
    )

})


test_that("Warnings contain the correct message", {

    expect_warning(
        .anon_warning("Test warning."),
        "[AnonymiseR | ANON-G002] Test warning.",
        fixed = TRUE
    )

})


test_that("Warnings contain machine-readable metadata", {

    result = NULL

    withCallingHandlers(

        .anon_warning(
            message = "Potential identifier detected.",
            code = "ANON-P101",
            details = list(
                variable = "email"
            )
        ),

        anonymiser_warning = function(w) {

            result <<- w

            invokeRestart("muffleWarning")
        }

    )

    expect_s3_class(
        result,
        "anonymiser_warning"
    )

    expect_s3_class(
        result,
        "anonymiser_condition"
    )

    expect_identical(
        result$code,
        "ANON-P101"
    )

    expect_identical(
        result$details$variable,
        "email"
    )

})


#### 5. Informational Messages ####

test_that("Messages contain the correct custom class", {

    expect_message(
        .anon_message("Test message."),
        class = "anonymiser_message"
    )

})


test_that("Messages contain the correct content", {

    expect_message(
        .anon_message("Test message."),
        "[AnonymiseR | ANON-G003] Test message.",
        fixed = TRUE
    )

})


test_that("Messages contain machine-readable metadata", {

    result = NULL

    withCallingHandlers(

        .anon_message(
            message = "Generation completed.",
            code = "ANON-G003",
            details = list(
                observations = 500L
            )
        ),

        anonymiser_message = function(m) {

            result <<- m

            invokeRestart("muffleMessage")
        }

    )

    expect_s3_class(
        result,
        "anonymiser_message"
    )

    expect_s3_class(
        result,
        "anonymiser_condition"
    )

    expect_identical(
        result$code,
        "ANON-G003"
    )

    expect_identical(
        result$details$observations,
        500L
    )

})


#### 6. Standard R Compatibility ####

test_that("Custom errors remain standard R errors", {

    result = tryCatch(
        .anon_error("Test error."),
        error = function(e) e
    )

    expect_s3_class(result, "error")

    expect_s3_class(result, "condition")

})


test_that("Warnings can be suppressed normally", {

    expect_silent(

        suppressWarnings(
            .anon_warning("Test warning.")
        )

    )

})


test_that("Messages can be suppressed normally", {

    expect_silent(

        suppressMessages(
            .anon_message("Test message.")
        )

    )

})