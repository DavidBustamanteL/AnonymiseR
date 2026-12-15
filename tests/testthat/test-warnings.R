#### 1. Test Data ####

warning_test_data = function() {

    data.frame(

        id = 1:100,

        age = rep(
            20:39,
            5
        ),

        income = seq(
            20000.5,
            60000.5,
            length.out = 100
        ),

        email = paste0(
            "person",
            1:100,
            "@example.invalid"
        ),

        children = rep(
            0:4,
            20
        ),

        country = rep(
            c("Germany", "France"),
            50
        ),

        constant = rep(
            10,
            100
        ),

        unknown = rep(
            NA_real_,
            100
        ),

        comments = paste(
            "This is an illustrative free-text observation",
            1:100
        ),

        stringsAsFactors = FALSE
    )
}


#### 2. Severity Levels ####

test_that("Warning severity levels are correctly defined", {

    expect_identical(

        .anon_warning_levels(),

        c(
            "INFO",
            "LOW",
            "MEDIUM",
            "HIGH",
            "CRITICAL"
        )
    )

})


test_that("Severity ranks are ordered correctly", {

    expect_identical(
        .anon_severity_rank("INFO"),
        1L
    )

    expect_identical(
        .anon_severity_rank("LOW"),
        2L
    )

    expect_identical(
        .anon_severity_rank("MEDIUM"),
        3L
    )

    expect_identical(
        .anon_severity_rank("HIGH"),
        4L
    )

    expect_identical(
        .anon_severity_rank("CRITICAL"),
        5L
    )

})


test_that("Invalid warning severities are rejected", {

    invalid = list(

        NULL,

        NA_character_,

        "",

        "high",

        "INVALID",

        1,

        TRUE,

        character(0),

        c("LOW", "HIGH")
    )

    for (value in invalid) {

        expect_error(

            .anon_validate_severity(value),

            "ANON-G004"
        )

    }

})


#### 3. Warning Registry ####

test_that("Warning registry contains unique codes", {

    registry = .anon_warning_registry()

    expect_equal(
        nrow(registry),
        12
    )

    expect_equal(
        anyDuplicated(registry$code),
        0
    )

    expect_equal(
        anyDuplicated(registry$category),
        0
    )

    expect_true(

        all(
            registry$severity %in%
                .anon_warning_levels()
        )
    )

})


test_that("Registry lookup returns the correct definition", {

    result = .anon_warning_definition(
        "ANON-P101"
    )

    expect_identical(
        result$severity,
        "CRITICAL"
    )

    expect_identical(
        result$category,
        "direct_identifier"
    )

    expect_true(
        result$blocking
    )

})


test_that("Unknown warning codes are rejected", {

    for (
        code in list(
            "ANON-P999",
            "",
            NULL,
            NA_character_,
            1
        )
    ) {

        expect_error(

            .anon_warning_definition(code),

            "ANON-G005"
        )

    }

})


#### 4. Warning Component Validation ####

###### 4.1. Variables ####

test_that("Warning variables are normalised correctly", {

    expect_identical(

        .anon_validate_warning_variables(
            c("age", "age", "income")
        ),

        c("age", "income")
    )

    expect_identical(

        .anon_validate_warning_variables(NULL),

        character(0)
    )

})


test_that("Invalid warning variables are rejected", {

    invalid = list(

        1,

        TRUE,

        "",

        " ",

        NA_character_,

        c("age", NA),

        list("age"),

        matrix("age")
    )

    for (value in invalid) {

        expect_error(

            .anon_validate_warning_variables(
                value
            ),

            "ANON-G006"
        )

    }

})


###### 4.2. Recommendations ####

test_that("Valid recommendations are accepted", {

    expect_null(

        .anon_validate_recommendation(NULL)
    )

    expect_identical(

        .anon_validate_recommendation(
            "Exclude this variable."
        ),

        "Exclude this variable."
    )

})


test_that("Invalid recommendations are rejected", {

    invalid = list(

        "",

        " ",

        NA_character_,

        1,

        TRUE,

        c("First", "Second")
    )

    for (value in invalid) {

        expect_error(

            .anon_validate_recommendation(
                value
            ),

            "ANON-G007"
        )

    }

})


###### 4.3. Additional Metadata ####

test_that("Named warning metadata are accepted", {

    details = list(

        method = "normal",

        threshold = 0.5
    )

    expect_identical(

        .anon_validate_warning_details(
            details
        ),

        details
    )

    expect_identical(

        .anon_validate_warning_details(NULL),

        list()
    )

})


test_that("Invalid warning metadata are rejected", {

    invalid = list(

        1,

        "text",

        list("unnamed"),

        list(a = 1, a = 2),

        data.frame(x = 1)
    )

    for (value in invalid) {

        expect_error(

            .anon_validate_warning_details(
                value
            ),

            "ANON-G008"
        )

    }

})


#### 5. Warning Construction ####

test_that("Warning objects contain the correct class", {

    result = .anon_create_warning(
        code = "ANON-P103"
    )

    expect_s3_class(

        result,

        "anonymiser_privacy_warning"
    )

    expect_true(

        .anon_validate_warning(result)
    )

})


test_that("Registry defaults are applied automatically", {

    result = .anon_create_warning(
        code = "ANON-P103"
    )

    expect_identical(
        result$severity,
        "MEDIUM"
    )

    expect_identical(
        result$category,
        "implicit_preservation"
    )

    expect_false(
        result$blocking
    )

})


test_that("Warning messages can be customised", {

    result = .anon_create_warning(

        code = "ANON-P105",

        message = "Custom warning.",

        variables = "id"
    )

    expect_identical(

        result$message,

        "Custom warning."
    )

    expect_identical(
        result$variables,
        "id"
    )

})


test_that("Warning recommendations are retained", {

    result = .anon_create_warning(

        code = "ANON-P105",

        recommendation = "Exclude the identifier."
    )

    expect_identical(

        result$recommendation,

        "Exclude the identifier."
    )

})


test_that("Additional warning metadata are retained", {

    result = .anon_create_warning(

        code = "ANON-P107",

        details = list(
            threshold = 0.5
        )
    )

    expect_equal(

        result$details$threshold,

        0.5
    )

})


test_that("Reserved metadata cannot overwrite core fields", {

    result = .anon_create_warning(

        code = "ANON-P105",

        variables = "id",

        details = list(

            severity = "INFO",

            blocking = TRUE,

            variables = "different"
        )
    )

    expect_identical(

        result$details$severity,

        "HIGH"
    )

    expect_false(

        result$details$blocking
    )

    expect_identical(

        result$details$variables,

        "id"
    )

})


test_that("Critical warnings are automatically blocking", {

    result = .anon_create_warning(

        code = "ANON-P101",

        blocking = FALSE
    )

    expect_true(
        result$blocking
    )

})


test_that("Registry-level blocking cannot be disabled", {

    result = .anon_create_warning(

        code = "ANON-P101",

        severity = "HIGH",

        blocking = FALSE
    )

    expect_true(
        result$blocking
    )

})


test_that("Other warnings may be explicitly blocking", {

    result = .anon_create_warning(

        code = "ANON-P107",

        blocking = TRUE
    )

    expect_true(
        result$blocking
    )

})


#### 6. Warning Object Validation ####

test_that("Malformed warning objects are rejected", {

    expect_error(

        .anon_validate_warning(
            list(code = "ANON-P101")
        ),

        "ANON-G009"
    )

})


test_that("Invalid warning categories are rejected", {

    warning = .anon_create_warning(
        "ANON-P103"
    )

    warning$category = "invalid"

    expect_error(

        .anon_validate_warning(warning),

        "ANON-G009"
    )

})


test_that("Inconsistent warning metadata are rejected", {

    warning = .anon_create_warning(
        "ANON-P103"
    )

    warning$details$severity = "INFO"

    expect_error(

        .anon_validate_warning(warning),

        "ANON-G009"
    )

})


test_that("Critical warnings cannot be manually made non-blocking", {

    warning = .anon_create_warning(
        "ANON-P101"
    )

    warning$blocking = FALSE

    warning$details$blocking = FALSE

    expect_error(

        .anon_validate_warning(warning),

        "ANON-G009"
    )

})


#### 7. Warning Collection ####

test_that("Empty warning collections are supported", {

    expect_identical(

        .anon_collect_warnings(),

        list()
    )

    expect_identical(

        .anon_collect_warnings(NULL),

        list()
    )

})


test_that("Individual warnings can be collected", {

    first = .anon_create_warning(
        "ANON-P103"
    )

    second = .anon_create_warning(
        "ANON-P105"
    )

    result = .anon_collect_warnings(

        first,

        second
    )

    expect_length(
        result,
        2
    )

    expect_identical(
        result[[1]],
        first
    )

    expect_identical(
        result[[2]],
        second
    )

})


test_that("Multiple warning collections can be combined", {

    first = .anon_create_warning(
        "ANON-P103"
    )

    second = .anon_create_warning(
        "ANON-P105"
    )

    result = .anon_collect_warnings(

        list(first),

        NULL,

        list(second)
    )

    expect_length(
        result,
        2
    )

})


test_that("Invalid warning collections are rejected", {

    expect_error(

        .anon_collect_warnings("invalid"),

        "ANON-G010"
    )

    expect_error(

        .anon_collect_warnings(
            list("invalid")
        ),

        "ANON-G009"
    )

})


#### 8. Warning Emission ####

test_that("Informational diagnostics emit messages", {

    warning = .anon_create_warning(

        code = "ANON-P108",

        severity = "INFO"
    )

    expect_message(

        .anon_emit_warning(warning),

        class = "anonymiser_message"
    )

})


test_that("Low-severity diagnostics emit messages", {

    warning = .anon_create_warning(
        "ANON-P108"
    )

    expect_message(

        .anon_emit_warning(warning),

        "ANON-P108"
    )

})


test_that("Medium-severity diagnostics emit warnings", {

    warning = .anon_create_warning(
        "ANON-P103"
    )

    expect_warning(

        .anon_emit_warning(warning),

        class = "anonymiser_warning"
    )

})


test_that("High-severity diagnostics emit warnings", {

    warning = .anon_create_warning(
        "ANON-P105"
    )

    expect_warning(

        .anon_emit_warning(warning),

        "HIGH"
    )

})


test_that("Critical warnings do not terminate generation", {

    warning = .anon_create_warning(
        "ANON-P101"
    )

    expect_warning(
        {
            result = .anon_emit_warning(warning)
        },
        regexp = "CRITICAL",
        class = "anonymiser_warning"
    )

    expect_identical(
        result,
        warning
    )

})


test_that("Warning emission can be suppressed", {

    warnings = list(

        .anon_create_warning(
            "ANON-P101"
        ),

        .anon_create_warning(
            "ANON-P103"
        )
    )

    expect_silent(
        {
            result = .anon_emit_warnings(

                warnings = warnings,

                emit = FALSE
            )
        }
    )

    expect_identical(
        result,
        warnings
    )

})


test_that("Emitted conditions preserve warning metadata", {

    warning = .anon_create_warning(

        code = "ANON-P105",

        variables = "id"
    )

    captured = NULL

    withCallingHandlers(

        .anon_emit_warning(warning),

        anonymiser_warning = function(w) {

            captured <<- w

            invokeRestart("muffleWarning")
        }
    )

    expect_identical(

        captured$code,

        "ANON-P105"
    )

    expect_identical(

        captured$details$severity,

        "HIGH"
    )

    expect_identical(

        captured$details$variables,

        "id"
    )

})


#### 9. Warning Filtering ####

###### 9.1. Shared Warning Collection ####

warning_test_collection = function() {

    list(

        .anon_create_warning(

            code = "ANON-P108",

            variables = "children"
        ),

        .anon_create_warning(

            code = "ANON-P103",

            variables = c("age", "country")
        ),

        .anon_create_warning(

            code = "ANON-P105",

            variables = "id"
        ),

        .anon_create_warning(

            code = "ANON-P101",

            variables = "email"
        )
    )
}


###### 9.2. Filter by Severity ####

test_that("Warnings can be filtered by severity", {

    result = .anon_filter_warnings(

        warnings = warning_test_collection(),

        severity = c("HIGH", "CRITICAL")
    )

    expect_length(
        result,
        2
    )

    expect_identical(

        result[[1]]$code,

        "ANON-P105"
    )

    expect_identical(

        result[[2]]$code,

        "ANON-P101"
    )

})


###### 9.3. Filter by Category ####

test_that("Warnings can be filtered by category", {

    result = .anon_filter_warnings(

        warnings = warning_test_collection(),

        category = "implicit_preservation"
    )

    expect_length(
        result,
        1
    )

    expect_identical(

        result[[1]]$code,

        "ANON-P103"
    )

})


###### 9.4. Filter by Variable ####

test_that("Warnings can be filtered by affected variables", {

    result = .anon_filter_warnings(

        warnings = warning_test_collection(),

        variables = "country"
    )

    expect_length(
        result,
        1
    )

    expect_identical(

        result[[1]]$code,

        "ANON-P103"
    )

})


###### 9.5. Filter by Blocking Status ####

test_that("Blocking warnings can be filtered", {

    result = .anon_filter_warnings(

        warnings = warning_test_collection(),

        blocking = TRUE
    )

    expect_length(
        result,
        1
    )

    expect_identical(

        result[[1]]$code,

        "ANON-P101"
    )

})


###### 9.6. Combined Filters ####

test_that("Multiple warning filters are combined", {

    result = .anon_filter_warnings(

        warnings = warning_test_collection(),

        severity = "HIGH",

        variables = "id",

        blocking = FALSE
    )

    expect_length(
        result,
        1
    )

    expect_identical(

        result[[1]]$code,

        "ANON-P105"
    )

})


test_that("Unmatched filters return empty collections", {

    result = .anon_filter_warnings(

        warnings = warning_test_collection(),

        variables = "unknown"
    )

    expect_length(
        result,
        0
    )

})


test_that("Invalid severity filters are rejected", {

    expect_error(

        .anon_filter_warnings(

            warnings = warning_test_collection(),

            severity = "invalid"
        ),

        "ANON-G004"
    )

})


test_that("Invalid category filters are rejected", {

    expect_error(

        .anon_filter_warnings(

            warnings = warning_test_collection(),

            category = "invalid"
        ),

        "ANON-G011"
    )

})


#### 10. Warning Sorting ####

test_that("Warnings are sorted by descending severity", {

    result = .anon_sort_warnings(

        warning_test_collection()
    )

    severities = vapply(

        result,

        function(x) x$severity,

        character(1)
    )

    expect_identical(

        severities,

        c(
            "CRITICAL",
            "HIGH",
            "MEDIUM",
            "LOW"
        )
    )

})


test_that("Warnings can be sorted by ascending severity", {

    result = .anon_sort_warnings(

        warning_test_collection(),

        decreasing = FALSE
    )

    severities = vapply(

        result,

        function(x) x$severity,

        character(1)
    )

    expect_identical(

        severities,

        c(
            "LOW",
            "MEDIUM",
            "HIGH",
            "CRITICAL"
        )
    )

})


test_that("Sorting empty warning collections is supported", {

    expect_identical(

        .anon_sort_warnings(list()),

        list()
    )

})


#### 11. Warning Deduplication ####

test_that("Exact duplicate warnings are removed", {

    warning = .anon_create_warning(
        "ANON-P103"
    )

    result = .anon_deduplicate_warnings(

        list(
            warning,
            warning,
            warning
        )
    )

    expect_length(
        result,
        1
    )

    expect_identical(

        result[[1]],

        warning
    )

})


test_that("Warnings for different variables are retained", {

    first = .anon_create_warning(

        code = "ANON-P105",

        variables = "id"
    )

    second = .anon_create_warning(

        code = "ANON-P105",

        variables = "customer_id"
    )

    result = .anon_deduplicate_warnings(

        list(first, second)
    )

    expect_length(
        result,
        2
    )

})


test_that("Warnings with different metadata are retained", {

    first = .anon_create_warning(

        code = "ANON-P107",

        variables = "region",

        details = list(threshold = 0.5)
    )

    second = .anon_create_warning(

        code = "ANON-P107",

        variables = "region",

        details = list(threshold = 0.8)
    )

    expect_length(

        .anon_deduplicate_warnings(
            list(first, second)
        ),

        2
    )

})


#### 12. Maximum Severity ####

test_that("Maximum warning severity is identified", {

    expect_identical(

        .anon_max_severity(
            warning_test_collection()
        ),

        "CRITICAL"
    )

})


test_that("Empty warning collections have no maximum severity", {

    expect_identical(

        .anon_max_severity(list()),

        NA_character_
    )

})


#### 13. Blocking Warnings ####

test_that("Blocking warnings are detected", {

    expect_true(

        .anon_has_blocking_warnings(
            warning_test_collection()
        )
    )

})


test_that("Non-blocking warning collections are recognised", {

    warnings = list(

        .anon_create_warning(
            "ANON-P103"
        ),

        .anon_create_warning(
            "ANON-P105"
        )
    )

    expect_false(

        .anon_has_blocking_warnings(
            warnings
        )
    )

})


test_that("Empty warning collections contain no blocking warnings", {

    expect_false(

        .anon_has_blocking_warnings(
            list()
        )
    )

})


#### 14. Export Status ####

test_that("Incomplete assessments are not treated as safe", {

    expect_identical(

        .anon_export_status(
            warnings = list()
        ),

        "NOT_ASSESSED"
    )

})


test_that("Completed assessments may have no blocking warnings", {

    expect_identical(

        .anon_export_status(

            warnings = list(),

            assessment_complete = TRUE
        ),

        "NO_BLOCKING_WARNINGS"
    )

})


test_that("Medium warnings require review", {

    warnings = list(

        .anon_create_warning(
            "ANON-P103"
        )
    )

    expect_identical(

        .anon_export_status(warnings),

        "REVIEW_REQUIRED"
    )

})


test_that("High warnings restrict export", {

    warnings = list(

        .anon_create_warning(
            "ANON-P105"
        )
    )

    expect_identical(

        .anon_export_status(warnings),

        "RESTRICTED"
    )

})


test_that("Critical warnings block export", {

    warnings = list(

        .anon_create_warning(
            "ANON-P101"
        )
    )

    expect_identical(

        .anon_export_status(warnings),

        "BLOCKED"
    )

})


test_that("Explicit blocking overrides nominal severity", {

    warnings = list(

        .anon_create_warning(

            code = "ANON-P107",

            blocking = TRUE
        )
    )

    expect_identical(

        .anon_export_status(warnings),

        "BLOCKED"
    )

})


test_that("Low-severity diagnostics do not imply assessment completion", {

    warnings = list(

        .anon_create_warning(
            "ANON-P108"
        )
    )

    expect_identical(

        .anon_export_status(warnings),

        "NOT_ASSESSED"
    )

})


#### 15. Warning Summaries ####

test_that("Warning summaries report correct counts", {

    result = .anon_warning_summary(

        warning_test_collection()
    )

    expect_equal(result$total, 4)

    expect_equal(result$info, 0)

    expect_equal(result$low, 1)

    expect_equal(result$medium, 1)

    expect_equal(result$high, 1)

    expect_equal(result$critical, 1)

    expect_equal(result$blocking, 1)

    expect_identical(

        result$maximum_severity,

        "CRITICAL"
    )

    expect_identical(

        result$export_status,

        "BLOCKED"
    )

    expect_false(

        result$assessment_complete
    )

})


test_that("Empty warning summaries are correctly constructed", {

    result = .anon_warning_summary(
        list()
    )

    expect_equal(
        result$total,
        0
    )

    expect_equal(
        result$blocking,
        0
    )

    expect_identical(

        result$export_status,

        "NOT_ASSESSED"
    )

})


#### 16. Warning Tables ####

test_that("Warning tables have the expected structure", {

    result = .anon_warning_table(

        warning_test_collection()
    )

    expect_s3_class(
        result,
        "data.frame"
    )

    expect_equal(
        nrow(result),
        4
    )

    expect_identical(

        names(result),

        c(
            "code",
            "severity",
            "category",
            "variables",
            "message",
            "recommendation",
            "blocking"
        )
    )

})


test_that("Warning tables are sorted by default", {

    result = .anon_warning_table(

        warning_test_collection()
    )

    expect_identical(

        result$severity[1],

        "CRITICAL"
    )

})


test_that("Warning table sorting can be disabled", {

    result = .anon_warning_table(

        warning_test_collection(),

        sort = FALSE
    )

    expect_identical(

        result$severity[1],

        "LOW"
    )

})


test_that("Empty warning tables retain their structure", {

    result = .anon_warning_table(
        list()
    )

    expect_equal(
        nrow(result),
        0
    )

    expect_equal(
        ncol(result),
        7
    )

})


#### 17. Direct Identifier Name Assessment ####

test_that("Potential direct identifier names are recognised", {

    variables = c(

        "email",

        "email_address",

        "phone_number",

        "passport_number",

        "ssn",

        "first_name",

        "last_name",

        "full_name",

        "tax_id"
    )

    for (variable in variables) {

        expect_true(

            .anon_direct_identifier_name(
                variable
            )
        )

    }

})


test_that("Generic identifiers are distinguished from direct identifiers", {

    variables = c(

        "id",

        "household_id",

        "record_id",

        "age",

        "income",

        "country"
    )

    for (variable in variables) {

        expect_false(

            .anon_direct_identifier_name(
                variable
            )
        )

    }

})


#### 18. Preliminary Privacy Assessment ####

###### 18.1. Shared Assessment Helper ####

warning_assessment = function(
    data,
    ...
) {

    selection = .anon_resolve_selection(

        data = data,

        ...,

        warn = FALSE
    )

    types = .anon_detect_types(
        data
    )

    .anon_assess_preliminary_privacy(

        selection = selection,

        types = types,

        warn = FALSE
    )
}


###### 18.2. Direct Identifiers ####

test_that("Preserved direct identifier candidates block export", {

    result = warning_assessment(

        warning_test_data(),

        preserve = "email"
    )

    expect_true(

        "ANON-P101" %in%
            result$table$code
    )

    expect_identical(

        result$export_status,

        "BLOCKED"
    )

    direct = .anon_filter_warnings(

        result$warnings,

        category = "direct_identifier"
    )

    expect_identical(

        direct[[1]]$variables,

        "email"
    )

})


###### 18.3. Potential Identifiers ####

test_that("Preserved generic identifiers restrict export", {

    result = warning_assessment(

        warning_test_data(),

        preserve = "id"
    )

    expect_true(

        "ANON-P105" %in%
            result$table$code
    )

    expect_identical(

        result$export_status,

        "RESTRICTED"
    )

})


###### 18.4. Preserved Free Text ####

test_that("Preserved free text is flagged", {

    result = warning_assessment(

        warning_test_data(),

        preserve = "comments"
    )

    expect_true(

        "ANON-P106" %in%
            result$table$code
    )

    expect_identical(

        result$export_status,

        "RESTRICTED"
    )

})


###### 18.5. High-Cardinality Categorical Variables ####

test_that("Preserved high-cardinality categories are flagged", {

    data = data.frame(

        category = factor(
            paste0(
                "category_",
                1:100
            )
        ),

        income = seq(
            100.5,
            200.5,
            length.out = 100
        )
    )

    result = warning_assessment(

        data,

        preserve = "category"
    )

    expect_true(

        "ANON-P107" %in%
            result$table$code
    )

})


###### 18.6. Ambiguous Types ####

test_that("Ambiguous statistical classifications are reported", {

    result = warning_assessment(

        warning_test_data()
    )

    expect_true(

        "ANON-P108" %in%
            result$table$code
    )

    ambiguous = .anon_filter_warnings(

        result$warnings,

        category = "ambiguous_type",

        variables = "children"
    )

    expect_length(
        ambiguous,
        1
    )

})


###### 18.7. Unknown Types ####

test_that("Unknown statistical types require review", {

    result = warning_assessment(

        warning_test_data()
    )

    expect_true(

        "ANON-P109" %in%
            result$table$code
    )

    unknown = .anon_filter_warnings(

        result$warnings,

        category = "unknown_type"
    )

    expect_identical(

        unknown[[1]]$variables,

        "unknown"
    )

})


###### 18.8. Constant Variables ####

test_that("Constant variables are identified in preliminary diagnostics", {

    result = warning_assessment(

        warning_test_data()
    )

    expect_true(

        "ANON-P110" %in%
            result$table$code
    )

    constant = .anon_filter_warnings(

        result$warnings,

        variables = "constant",

        category = "constant_variable"
    )

    expect_length(
        constant,
        1
    )

})


###### 18.9. Preserved Unique Values ####

test_that("Preserved unique measurements are flagged", {

    result = warning_assessment(

        warning_test_data(),

        preserve = "income"
    )

    expect_true(

        "ANON-P111" %in%
            result$table$code
    )

    unique = .anon_filter_warnings(

        result$warnings,

        category = "unique_values",

        variables = "income"
    )

    expect_length(
        unique,
        1
    )

})


###### 18.10. Unverified Transformations ####

test_that("Unverified transformations require review", {

    result = warning_assessment(

        warning_test_data(),

        transform = list(

            id = "synthetic_id"
        )
    )

    expect_true(

        "ANON-P112" %in%
            result$table$code
    )

})


###### 18.11. Excluded Variables ####

test_that("Excluded variables are not assessed as retained variables", {

    result = warning_assessment(

        warning_test_data(),

        exclude = "email"
    )

    expect_false(

        "ANON-P101" %in%
            result$table$code
    )

    expect_length(

        .anon_filter_warnings(

            result$warnings,

            variables = "email"
        ),

        0
    )

})


###### 18.12. Selection Warning Integration ####

test_that("Existing selection warnings are retained", {

    result = warning_assessment(

        warning_test_data(),

        variables = "income"
    )

    expect_true(

        "ANON-P103" %in%
            result$table$code
    )

    expect_true(

        "ANON-P101" %in%
            result$table$code
    )

})


###### 18.13. Assessment Completion ####

test_that("Preliminary assessment is never marked as complete", {

    result = warning_assessment(

        warning_test_data()
    )

    expect_s3_class(

        result,

        "anonymiser_privacy_assessment"
    )

    expect_identical(

        result$assessment,

        "preliminary"
    )

    expect_false(

        result$assessment_complete
    )

})


test_that("Datasets without warnings remain unassessed", {

    data = data.frame(

        height = c(
            150.2,
            162.8,
            171.3,
            182.4
        )
    )

    result = warning_assessment(data)

    expect_length(

        result$warnings,

        0
    )

    expect_identical(

        result$export_status,

        "NOT_ASSESSED"
    )

})


###### 18.14. Invalid Assessment Inputs ####

test_that("Invalid privacy assessment inputs are rejected", {

    expect_error(

        .anon_assess_preliminary_privacy(

            selection = NULL,

            types = NULL,

            warn = FALSE
        ),

        "ANON-G012"
    )

})


test_that("Inconsistent assessment variables are rejected", {

    selection = .anon_resolve_selection(

        data.frame(x = 1:10),

        warn = FALSE
    )

    types = .anon_detect_types(

        data.frame(y = 1:10)
    )

    expect_error(

        .anon_assess_preliminary_privacy(

            selection = selection,

            types = types,

            warn = FALSE
        ),

        "ANON-G012"
    )

})


#### 19. Integration and Input Integrity ####

test_that("Selection warnings use the central warning infrastructure", {

    data = warning_test_data()

    selection = .anon_resolve_selection(

        data = data,

        variables = "income",

        warn = FALSE
    )

    expect_s3_class(

        selection$warnings[[1]],

        "anonymiser_privacy_warning"
    )

    expect_identical(

        selection$warnings[[1]]$details$severity,

        "MEDIUM"
    )

})


test_that("Preliminary assessment does not modify original data", {

    data = warning_test_data()

    original = data

    warning_assessment(

        data,

        preserve = "id"
    )

    expect_identical(

        data,

        original
    )

})


test_that("Preliminary assessment does not alter the random seed", {

    set.seed(123)

    original_seed = .Random.seed

    warning_assessment(

        warning_test_data()
    )

    expect_identical(

        .Random.seed,

        original_seed
    )

})


test_that("Preliminary assessment does not retain original data records", {

    result = warning_assessment(

        warning_test_data(),

        preserve = "email"
    )

    expect_false(

        "data" %in% names(result)
    )

    expect_false(

        "original_data" %in% names(result)
    )

    expect_false(

        any(
            grepl(

                "person1@example.invalid",

                unlist(
                    result$table$message
                ),

                fixed = TRUE
            )
        )
    )

})