#### 1. Test Data ####

summary_test_data = function() {

    data.frame(

        id = 1:100,

        age = rep(
            20:39,
            5
        ),

        income = seq(
            10000.5,
            50000.5,
            length.out = 100
        ),

        children = rep(
            0:4,
            20
        ),

        country = factor(
            rep(
                c("Germany", "France"),
                50
            )
        )
    )
}


summary_test_result = function() {

    anonymise(

        data = summary_test_data(),

        n = 250,

        preserve = "country",

        transform = list(

            id = "synthetic_id"
        ),

        types = list(

            age = "continuous"
        ),

        seed = 123,

        warn = FALSE
    )
}


#### 2. Summary Method Registration ####

test_that("The anonymiser summary method is registered", {

    expect_true(

        is.function(

            getS3method(

                "summary",

                "anonymiser"
            )
        )
    )

})


test_that("The summary print method is registered", {

    expect_true(

        is.function(

            getS3method(

                "print",

                "summary.anonymiser"
            )
        )
    )

})


#### 3. Summary Object Construction ####

test_that("Summary returns the correct S3 class", {

    result = summary(

        summary_test_result()
    )

    expect_s3_class(

        result,

        "summary.anonymiser"
    )

    expect_true(

        is.list(result)
    )

})


test_that("Summary contains the expected components", {

    result = summary(

        summary_test_result()
    )

    expect_identical(

        names(result),

        c(

            "overview",

            "dimensions",

            "selection",

            "types",

            "configuration",

            "generation",

            "utility",

            "privacy",

            "warnings"
        )
    )

    expect_true(

        .anon_validate_summary(result)
    )

})


#### 4. Overview Summary ####

test_that("Overview correctly describes processing status", {

    result = summary(

        summary_test_result()
    )

    expect_identical(

        result$overview$status,

        "planned"
    )

    expect_false(

        result$overview$generation_performed
    )

    expect_false(

        result$overview$export_eligible
    )

    expect_false(

        result$overview$fully_synthetic_requested
    )

    expect_true(

        result$overview$original_values_requested
    )

})


#### 5. Dimension Summary ####

test_that("Summary dimensions are correct", {

    result = summary(

        summary_test_result()
    )

    expect_s3_class(

        result$dimensions,

        "data.frame"
    )

    expect_identical(

        result$dimensions$dataset,

        c(
            "original",
            "requested",
            "generated"
        )
    )

    expect_equal(

        result$dimensions$observations,

        c(100, 250, 0)
    )

    expect_equal(

        result$dimensions$variables,

        c(5, 5, 0)
    )

})


#### 6. Variable Selection Summary ####

test_that("Summary retains variable selection counts", {

    result = summary(

        summary_test_result()
    )

    expect_equal(

        result$selection$counts$anonymise,

        3
    )

    expect_equal(

        result$selection$counts$preserve,

        1
    )

    expect_equal(

        result$selection$counts$transform,

        1
    )

    expect_equal(

        result$selection$counts$exclude,

        0
    )

})


test_that("Summary retains the variable selection table", {

    object = summary_test_result()

    result = summary(object)

    expect_identical(

        result$selection$table,

        object$selection$selection
    )

    expect_identical(

        result$selection$preserve,

        "country"
    )

    expect_identical(

        result$selection$transform,

        "id"
    )

})


#### 7. Statistical Type Summary ####

test_that("Summary retains statistical classification counts", {

    result = summary(

        summary_test_result()
    )

    expect_equal(

        result$types$summary$total,

        5
    )

    expect_equal(

        result$types$summary$manual,

        1
    )

    expect_equal(

        result$types$summary$automatic,

        4
    )

    expect_equal(

        sum(result$types$counts$count),

        5
    )

})


test_that("Summary retains simplified classification tables", {

    result = summary(

        summary_test_result()
    )

    expect_identical(

        names(result$types$table),

        c(

            "variable",

            "type",

            "source",

            "storage_class",

            "ambiguous",

            "potential_identifier",

            "reason"
        )
    )

    expect_identical(

        result$types$table$type[

            result$types$table$variable == "age"

        ],

        "continuous"
    )

})


#### 8. Configuration Summary ####

test_that("Configuration summary retains relevant settings", {

    result = summary(

        summary_test_result()
    )

    expect_identical(

        result$configuration$method,

        "auto"
    )

    expect_identical(

        result$configuration$structure,

        "auto"
    )

    expect_identical(

        result$configuration$missing,

        "preserve"
    )

    expect_identical(

        result$configuration$privacy,

        "standard"
    )

    expect_true(

        result$configuration$seed_specified
    )

    expect_false(

        result$configuration$constraints_specified
    )

})


test_that("Summary does not expose the random seed value", {

    result = summary(

        summary_test_result()
    )

    expect_false(

        "seed" %in%

            names(result$configuration)
    )

})


#### 9. Generation Summary ####

test_that("Generation summary correctly describes unavailable generation", {

    result = summary(

        summary_test_result()
    )

    expect_identical(

        result$generation$status,

        "not_implemented"
    )

    expect_false(

        result$generation$performed
    )

    expect_equal(

        result$generation$n_requested,

        250
    )

    expect_equal(

        result$generation$n_generated,

        0
    )

})


#### 10. Utility Summary ####

test_that("Utility summary remains incomplete", {

    result = summary(

        summary_test_result()
    )

    expect_identical(

        result$utility$status,

        "not_assessed"
    )

    expect_false(

        result$utility$assessment_complete
    )

})


#### 11. Privacy Summary ####

test_that("Privacy summary remains preliminary", {

    result = summary(

        summary_test_result()
    )

    expect_identical(

        result$privacy$assessment,

        "preliminary"
    )

    expect_false(

        result$privacy$assessment_complete
    )

    expect_false(

        result$privacy$export_eligible
    )

    expect_identical(

        result$privacy$export_status,

        "REVIEW_REQUIRED"
    )

})


#### 12. Warning Summary ####

test_that("Summary contains a structured warning table", {

    object = summary_test_result()

    result = summary(object)

    expect_s3_class(

        result$warnings,

        "data.frame"
    )

    expect_equal(

        nrow(result$warnings),

        length(object$warnings)
    )

    expect_true(

        "ANON-P112" %in%

            result$warnings$code
    )

})


test_that("Warning tables remain sorted by severity", {

    result = summary(

        summary_test_result()
    )

    ranks = vapply(

        result$warnings$severity,

        .anon_severity_rank,

        integer(1)
    )

    expect_true(

        all(diff(ranks) <= 0L)
    )

})


#### 13. Summary Print Output ####

test_that("Detailed summary displays all main sections", {

    result = summary(

        summary_test_result()
    )

    output = paste(

        capture.output(
            print(result)
        ),

        collapse = "\n"
    )

    headings = c(

        "Anonymisation Summary",

        "Dataset dimensions",

        "Variable handling",

        "Variable selection table",

        "Statistical classification",

        "Statistical type distribution",

        "Statistical variable types",

        "Configuration",

        "Synthetic generation",

        "Statistical utility",

        "Privacy assessment",

        "Privacy diagnostic summary",

        "Export restrictions",

        "Detailed privacy diagnostics"
    )

    for (heading in headings) {

        expect_match(

            output,

            heading,

            fixed = TRUE
        )

    }

})


test_that("Summary printing returns the original summary invisibly", {

    result = summary(

        summary_test_result()
    )

    capture.output({

        returned = withVisible(

            print(result)
        )

    })

    expect_identical(

        returned$value,

        result
    )

    expect_false(

        returned$visible
    )

})


#### 14. Compact Summary Output ####

test_that("Detailed tables can be disabled", {

    result = summary(

        summary_test_result()
    )

    output = paste(

        capture.output(

            print(

                result,

                details = FALSE
            )
        ),

        collapse = "\n"
    )

    expect_false(

        grepl(

            "Variable selection table",

            output,

            fixed = TRUE
        )
    )

    expect_false(

        grepl(

            "Statistical variable types",

            output,

            fixed = TRUE
        )
    )

    expect_false(

        grepl(

            "Detailed privacy diagnostics",

            output,

            fixed = TRUE
        )
    )

    expect_match(

        output,

        "Export restrictions",

        fixed = TRUE
    )

    expect_match(

        output,

        "Privacy diagnostic summary",

        fixed = TRUE
    )

})


#### 15. Warning Display Limits ####

test_that("Displayed warnings can be limited", {

    result = summary(

        summary_test_result()
    )

    expect_true(

        nrow(result$warnings) > 1L
    )

    output = paste(

        capture.output(

            print(

                result,

                max_warnings = 1L
            )
        ),

        collapse = "\n"
    )

    expect_match(

        output,

        "additional diagnostic(s) not displayed.",

        fixed = TRUE
    )

})


test_that("All detailed warning entries can be hidden", {

    result = summary(

        summary_test_result()
    )

    output = paste(

        capture.output(

            print(

                result,

                max_warnings = 0L
            )
        ),

        collapse = "\n"
    )

    expect_match(

        output,

        "additional diagnostic(s) not displayed.",

        fixed = TRUE
    )

    expect_false(

        grepl(

            "[MEDIUM] ANON-P112",

            output,

            fixed = TRUE
        )
    )

})


test_that("All warning entries can be displayed", {

    result = summary(

        summary_test_result()
    )

    output = paste(

        capture.output(

            print(

                result,

                max_warnings = Inf
            )
        ),

        collapse = "\n"
    )

    expect_false(

        grepl(

            "additional diagnostic(s) not displayed.",

            output,

            fixed = TRUE
        )
    )

    expect_match(

        output,

        "ANON-P112",

        fixed = TRUE
    )

})


test_that("Display limits do not modify stored warning tables", {

    result = summary(

        summary_test_result()
    )

    original = result$warnings

    capture.output(

        print(

            result,

            max_warnings = 1L
        )
    )

    expect_identical(

        result$warnings,

        original
    )

})


#### 16. Print Argument Validation ####

test_that("Invalid detail controls are rejected", {

    result = summary(

        summary_test_result()
    )

    expect_error(

        print(

            result,

            details = "FALSE"
        ),

        "ANON-S313"
    )

})


test_that("Invalid warning display limits are rejected", {

    result = summary(

        summary_test_result()
    )

    invalid = list(

        -1,

        -Inf,

        1.5,

        NA_real_,

        "10",

        TRUE,

        c(1, 2),

        NULL
    )

    for (value in invalid) {

        expect_error(

            print(

                result,

                max_warnings = value
            ),

            "ANON-S314"
        )

    }

})


#### 17. Empty Warning Collections ####

test_that("Summaries support results without warnings", {

    object = anonymise(

        data = data.frame(

            height = c(1.2, 2.5, 3.7)
        ),

        warn = FALSE
    )

    result = summary(object)

    expect_equal(

        nrow(result$warnings),

        0
    )

    expect_identical(

        result$privacy$export_status,

        "NOT_ASSESSED"
    )

    output = paste(

        capture.output(
            print(result)
        ),

        collapse = "\n"
    )

    expect_match(

        output,

        "No privacy warnings were detected.",

        fixed = TRUE
    )

    expect_match(

        output,

        "The absence of warnings does not establish anonymity.",

        fixed = TRUE
    )

})


#### 18. Privacy Safeguards ####

test_that("Summary does not include original data components", {

    result = summary(

        summary_test_result()
    )

    prohibited = c(

        "data",

        "original_data",

        "models",

        "specification"
    )

    expect_false(

        any(prohibited %in% names(result))
    )

})


test_that("Summary does not retain arbitrary method arguments", {

    object = anonymise(

        data = summary_test_data(),

        methods = list(

            income = list(

                method = "normal",

                private_argument = "PRIVATE_TEST_VALUE"
            )
        ),

        warn = FALSE
    )

    result = summary(object)

    output = paste(

        capture.output(
            str(result)
        ),

        collapse = "\n"
    )

    expect_false(

        grepl(

            "PRIVATE_TEST_VALUE",

            output,

            fixed = TRUE
        )
    )

})


test_that("Summary does not display original identifier records", {

    data = summary_test_data()

    data$email = rep(

        "private-person@example.invalid",

        nrow(data)
    )

    object = anonymise(

        data = data,

        preserve = "email",

        warn = FALSE
    )

    output = paste(

        capture.output(

            print(
                summary(object)
            )
        ),

        collapse = "\n"
    )

    expect_false(

        grepl(

            "private-person@example.invalid",

            output,

            fixed = TRUE
        )
    )

    expect_match(

        output,

        "BLOCKED",

        fixed = TRUE
    )

})


#### 19. Summary Object Validation ####

test_that("Malformed summary objects are rejected", {

    expect_error(

        .anon_validate_summary(
            list()
        ),

        "ANON-G016"
    )

})


test_that("Missing summary components are rejected", {

    result = summary(

        summary_test_result()
    )

    result$privacy = NULL

    expect_error(

        .anon_validate_summary(
            result
        ),

        "ANON-G016"
    )

})


test_that("Invalid summary tables are rejected", {

    result = summary(

        summary_test_result()
    )

    result$warnings = "invalid"

    expect_error(

        .anon_validate_summary(
            result
        ),

        "ANON-G016"
    )

})


test_that("Invalid summary components are rejected", {

    result = summary(

        summary_test_result()
    )

    result$selection = "invalid"

    expect_error(

        .anon_validate_summary(
            result
        ),

        "ANON-G016"
    )

})


#### 20. Summary Input Integrity ####

test_that("Summary construction does not modify the original object", {

    object = summary_test_result()

    original = object

    summary(object)

    expect_identical(

        object,

        original
    )

})


test_that("Summary printing does not modify the summary object", {

    result = summary(

        summary_test_result()
    )

    original = result

    capture.output(
        print(result)
    )

    expect_identical(

        result,

        original
    )

})


test_that("Summary construction and printing do not alter the random seed", {

    set.seed(123)

    original_seed = .Random.seed

    result = summary(

        summary_test_result()
    )

    capture.output(
        print(result)
    )

    expect_identical(

        .Random.seed,

        original_seed
    )

})