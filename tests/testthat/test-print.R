#### 1. Test Data ####

print_test_data = function() {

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

        country = factor(
            rep(
                c("Germany", "France"),
                50
            )
        )
    )
}


#### 2. Formatting Utilities ####

###### 2.1. Logical Formatting ####

test_that("Logical values are formatted correctly", {

    expect_identical(

        .anon_format_logical(TRUE),

        "Yes"
    )

    expect_identical(

        .anon_format_logical(FALSE),

        "No"
    )

    expect_identical(

        .anon_format_logical(NA),

        "Not available"
    )

    expect_identical(

        .anon_format_logical(NULL),

        "Not available"
    )

})


###### 2.2. Count Formatting ####

test_that("Counts are formatted correctly", {

    expect_identical(

        .anon_format_count(0),

        "0"
    )

    expect_identical(

        .anon_format_count(1000),

        "1,000"
    )

    expect_identical(

        .anon_format_count(1000000),

        "1,000,000"
    )

    expect_identical(

        .anon_format_count(NA_real_),

        "Not available"
    )

    expect_identical(

        .anon_format_count(NULL),

        "Not available"
    )

})


###### 2.3. Dataset Dimensions ####

test_that("Dataset dimensions are formatted correctly", {

    expect_identical(

        .anon_format_dimensions(1000, 10),

        "1,000 observations x 10 variables"
    )

    expect_identical(

        .anon_format_dimensions(0, 0),

        "0 observations x 0 variables"
    )

    expect_identical(

        .anon_format_dimensions(1, 1),

        "1 observation x 1 variable"
    )

})


###### 2.4. Status Formatting ####

test_that("Processing statuses are formatted correctly", {

    expect_identical(

        .anon_format_status("planned"),

        "PLANNED"
    )

    expect_identical(

        .anon_format_status("not_assessed"),

        "NOT ASSESSED"
    )

    expect_identical(

        .anon_format_status("REVIEW_REQUIRED"),

        "REVIEW REQUIRED"
    )

    expect_identical(

        .anon_format_status(NULL),

        "Not available"
    )

})


###### 2.5. Severity Formatting ####

test_that("Privacy severity is formatted correctly", {

    expect_identical(

        .anon_format_severity("HIGH"),

        "HIGH"
    )

    expect_identical(

        .anon_format_severity(NA_character_),

        "None detected"
    )

})


#### 3. Main Result Print Method ####

test_that("The anonymiser print method is registered", {

    expect_true(

        is.function(

            getS3method(

                "print",

                "anonymiser"
            )
        )
    )

})


test_that("Printing returns the original object invisibly", {

    result = anonymise(

        data = print_test_data(),

        warn = FALSE
    )

    output = capture.output({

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

    expect_true(
        length(output) > 0L
    )

})


test_that("Main print output contains processing status", {

    result = anonymise(

        data = print_test_data(),

        warn = FALSE
    )

    output = paste(

        capture.output(
            print(result)
        ),

        collapse = "\n"
    )

    expect_match(

        output,

        "Anonymisation Result",

        fixed = TRUE
    )

    expect_match(

        output,

        "PLANNED",

        fixed = TRUE
    )

    expect_match(

        output,

        "Generation performed",

        fixed = TRUE
    )

})


test_that("Main print output contains dataset dimensions", {

    result = anonymise(

        data = print_test_data(),

        n = 250,

        warn = FALSE
    )

    output = paste(

        capture.output(
            print(result)
        ),

        collapse = "\n"
    )

    expect_match(

        output,

        "100 observations x 4 variables",

        fixed = TRUE
    )

    expect_match(

        output,

        "250 observations x 4 variables",

        fixed = TRUE
    )

    expect_match(

        output,

        "0 observations x 0 variables",

        fixed = TRUE
    )

})


test_that("Main print output contains variable handling counts", {

    result = anonymise(

        data = print_test_data(),

        preserve = "country",

        exclude = "id",

        warn = FALSE
    )

    output = paste(

        capture.output(
            print(result)
        ),

        collapse = "\n"
    )

    expect_match(

        output,

        "Anonymise:\\s+2"
    )

    expect_match(

        output,

        "Preserve:\\s+1"
    )

    expect_match(

        output,

        "Exclude:\\s+1"
    )

    expect_match(

        output,

        "Transform:\\s+0"
    )

})


test_that("Main print output contains configuration", {

    result = anonymise(

        data = print_test_data(),

        method = "conditional",

        structure = "cross_sectional",

        warn = FALSE
    )

    output = paste(

        capture.output(
            print(result)
        ),

        collapse = "\n"
    )

    expect_match(

        output,

        "conditional",

        fixed = TRUE
    )

    expect_match(

        output,

        "cross_sectional",

        fixed = TRUE
    )

    expect_match(

        output,

        "standard",

        fixed = TRUE
    )

})


test_that("Main print output identifies unavailable generation", {

    result = anonymise(

        data = print_test_data(),

        warn = FALSE
    )

    output = paste(

        capture.output(
            print(result)
        ),

        collapse = "\n"
    )

    expect_match(

        output,

        "Synthetic data generation has not yet been implemented.",

        fixed = TRUE
    )

    expect_match(

        output,

        "Export eligible:\\s+No"
    )

})


test_that("Main print output identifies preliminary assessment", {

    result = anonymise(

        data = print_test_data(),

        warn = FALSE
    )

    output = paste(

        capture.output(
            print(result)
        ),

        collapse = "\n"
    )

    expect_match(

        output,

        "Privacy assessment:\\s+PRELIMINARY"
    )

    expect_match(

        output,

        "Statistical utility:\\s+NOT ASSESSED"
    )

})


#### 4. Privacy Warning Print Method ####

test_that("Privacy warning printing is registered", {

    expect_true(

        is.function(

            getS3method(

                "print",

                "anonymiser_privacy_warning"
            )
        )
    )

})


test_that("Individual warnings display essential information", {

    warning = .anon_create_warning(

        code = "ANON-P105",

        variables = "id",

        recommendation = "Exclude the identifier."
    )

    output = paste(

        capture.output(
            print(warning)
        ),

        collapse = "\n"
    )

    expect_match(

        output,

        "[HIGH] ANON-P105",

        fixed = TRUE
    )

    expect_match(

        output,

        "Variables:\\s+id"
    )

    expect_match(

        output,

        "Exclude the identifier.",

        fixed = TRUE
    )

    expect_match(

        output,

        "Blocking:\\s+No"
    )

})


test_that("Critical warnings display blocking status", {

    warning = .anon_create_warning(

        code = "ANON-P101",

        variables = "email"
    )

    output = paste(

        capture.output(
            print(warning)
        ),

        collapse = "\n"
    )

    expect_match(

        output,

        "[CRITICAL] ANON-P101",

        fixed = TRUE
    )

    expect_match(

        output,

        "Blocking:\\s+Yes"
    )

})


test_that("Warning printing returns the object invisibly", {

    warning = .anon_create_warning(
        "ANON-P105"
    )

    capture.output({

        returned = withVisible(
            print(warning)
        )

    })

    expect_identical(

        returned$value,

        warning
    )

    expect_false(
        returned$visible
    )

})


#### 5. Privacy Assessment Print Method ####

test_that("Privacy assessment printing is registered", {

    expect_true(

        is.function(

            getS3method(

                "print",

                "anonymiser_privacy_assessment"
            )
        )
    )

})


test_that("Privacy assessment displays critical restrictions", {

    data = print_test_data()

    data$email = paste0(

        "person",

        seq_len(nrow(data)),

        "@example.invalid"
    )

    result = anonymise(

        data = data,

        preserve = "email",

        warn = FALSE
    )

    output = paste(

        capture.output(
            print(result$privacy)
        ),

        collapse = "\n"
    )

    expect_match(

        output,

        "Privacy Assessment",

        fixed = TRUE
    )

    expect_match(

        output,

        "BLOCKED",

        fixed = TRUE
    )

    expect_match(

        output,

        "ANON-P101",

        fixed = TRUE
    )

    expect_match(

        output,

        "Critical:\\s+1"
    )

    expect_match(

        output,

        "Assessment complete:\\s+No"
    )

})


test_that("Empty assessments do not imply anonymity", {

    result = anonymise(

        data = data.frame(

            height = c(1.2, 2.5, 3.7)
        ),

        warn = FALSE
    )

    output = paste(

        capture.output(
            print(result$privacy)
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

    expect_match(

        output,

        "NOT ASSESSED",

        fixed = TRUE
    )

})


test_that("Privacy assessment printing returns the object invisibly", {

    result = anonymise(

        data = print_test_data(),

        warn = FALSE
    )

    capture.output({

        returned = withVisible(

            print(result$privacy)
        )

    })

    expect_identical(

        returned$value,

        result$privacy
    )

    expect_false(
        returned$visible
    )

})


#### 6. Print Privacy Safeguards ####

test_that("Main printing does not display original records", {

    data = print_test_data()

    data$email = rep(

        "private-person@example.invalid",

        nrow(data)
    )

    result = anonymise(

        data = data,

        preserve = "email",

        warn = FALSE
    )

    output = paste(

        capture.output(
            print(result)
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

})


test_that("Privacy assessment does not print original identifier values", {

    data = print_test_data()

    data$email = rep(

        "private-person@example.invalid",

        nrow(data)
    )

    result = anonymise(

        data = data,

        preserve = "email",

        warn = FALSE
    )

    output = paste(

        capture.output(
            print(result$privacy)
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

})


#### 7. Print Input Integrity ####

test_that("Printing does not modify the result object", {

    result = anonymise(

        data = print_test_data(),

        warn = FALSE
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


test_that("Printing does not alter the random seed", {

    set.seed(123)

    original_seed = .Random.seed

    result = anonymise(

        data = print_test_data(),

        warn = FALSE
    )

    capture.output(
        print(result)
    )

    expect_identical(

        .Random.seed,

        original_seed
    )

})


test_that("Malformed anonymiser objects cannot be printed", {

    result = structure(

        list(),

        class = "anonymiser"
    )

    expect_error(

        print(result),

        "ANON-G014"
    )

})