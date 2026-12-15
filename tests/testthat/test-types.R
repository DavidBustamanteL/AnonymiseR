#### 1. Supported Statistical Types ####

test_that("Supported statistical types are defined", {

    types = .anon_supported_types()

    expect_length(types, 12)

    expect_true("continuous" %in% types)

    expect_true("count" %in% types)

    expect_true("identifier" %in% types)

    expect_false("unknown" %in% types)

    expect_equal(anyDuplicated(types), 0)

})


test_that("Unknown type can be included internally", {

    expect_true(
        "unknown" %in% .anon_supported_types(
            include_unknown = TRUE
        )
    )

})


#### 2. Variable Name Normalisation ####

test_that("Variable names are normalised correctly", {

    expect_identical(
        .anon_normalise_variable_name("Annual Income"),
        "annual_income"
    )

    expect_identical(
        .anon_normalise_variable_name("customerID"),
        "customer_id"
    )

    expect_identical(
        .anon_normalise_variable_name("Age (Years)"),
        "age_years"
    )

    expect_identical(
        .anon_normalise_variable_name("EMAIL"),
        "email"
    )

})


#### 3. Variable Characteristics ####

###### 3.1. Missingness ####

test_that("Missingness characteristics are calculated correctly", {

    x = c(
        1,
        2,
        NA,
        2,
        NaN
    )

    result = .anon_variable_characteristics(x)

    expect_equal(result$n, 5)

    expect_equal(result$n_missing, 2)

    expect_equal(result$n_observed, 3)

    expect_equal(result$n_distinct, 2)

    expect_equal(result$missing_rate, 0.4)

    expect_equal(result$unique_rate, 2 / 3)

    expect_true(result$has_missing)

    expect_false(result$all_missing)

})


test_that("Entirely missing variables are identified", {

    result = .anon_variable_characteristics(
        rep(NA_real_, 10)
    )

    expect_true(result$all_missing)

    expect_true(result$has_missing)

    expect_equal(result$n_observed, 0)

    expect_equal(result$n_distinct, 0)

    expect_equal(result$missing_rate, 1)

    expect_true(is.na(result$unique_rate))

    expect_false(result$constant)

})


###### 3.2. Constant Variables ####

test_that("Constant numerical variables are identified", {

    result = .anon_variable_characteristics(
        rep(5, 10)
    )

    expect_true(result$constant)

    expect_equal(result$n_distinct, 1)

    expect_false(result$unique)

})


test_that("Constant character variables are identified", {

    result = .anon_variable_characteristics(
        c("A", "A", NA)
    )

    expect_true(result$constant)

    expect_true(result$has_missing)

})


###### 3.3. Numerical Characteristics ####

test_that("Integer-valued numerical variables are identified", {

    result = .anon_variable_characteristics(
        c(0, 1, 2, 3, NA)
    )

    expect_true(result$integer_valued)

    expect_true(result$non_negative)

    expect_false(result$bounded_01)

    expect_equal(result$zero_rate, 0.25)

})


test_that("Non-integer numerical variables are identified", {

    result = .anon_variable_characteristics(
        c(-1.5, 0, 1.2)
    )

    expect_false(result$integer_valued)

    expect_false(result$non_negative)

    expect_false(result$bounded_01)

})


test_that("Bounded numerical variables are identified", {

    result = .anon_variable_characteristics(
        c(0, 0.2, 0.5, 1)
    )

    expect_true(result$bounded_01)

    expect_false(result$integer_valued)

    expect_true(result$non_negative)

})


test_that("Infinite values are identified separately", {

    result = .anon_variable_characteristics(
        c(1, 2, Inf, -Inf, NA)
    )

    expect_equal(result$n_infinite, 2)

    expect_true(result$has_infinite)

    expect_equal(result$n_finite, 2)

    expect_true(result$integer_valued)

    expect_true(result$non_negative)

})


test_that("Variables without finite values are supported", {

    result = .anon_variable_characteristics(
        c(Inf, -Inf, NA)
    )

    expect_equal(result$n_finite, 0)

    expect_true(is.na(result$integer_valued))

    expect_true(is.na(result$zero_rate))

})


###### 3.4. Zero Mass ####

test_that("Substantial zero mass is detected in count candidates", {

    x = c(
        rep(0, 50),
        rep(1, 25),
        rep(2, 25)
    )

    result = .anon_variable_characteristics(x)

    expect_equal(result$zero_rate, 0.5)

    expect_true(
        result$zero_inflated_candidate
    )

})


test_that("Binary variables are not classified as zero-inflated candidates", {

    result = .anon_variable_characteristics(
        c(rep(0, 90), rep(1, 10))
    )

    expect_false(
        result$zero_inflated_candidate
    )

})


###### 3.5. Cardinality ####

test_that("Unique numerical variables are identified", {

    result = .anon_variable_characteristics(
        seq_len(100)
    )

    expect_true(result$unique)

    expect_true(result$high_cardinality)

    expect_equal(result$unique_rate, 1)

})


test_that("Repeated categorical variables have low cardinality", {

    result = .anon_variable_characteristics(
        rep(c("A", "B", "C"), 100)
    )

    expect_false(result$unique)

    expect_false(result$high_cardinality)

    expect_equal(result$n_distinct, 3)

})


#### 4. Potential Identifier Detection ####

test_that("Common identifier names are recognised", {

    variables = c(
        "id",
        "individual_id",
        "customerID",
        "email_address",
        "phone_number",
        "passport_number",
        "uuid"
    )

    for (variable in variables) {

        expect_true(
            .anon_identifier_name(variable)
        )

    }

})


test_that("Unrelated names are not treated as identifier names", {

    variables = c(
        "income",
        "age",
        "height",
        "education",
        "country",
        "paid",
        "valid"
    )

    for (variable in variables) {

        expect_false(
            .anon_identifier_name(variable)
        )

    }

})


test_that("Sequential unique integers are potential identifiers", {

    result = .anon_detect_identifier(
        x = 1:100,
        variable = "record_number"
    )

    expect_true(result$sequential)

    expect_true(result$potential_identifier)

    expect_true(
        "sequential_unique_integers" %in%
            result$reasons
    )

})


test_that("Unique continuous measurements are not automatically identifiers", {

    x = seq(
        1.1,
        100.1,
        length.out = 100
    )

    result = .anon_detect_identifier(
        x = x,
        variable = "income"
    )

    expect_false(result$potential_identifier)

    expect_false(result$sequential)

})


test_that("High-cardinality character variables are flagged", {

    result = .anon_detect_identifier(
        x = paste0("value_", 1:100),
        variable = "description"
    )

    expect_true(result$potential_identifier)

    expect_true(
        result$high_cardinality_character
    )

})


#### 5. Continuous Variable Detection ####

test_that("Continuous numerical variables are classified correctly", {

    result = .anon_detect_type(
        x = c(1.2, 2.5, 3.7),
        variable = "income"
    )

    expect_identical(
        result$type,
        "continuous"
    )

    expect_identical(
        result$source,
        "automatic"
    )

})


test_that("Negative continuous values are supported", {

    result = .anon_detect_type(
        x = c(-1.2, -0.5, 2.7),
        variable = "temperature"
    )

    expect_identical(
        result$type,
        "continuous"
    )

})


#### 6. Discrete and Count Variables ####

test_that("Age is classified as a discrete measurement", {

    result = .anon_detect_type(
        x = c(18, 30, 45, 80),
        variable = "age"
    )

    expect_identical(result$type, "discrete")

})


test_that("Calendar year is classified as discrete", {

    result = .anon_detect_type(
        x = c(2020, 2021, 2022),
        variable = "year"
    )

    expect_identical(result$type, "discrete")

})


test_that("Number of children is classified as a count", {

    result = .anon_detect_type(
        x = c(0, 1, 2, 3, 5),
        variable = "children"
    )

    expect_identical(result$type, "count")

    expect_true(result$ambiguous)

})


test_that("Integer-valued variables use a conservative discrete fallback", {

    result = .anon_detect_type(
        x = c(1, 2, 3, 4, 5),
        variable = "x"
    )

    expect_identical(result$type, "discrete")

    expect_true(result$ambiguous)

    expect_true(
        "count" %in% result$alternatives
    )

})


test_that("Sequential values without identifier names remain discrete", {

    result = .anon_detect_type(
        x = 1:100,
        variable = "measurement"
    )

    expect_identical(result$type, "discrete")

    expect_true(result$potential_identifier)

})


test_that("Negative integers are not classified as counts", {

    result = .anon_detect_type(
        x = c(-2, -1, 0, 1, 2),
        variable = "events"
    )

    expect_identical(result$type, "discrete")

    expect_false(
        "count" %in% result$alternatives
    )

})


#### 7. Binary Variable Detection ####

test_that("Logical variables are binary", {

    result = .anon_detect_type(
        x = c(TRUE, FALSE, NA),
        variable = "employed"
    )

    expect_identical(result$type, "binary")

    expect_false(result$ambiguous)

})


test_that("Numerical zero-one variables are binary", {

    result = .anon_detect_type(
        x = c(0, 1, 0, 1),
        variable = "employed"
    )

    expect_identical(result$type, "binary")

})


test_that("Two-level factors are binary", {

    result = .anon_detect_type(
        x = factor(c("A", "B", "A")),
        variable = "group"
    )

    expect_identical(result$type, "binary")

})


test_that("Two-level character variables are binary candidates", {

    result = .anon_detect_type(
        x = c("Yes", "No", "Yes"),
        variable = "response"
    )

    expect_identical(result$type, "binary")

    expect_true(result$ambiguous)

})


test_that("Two arbitrary numerical values do not automatically imply binary", {

    result = .anon_detect_type(
        x = c(20, 40, 20, 40),
        variable = "age"
    )

    expect_identical(result$type, "discrete")

})


#### 8. Nominal and Ordinal Variables ####

test_that("Unordered multicategory factors are nominal", {

    result = .anon_detect_type(
        x = factor(c("A", "B", "C")),
        variable = "country"
    )

    expect_identical(result$type, "nominal")

})


test_that("Ordered factors are ordinal", {

    result = .anon_detect_type(
        x = ordered(
            c("Low", "High", "Medium"),
            levels = c("Low", "Medium", "High")
        ),
        variable = "education"
    )

    expect_identical(result$type, "ordinal")

})


test_that("Two-level ordered factors retain ordinal classification", {

    result = .anon_detect_type(
        x = ordered(
            c("Low", "High"),
            levels = c("Low", "High")
        ),
        variable = "satisfaction"
    )

    expect_identical(result$type, "ordinal")

})


test_that("Categorical character variables are nominal", {

    result = .anon_detect_type(
        x = rep(
            c("Germany", "France", "Spain"),
            10
        ),
        variable = "country"
    )

    expect_identical(result$type, "nominal")

})


test_that("Unused factor levels are respected in type detection", {

    x = factor(
        rep("A", 10),
        levels = c("A", "B", "C")
    )

    result = .anon_detect_type(
        x = x,
        variable = "group"
    )

    expect_identical(result$type, "nominal")

    expect_true(
        result$characteristics$constant
    )

})


#### 9. Proportion Variables ####

test_that("Named numerical proportions are classified correctly", {

    result = .anon_detect_type(
        x = c(0.1, 0.4, 0.8, 1),
        variable = "tax_rate"
    )

    expect_identical(result$type, "proportion")

})


test_that("Bounded continuous variables are not always proportions", {

    result = .anon_detect_type(
        x = c(0.1, 0.2, 0.8),
        variable = "measurement"
    )

    expect_identical(result$type, "continuous")

    expect_true(result$ambiguous)

    expect_true(
        "proportion" %in% result$alternatives
    )

})


test_that("Values outside zero and one are not proportions", {

    result = .anon_detect_type(
        x = c(0.1, 0.8, 1.5),
        variable = "tax_rate"
    )

    expect_identical(result$type, "continuous")

})


#### 10. Temporal Variables ####

test_that("Date variables are detected", {

    result = .anon_detect_type(
        x = as.Date("2026-01-01") + 0:10,
        variable = "date"
    )

    expect_identical(result$type, "date")

})


test_that("Datetime variables are detected", {

    result = .anon_detect_type(
        x = as.POSIXct(
            "2026-01-01 12:00:00",
            tz = "UTC"
        ) + 0:10,
        variable = "timestamp"
    )

    expect_identical(result$type, "datetime")

})


test_that("Duration variables are detected", {

    result = .anon_detect_type(
        x = as.difftime(
            1:10,
            units = "hours"
        ),
        variable = "duration"
    )

    expect_identical(result$type, "duration")

})


#### 11. Text Variables ####

test_that("Free-text variables are detected", {

    x = paste(
        "This is an illustrative sentence containing free text",
        1:100
    )

    result = .anon_detect_type(
        x = x,
        variable = "comments"
    )

    expect_identical(result$type, "text")

    expect_true(result$ambiguous)

})


test_that("Short repeated labels remain categorical", {

    result = .anon_detect_type(
        x = rep(
            c("Low Income", "High Income", "Middle Income"),
            20
        ),
        variable = "income_group"
    )

    expect_identical(result$type, "nominal")

})


#### 12. Identifier Variables ####

test_that("Named numerical identifiers are detected", {

    result = .anon_detect_type(
        x = 1:100,
        variable = "individual_id"
    )

    expect_identical(result$type, "identifier")

    expect_true(result$potential_identifier)

    expect_true(result$ambiguous)

})


test_that("Named character identifiers are detected", {

    result = .anon_detect_type(
        x = paste0("ID_", 1:100),
        variable = "customer_id"
    )

    expect_identical(result$type, "identifier")

})


test_that("Repeated group identifiers may still be identifiers", {

    result = .anon_detect_type(
        x = rep(1:10, each = 5),
        variable = "household_id"
    )

    expect_identical(result$type, "identifier")

    expect_false(
        result$characteristics$unique
    )

})


#### 13. Missing and Constant Variables ####

test_that("Entirely missing numerical variables have unknown type", {

    result = .anon_detect_type(
        x = rep(NA_real_, 10),
        variable = "income"
    )

    expect_identical(result$type, "unknown")

    expect_true(result$ambiguous)

    expect_true(
        result$characteristics$all_missing
    )

})


test_that("Entirely missing factors retain categorical information", {

    x = factor(
        rep(NA_character_, 10),
        levels = c("A", "B", "C")
    )

    result = .anon_detect_type(
        x = x,
        variable = "group"
    )

    expect_identical(result$type, "nominal")

    expect_true(
        result$characteristics$all_missing
    )

})


test_that("Entirely missing logical variables retain binary type", {

    result = .anon_detect_type(
        x = rep(NA, 10),
        variable = "employed"
    )

    expect_identical(result$type, "binary")

})


test_that("Constant numerical variables remain classifiable", {

    result = .anon_detect_type(
        x = rep(2.5, 10),
        variable = "income"
    )

    expect_identical(result$type, "continuous")

    expect_true(
        result$characteristics$constant
    )

})


#### 14. Manual Statistical Type Overrides ####

###### 14.1. Valid Overrides ####

test_that("Integer-valued data can be explicitly treated as continuous", {

    result = .anon_detect_type(
        x = 1:10,
        variable = "measurement",
        override = "continuous"
    )

    expect_identical(result$type, "continuous")

    expect_identical(result$source, "manual")

    expect_identical(
        result$reason,
        "manual_override"
    )

    expect_false(result$ambiguous)

})


test_that("Numerical category codes can be classified as nominal", {

    result = .anon_detect_type(
        x = c(1, 2, 3, 1, 2),
        variable = "category",
        override = "nominal"
    )

    expect_identical(result$type, "nominal")

})


test_that("Integer-valued data can be classified as ordinal", {

    result = .anon_detect_type(
        x = c(1, 2, 3, 4, 5),
        variable = "satisfaction",
        override = "ordinal"
    )

    expect_identical(result$type, "ordinal")

})


test_that("Entirely missing numerical variables can receive manual types", {

    result = .anon_detect_type(
        x = rep(NA_real_, 10),
        variable = "income",
        override = "continuous"
    )

    expect_identical(result$type, "continuous")

    expect_true(
        result$characteristics$all_missing
    )

})


test_that("Manual overrides do not suppress identifier diagnostics", {

    result = .anon_detect_type(
        x = 1:100,
        variable = "id",
        override = "discrete"
    )

    expect_identical(result$type, "discrete")

    expect_true(result$potential_identifier)

})


###### 14.2. Invalid Overrides ####

test_that("Unsupported statistical types are rejected", {

    expect_error(
        .anon_detect_type(
            x = 1:10,
            variable = "x",
            override = "invalid"
        ),
        "ANON-T801"
    )

})


test_that("Character variables cannot be directly classified as continuous", {

    expect_error(
        .anon_detect_type(
            x = c("A", "B", "C"),
            variable = "x",
            override = "continuous"
        ),
        "ANON-T802"
    )

})


test_that("Negative values are incompatible with count overrides", {

    expect_error(
        .anon_detect_type(
            x = c(-1, 0, 1),
            variable = "x",
            override = "count"
        ),
        "ANON-T802"
    )

})


test_that("Non-integer values are incompatible with count overrides", {

    expect_error(
        .anon_detect_type(
            x = c(0.5, 1.5, 2.5),
            variable = "x",
            override = "count"
        ),
        "ANON-T802"
    )

})


test_that("Multicategory variables cannot be classified as binary", {

    expect_error(
        .anon_detect_type(
            x = factor(c("A", "B", "C")),
            variable = "x",
            override = "binary"
        ),
        "ANON-T802"
    )

})


test_that("Out-of-range values are incompatible with proportions", {

    expect_error(
        .anon_detect_type(
            x = c(0.1, 0.5, 2),
            variable = "x",
            override = "proportion"
        ),
        "ANON-T802"
    )

})


test_that("Unknown is not an allowed manual override", {

    expect_error(
        .anon_detect_type(
            x = 1:10,
            variable = "x",
            override = "unknown"
        ),
        "ANON-T801"
    )

})


#### 15. Dataset-Level Classification ####

###### 15.1. Example Dataset ####

type_test_data = function() {

    data.frame(

        id = 1:100,

        age = rep(18:67, 2),

        income = seq(
            10000.5,
            50000.5,
            length.out = 100
        ),

        height = seq(
            150.1,
            190.1,
            length.out = 100
        ),

        children = rep(
            0:4,
            20
        ),

        gender = factor(
            rep(c("A", "B"), 50)
        ),

        education = ordered(
            rep(
                c("Low", "Medium", "High", "High"),
                25
            ),
            levels = c(
                "Low",
                "Medium",
                "High"
            )
        ),

        employed = rep(
            c(TRUE, FALSE),
            50
        ),

        country = factor(
            rep(
                c("Germany", "France"),
                50
            ),
            levels = c(
                "Germany",
                "France",
                "Spain"
            )
        ),

        year = rep(
            2020:2024,
            20
        )
    )
}


###### 15.2. Complete Classification ####

test_that("Dataset-level classification produces expected types", {

    data = type_test_data()

    result = .anon_detect_types(data)

    expected = c(
        "identifier",
        "discrete",
        "continuous",
        "continuous",
        "count",
        "binary",
        "ordinal",
        "binary",
        "nominal",
        "discrete"
    )

    expect_identical(
        result$types$type,
        expected
    )

    expect_identical(
        result$types$variable,
        names(data)
    )

    expect_equal(
        result$summary$total,
        10
    )

    expect_equal(
        result$summary$automatic,
        10
    )

    expect_equal(
        result$summary$manual,
        0
    )

    expect_equal(
        sum(result$counts),
        10
    )

})


###### 15.3. Manual Dataset Overrides ####

test_that("Dataset-level manual overrides are applied", {

    data = type_test_data()

    result = .anon_detect_types(
        data = data,
        types = list(
            age = "continuous",
            children = "ordinal"
        )
    )

    expect_identical(
        result$details$age$type,
        "continuous"
    )

    expect_identical(
        result$details$children$type,
        "ordinal"
    )

    expect_equal(
        result$summary$manual,
        2
    )

    expect_equal(
        result$summary$automatic,
        8
    )

})


test_that("Unknown variables in overrides are rejected", {

    data = type_test_data()

    expect_error(
        .anon_detect_types(
            data = data,
            types = list(
                unknown_variable = "continuous"
            )
        ),
        "ANON-S318"
    )

})


test_that("Duplicated variable overrides are rejected", {

    data = type_test_data()

    expect_error(
        .anon_detect_types(
            data = data,
            types = list(
                age = "continuous",
                age = "discrete"
            )
        ),
        "ANON-S321"
    )

})


#### 16. Input Integrity ####

test_that("Type detection does not modify original data", {

    data = type_test_data()

    original = data

    .anon_detect_types(data)

    expect_identical(
        data,
        original
    )

})


test_that("Type detection does not alter the random seed", {

    set.seed(123)

    original_seed = .Random.seed

    data = type_test_data()

    .anon_detect_types(data)

    expect_identical(
        .Random.seed,
        original_seed
    )

})


test_that("Type detection does not return the original dataset", {

    data = type_test_data()

    result = .anon_detect_types(data)

    expect_false(
        "data" %in% names(result)
    )

    expect_false(
        "original_data" %in% names(result)
    )

    expect_false(
        "data" %in% names(result$details$id)
    )

})


test_that("Type detection supports non-standard variable names", {

    data = data.frame(
        "Annual Income" = c(1.2, 2.5, 3.7),
        check.names = FALSE
    )

    result = .anon_detect_types(data)

    expect_identical(
        result$types$variable,
        "Annual Income"
    )

    expect_identical(
        result$types$type,
        "continuous"
    )

})