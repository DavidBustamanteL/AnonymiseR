######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Constraint Configuration ####

test_that("Default constraint configuration is valid", {

    config = .anon_constraints_config()

    expect_equal(config$max_batches, 5)

    expect_equal(config$batch_factor, 2)

    expect_equal(config$tolerance, 1e-8)

    expect_identical(
        config$missing,
        "fail"
    )

    expect_identical(
        config$on_failure,
        "error"
    )
})


test_that("Invalid constraint configurations are rejected", {

    expect_error(
        .anon_constraints_config(max_batches = 0)
    )

    expect_error(
        .anon_constraints_config(max_batches = 2.5)
    )

    expect_error(
        .anon_constraints_config(batch_factor = 0.5)
    )

    expect_error(
        .anon_constraints_config(tolerance = -1)
    )

    expect_error(
        .anon_constraints_config(missing = "invalid")
    )

    expect_error(
        .anon_constraints_config(on_failure = "invalid")
    )
})


#### 2. Constraint Test Data ####

constraints_test_data = function() {

    data.frame(

        age = c(
            17L,
            25L,
            45L,
            90L,
            60L
        ),

        income = c(
            -1000,
            30000,
            40000,
            50000,
            60000
        ),

        children = c(
            0,
            1,
            2.5,
            3,
            4
        ),

        year = c(
            2019L,
            2020L,
            2022L,
            2026L,
            2027L
        ),

        employed = c(
            FALSE,
            TRUE,
            TRUE,
            FALSE,
            TRUE
        ),

        hours = c(
            10,
            40,
            30,
            5,
            35
        ),

        labour_income = c(
            10,
            20,
            30,
            40,
            50
        ),

        capital_income = c(
            1,
            2,
            3,
            4,
            5
        ),

        total_income = c(
            11,
            20,
            33,
            40,
            55
        )
    )
}


#### 3. Constraint Specification Validation ####

test_that("Valid variable constraints are accepted", {

    result =
        .anon_constraints_validate_specification(
            data = constraints_test_data(),

            constraints = list(
                age = list(
                    min = 18,
                    max = 80,
                    integer = TRUE
                ),

                income = list(
                    min = 0
                ),

                year = list(
                    values = 2020:2026
                )
            )
        )

    expect_s3_class(
        result,
        "anonymiser_constraints"
    )

    expect_true(
        result$validated
    )

    expect_length(
        result$constraints,
        3
    )
})


test_that("Unknown variables and constraint fields are rejected", {

    data =
        constraints_test_data()

    expect_error(

        .anon_constraints_validate_specification(
            data,

            constraints = list(
                unknown = list(
                    min = 0
                )
            )
        )
    )

    expect_error(

        .anon_constraints_validate_specification(
            data,

            constraints = list(
                age = list(
                    invalid = TRUE
                )
            )
        )
    )
})


test_that("Contradictory numerical constraints are rejected", {

    data =
        constraints_test_data()

    expect_error(

        .anon_constraints_validate_specification(
            data,

            constraints = list(
                age = list(
                    min = 80,
                    max = 18
                )
            )
        )
    )

    expect_error(

        .anon_constraints_validate_specification(
            data,

            constraints = list(
                age = list(
                    min = 18,
                    values = 1:10
                )
            )
        )
    )
})


test_that("Incompatible constraint values are rejected", {

    data =
        constraints_test_data()

    expect_error(

        .anon_constraints_validate_specification(
            data,

            constraints = list(
                age = list(
                    min = "eighteen"
                )
            )
        )
    )

    expect_error(

        .anon_constraints_validate_specification(
            data,

            constraints = list(
                employed = list(
                    min = 0
                )
            )
        )
    )

    expect_error(

        .anon_constraints_validate_specification(
            data,

            constraints = list(
                children = list(
                    integer = NA
                )
            )
        )
    )
})


#### 4. Lower and Upper Bounds ####

test_that("Minimum constraints detect invalid observations", {

    data =
        constraints_test_data()

    result =
        .anon_check_constraints(
            data,

            constraints = list(
                income = list(
                    min = 0
                )
            )
        )

    expect_false(
        result$satisfied
    )

    expect_identical(
        result$row_valid,
        c(
            FALSE,
            TRUE,
            TRUE,
            TRUE,
            TRUE
        )
    )

    expect_equal(
        result$counts$n_rejected,
        1
    )

    expect_equal(
        result$summary$n_violated,
        1
    )

    expect_equal(
        result$summary$violation_rate,
        0.2
    )
})


test_that("Interval constraints combine minimum and maximum checks", {

    result =
        .anon_check_constraints(
            constraints_test_data(),

            constraints = list(
                age = list(
                    min = 18,
                    max = 80
                )
            )
        )

    expect_identical(
        result$row_valid,
        c(
            FALSE,
            TRUE,
            TRUE,
            FALSE,
            TRUE
        )
    )

    expect_equal(
        result$counts$n_constraints,
        2
    )

    expect_equal(
        result$counts$n_rejected,
        2
    )
})


#### 5. Integer Constraints ####

test_that("Integer constraints detect fractional observations", {

    result =
        .anon_check_constraints(
            constraints_test_data(),

            constraints = list(
                children = list(
                    integer = TRUE
                )
            )
        )

    expect_identical(
        result$row_valid,
        c(
            TRUE,
            TRUE,
            FALSE,
            TRUE,
            TRUE
        )
    )
})


test_that("Numerical tolerance handles floating-point differences", {

    data = data.frame(
        x = c(
            1,
            2 + 1e-10,
            3.5
        )
    )

    result =
        .anon_check_constraints(
            data,

            constraints = list(
                x = list(
                    integer = TRUE
                )
            )
        )

    expect_identical(
        result$row_valid,
        c(
            TRUE,
            TRUE,
            FALSE
        )
    )
})


#### 6. Allowed Values ####

test_that("Allowed numerical values are enforced", {

    result =
        .anon_check_constraints(
            constraints_test_data(),

            constraints = list(
                year = list(
                    values = 2020:2026
                )
            )
        )

    expect_identical(
        result$row_valid,
        c(
            FALSE,
            TRUE,
            TRUE,
            TRUE,
            FALSE
        )
    )

    expect_equal(
        result$counts$n_rejected,
        2
    )
})


test_that("Allowed categorical values are enforced", {

    data = data.frame(

        country = factor(
            c(
                "Germany",
                "France",
                "Spain"
            )
        )
    )

    result =
        .anon_check_constraints(
            data,

            constraints = list(
                country = list(
                    values = c(
                        "Germany",
                        "France"
                    )
                )
            )
        )

    expect_identical(
        result$row_valid,
        c(TRUE, TRUE, FALSE)
    )
})


#### 7. Missing Constraint Values ####

test_that("Missing observations fail constraints by default", {

    data = data.frame(
        income = c(
            100,
            NA,
            Inf,
            -10
        )
    )

    result =
        .anon_check_constraints(
            data,

            constraints = list(
                income = list(
                    min = 0
                )
            )
        )

    expect_identical(
        result$row_valid,
        c(
            TRUE,
            FALSE,
            FALSE,
            FALSE
        )
    )

    expect_equal(
        result$summary$n_unknown,
        2
    )

    expect_equal(
        result$summary$n_violated,
        1
    )
})


test_that("Missing observations can be ignored explicitly", {

    data = data.frame(
        income = c(
            100,
            NA,
            -10
        )
    )

    result =
        .anon_check_constraints(
            data,

            constraints = list(
                income = list(
                    min = 0
                )
            ),

            config =
                .anon_constraints_config(
                    missing = "ignore"
                )
        )

    expect_identical(
        result$row_valid,
        c(
            TRUE,
            TRUE,
            FALSE
        )
    )

    expect_equal(
        result$summary$n_unknown,
        1
    )
})


#### 8. Relational Constraints ####

test_that("Numerical relational constraints are correctly evaluated", {

    data = data.frame(
        lower = c(1, 2, 5),
        upper = c(2, 2, 4)
    )

    result =
        .anon_check_constraints(
            data,

            rules = list(
                valid_interval = list(
                    type = "relation",
                    left = "lower",
                    right = "upper",
                    operator = "<="
                )
            )
        )

    expect_identical(
        result$row_valid,
        c(TRUE, TRUE, FALSE)
    )
})


test_that("Date relationships are correctly evaluated", {

    data = data.frame(

        start = as.Date(
            c(
                "2025-01-01",
                "2025-04-01",
                "2025-05-01"
            )
        ),

        end = as.Date(
            c(
                "2025-02-01",
                "2025-03-01",
                "2025-06-01"
            )
        )
    )

    result =
        .anon_check_constraints(
            data,

            rules = list(
                chronological_order = list(
                    type = "relation",
                    left = "start",
                    right = "end",
                    operator = "<="
                )
            )
        )

    expect_identical(
        result$row_valid,
        c(TRUE, FALSE, TRUE)
    )
})


test_that("Incompatible relational variables are rejected", {

    data = data.frame(

        x = c(1, 2, 3),

        y = as.Date(
            c(
                "2025-01-01",
                "2025-01-02",
                "2025-01-03"
            )
        )
    )

    expect_error(

        .anon_constraints_validate_specification(
            data,

            rules = list(
                relation = list(
                    type = "relation",
                    left = "x",
                    right = "y",
                    operator = "<="
                )
            )
        )
    )
})


#### 9. Accounting Identities ####

test_that("Accounting identity violations are detected", {

    data =
        constraints_test_data()

    result =
        .anon_check_constraints(
            data,

            rules = list(

                income_identity = list(
                    type = "sum",

                    components = c(
                        "labour_income",
                        "capital_income"
                    ),

                    target = "total_income"
                )
            )
        )

    expect_identical(
        result$row_valid,
        c(
            TRUE,
            FALSE,
            TRUE,
            FALSE,
            TRUE
        )
    )

    expect_equal(
        result$counts$n_rejected,
        2
    )
})


test_that("Invalid accounting specifications are rejected", {

    data =
        constraints_test_data()

    expect_error(

        .anon_constraints_validate_specification(
            data,

            rules = list(
                identity = list(
                    type = "sum",

                    components = c(
                        "labour_income",
                        "capital_income"
                    ),

                    target = "total_income",
                    total = 100
                )
            )
        )
    )

    expect_error(

        .anon_constraints_validate_specification(
            data,

            rules = list(
                identity = list(
                    type = "sum",

                    components = c(
                        "labour_income",
                        "labour_income"
                    ),

                    target = "total_income"
                )
            )
        )
    )
})


#### 10. Compositional Constraints ####

test_that("Composition totals are correctly validated", {

    data = data.frame(
        housing = c(
            0.4,
            0.3,
            0.5
        ),

        food = c(
            0.3,
            0.3,
            0.3
        ),

        other = c(
            0.3,
            0.4,
            0.4
        )
    )

    result =
        .anon_check_constraints(
            data,

            rules = list(
                expenditure = list(
                    type = "sum",

                    components = c(
                        "housing",
                        "food",
                        "other"
                    ),

                    total = 1
                )
            )
        )

    expect_identical(
        result$row_valid,
        c(
            TRUE,
            TRUE,
            FALSE
        )
    )
})


test_that("Percentage compositions are supported", {

    data = data.frame(
        housing = c(40, 50),
        food = c(30, 20),
        other = c(30, 30)
    )

    result =
        .anon_check_constraints(
            data,

            rules = list(
                expenditure = list(
                    type = "sum",
                    components = names(data),
                    total = 100
                )
            )
        )

    expect_true(
        result$satisfied
    )

    expect_equal(
        result$counts$n_accepted,
        2
    )
})


#### 11. Conditional Constraints ####

test_that("Structural zero constraints are evaluated correctly", {

    data =
        constraints_test_data()

    result =
        .anon_check_constraints(
            data,

            rules = list(
                unemployment = list(
                    type = "conditional",
                    when = "employed",
                    equals = FALSE,
                    target = "hours",
                    value = 0
                )
            )
        )

    expect_identical(
        result$row_valid,
        c(
            FALSE,
            TRUE,
            TRUE,
            FALSE,
            TRUE
        )
    )

    expect_equal(
        result$counts$n_rejected,
        2
    )
})


test_that("Inactive conditional constraints do not require target values", {

    data = data.frame(
        employed = c(
            TRUE,
            FALSE,
            NA
        ),

        hours = c(
            NA,
            0,
            10
        )
    )

    result =
        .anon_check_constraints(
            data,

            rules = list(
                unemployment = list(
                    type = "conditional",
                    when = "employed",
                    equals = FALSE,
                    target = "hours",
                    value = 0
                )
            )
        )

    expect_identical(
        result$row_valid,
        c(
            TRUE,
            TRUE,
            FALSE
        )
    )

    expect_equal(
        result$summary$n_unknown,
        1
    )
})


#### 12. Deterministic Constraint Repair ####

###### 12.1. Accounting Repair ####

test_that("Explicit accounting repair restores identities", {

    data =
        constraints_test_data()

    result =
        .anon_repair_constraints(
            data,

            rules = list(

                income_identity = list(
                    type = "sum",

                    components = c(
                        "labour_income",
                        "capital_income"
                    ),

                    target = "total_income",

                    repair = TRUE
                )
            )
        )

    expect_false(
        result$before$satisfied
    )

    expect_true(
        result$after$satisfied
    )

    expect_equal(
        result$n_cell_repairs,
        2
    )

    expect_equal(

        result$data$total_income,

        result$data$labour_income +
            result$data$capital_income
    )
})


###### 12.2. Structural Zero Repair ####

test_that("Explicit conditional repair restores structural zeros", {

    data =
        constraints_test_data()

    result =
        .anon_repair_constraints(
            data,

            rules = list(
                unemployment = list(
                    type = "conditional",
                    when = "employed",
                    equals = FALSE,
                    target = "hours",
                    value = 0,
                    repair = TRUE
                )
            )
        )

    expect_equal(
        result$data$hours[
            !result$data$employed
        ],
        c(0, 0)
    )

    expect_true(
        result$satisfied
    )

    expect_equal(
        result$n_cell_repairs,
        2
    )
})


test_that("Repairs are not performed without explicit authorisation", {

    data =
        constraints_test_data()

    result =
        .anon_repair_constraints(
            data,

            rules = list(
                unemployment = list(
                    type = "conditional",
                    when = "employed",
                    equals = FALSE,
                    target = "hours",
                    value = 0
                )
            )
        )

    expect_identical(
        result$data,
        data
    )

    expect_equal(
        result$n_cell_repairs,
        0
    )

    expect_false(
        result$satisfied
    )
})


test_that("Repairs are checked against all remaining constraints", {

    data =
        constraints_test_data()

    result =
        .anon_repair_constraints(
            data,

            constraints = list(
                hours = list(
                    min = 1
                )
            ),

            rules = list(
                unemployment = list(
                    type = "conditional",
                    when = "employed",
                    equals = FALSE,
                    target = "hours",
                    value = 0,
                    repair = TRUE
                )
            )
        )

    expect_false(
        result$satisfied
    )

    expect_equal(
        result$after$counts$n_rejected,
        2
    )
})


#### 13. Constraint-Based Rejection ####

test_that("Invalid rows are rejected rather than clipped", {

    data =
        constraints_test_data()

    result =
        .anon_reject_invalid(
            data,

            constraints = list(
                age = list(
                    min = 18,
                    max = 80
                )
            )
        )

    expect_equal(
        result$n_accepted,
        3
    )

    expect_equal(
        result$n_rejected,
        2
    )

    expect_equal(
        result$data$age,
        c(25, 45, 60)
    )

    expect_true(
        all(
            result$data$age %in%
                data$age
        )
    )
})


test_that("Multiple constraints are enforced simultaneously", {

    data =
        constraints_test_data()

    result =
        .anon_reject_invalid(
            data,

            constraints = list(

                age = list(
                    min = 18,
                    max = 80
                ),

                children = list(
                    integer = TRUE
                )
            )
        )

    expect_equal(
        result$n_accepted,
        2
    )

    expect_equal(
        result$data$age,
        c(25, 60)
    )
})


#### 14. Constraint-Based Regeneration ####

test_that("Regeneration returns the requested number of valid observations", {

    generator = function(n) {

        data.frame(
            income = stats::rnorm(
                n,
                mean = 0,
                sd = 10
            )
        )
    }

    result =
        .anon_enforce_constraints(
            generator = generator,

            n = 100,

            constraints = list(
                income = list(
                    min = 0
                )
            ),

            seed = 123,

            config =
                .anon_constraints_config(
                    max_batches = 20,
                    batch_factor = 3
                )
        )

    expect_s3_class(
        result,
        "anonymiser_constrained_generation"
    )

    expect_equal(
        nrow(result$data),
        100
    )

    expect_true(
        all(result$data$income >= 0)
    )

    expect_true(
        result$assessment$satisfied
    )

    expect_gt(
        result$counts$n_candidates_rejected,
        0
    )

    expect_identical(
        result$status,
        "generated"
    )
})


test_that("Regeneration is reproducible with an explicit seed", {

    generator = function(n) {

        data.frame(
            x = stats::rnorm(n)
        )
    }

    constraints = list(
        x = list(min = 0)
    )

    first =
        .anon_enforce_constraints(
            generator,
            n = 50,
            constraints = constraints,
            seed = 123,

            config =
                .anon_constraints_config(
                    batch_factor = 4
                )
        )

    second =
        .anon_enforce_constraints(
            generator,
            n = 50,
            constraints = constraints,
            seed = 123,

            config =
                .anon_constraints_config(
                    batch_factor = 4
                )
        )

    expect_identical(
        first$data,
        second$data
    )

    expect_identical(
        first$attempts,
        second$attempts
    )
})


test_that("Impossible constraints fail explicitly", {

    generator = function(n) {

        data.frame(
            x = rep(0, n)
        )
    }

    expect_error(

        .anon_enforce_constraints(
            generator = generator,
            n = 100,

            constraints = list(
                x = list(
                    min = 10
                )
            ),

            config =
                .anon_constraints_config(
                    max_batches = 2
                )
        ),

        "valid observations instead of"
    )
})


test_that("Partial generation never returns invalid observations", {

    generator = function(n) {

        data.frame(
            x = c(
                1,
                rep(-1, n - 1L)
            )
        )
    }

    result =
        .anon_enforce_constraints(
            generator = generator,
            n = 100,

            constraints = list(
                x = list(
                    min = 0
                )
            ),

            config =
                .anon_constraints_config(
                    max_batches = 2,
                    batch_factor = 1,
                    on_failure = "partial"
                )
        )

    expect_identical(
        result$status,
        "partially_generated"
    )

    expect_equal(
        nrow(result$data),
        2
    )

    expect_true(
        all(result$data$x >= 0)
    )
})


test_that("Generator schema changes are rejected", {

    call_count = 0L

    generator = function(n) {

        call_count <<-
            call_count + 1L

        if (call_count == 1L) {

            return(
                data.frame(
                    x = rep(-1, n)
                )
            )
        }

        data.frame(
            y = rep(1, n)
        )
    }

    expect_error(

        .anon_enforce_constraints(
            generator = generator,
            n = 10,

            constraints = list(
                x = list(
                    min = 0
                )
            )
        ),

        "column structure changed"
    )
})


#### 15. Complete Constrained Generation ####

###### 15.1. Example Data ####

constrained_test_data = function() {

    .anon_univariate_with_seed(
        seed = 123,

        fun = function() {

            n = 500

            data.frame(

                id = seq_len(n),

                age = sample(
                    18:65,
                    n,
                    replace = TRUE
                ),

                income = stats::rlnorm(
                    n,
                    meanlog = 10,
                    sdlog = 0.5
                ),

                children = stats::rpois(
                    n,
                    lambda = 2
                ),

                employed = sample(
                    c(TRUE, FALSE),
                    n,
                    replace = TRUE
                ),

                hours = stats::rnorm(
                    n,
                    mean = 30,
                    sd = 5
                )
            )
        }
    )
}


###### 15.2. Multivariate Constraint Enforcement ####

test_that("Complete synthetic generation respects explicit constraints", {

    data =
        constrained_test_data()

    result =
        .anon_generate_constrained(
            data = data,
            n = 100,

            constraints = list(

                age = list(
                    min = 18,
                    max = 65,
                    integer = TRUE
                ),

                income = list(
                    min = 0
                ),

                children = list(
                    min = 0,
                    integer = TRUE
                )
            ),

            rules = list(
                unemployment = list(
                    type = "conditional",
                    when = "employed",
                    equals = FALSE,
                    target = "hours",
                    value = 0,
                    repair = TRUE
                )
            ),

            seed = 123,

            assess_dependence = FALSE
        )

    expect_equal(
        nrow(result$data),
        100
    )

    expect_true(
        all(
            result$data$age >= 18 &
                result$data$age <= 65
        )
    )

    expect_true(
        all(result$data$income >= 0)
    )

    expect_true(
        all(
            result$data$children ==
                floor(result$data$children)
        )
    )

    expect_true(
        all(
            result$data$hours[
                !result$data$employed
            ] == 0
        )
    )

    expect_true(
        result$generation$
            constraints_satisfied
    )

    expect_false(
        "id" %in% names(result$data)
    )
})


###### 15.3. Unselected Constraint Variables ####

test_that("Constraints cannot target unselected variables", {

    expect_error(

        .anon_generate_constrained(
            data = constrained_test_data(),

            variables = "income",

            constraints = list(
                age = list(
                    min = 18
                )
            ),

            n = 50,

            seed = 123
        ),

        "unknown or invalid variable"
    )
})


###### 15.4. Dependence Utility After Enforcement ####

test_that("Dependence utility is assessed after constraint enforcement", {

    result =
        .anon_generate_constrained(
            data = constrained_test_data(),

            variables = c(
                "age",
                "income"
            ),

            constraints = list(
                age = list(
                    min = 18,
                    max = 65
                )
            ),

            n = 100,

            seed = 123
        )

    expect_s3_class(
        result$dependence_utility,
        "anonymiser_dependence_utility"
    )

    expect_true(
        result$generation$
            dependence_preservation_assessed
    )
})


#### 16. Original Data Preservation ####

test_that("Constraint repair does not modify original data", {

    data =
        constraints_test_data()

    original = data

    result =
        .anon_repair_constraints(
            data,

            rules = list(
                unemployment = list(
                    type = "conditional",
                    when = "employed",
                    equals = FALSE,
                    target = "hours",
                    value = 0,
                    repair = TRUE
                )
            )
        )

    expect_identical(
        data,
        original
    )
})


#### 17. Privacy Metadata ####

test_that("Constraint enforcement does not establish anonymity", {

    generator = function(n) {

        data.frame(
            x = stats::runif(n)
        )
    }

    result =
        .anon_enforce_constraints(
            generator = generator,
            n = 50,

            constraints = list(
                x = list(
                    min = 0,
                    max = 1
                )
            ),

            seed = 123
        )

    expect_true(
        result$privacy$local_only
    )

    expect_false(
        result$privacy$differential_privacy
    )

    expect_false(
        result$privacy$guaranteed_anonymous
    )

    expect_false(
        result$privacy$safe_for_external_release
    )
})
