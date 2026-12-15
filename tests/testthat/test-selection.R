#### 1. Test Data ####

selection_data = function() {

    data.frame(
        id = 1:10,
        age = 21:30,
        income = seq(
            20000,
            50000,
            length.out = 10
        ),
        gender = factor(
            rep(c("A", "B"), 5)
        ),
        country = rep("Germany", 10),
        year = rep(2026L, 10)
    )

}


#### 2. Variable Selection Validation ####

test_that("NULL selections return an empty character vector", {

    expect_identical(
        .anon_validate_selection(
            selection = NULL,
            available = c("x", "y"),
            argument = "variables"
        ),
        character(0)
    )

})


test_that("Valid variable selections are accepted", {

    expect_identical(
        .anon_validate_selection(
            selection = c("x", "y"),
            available = c("x", "y", "z"),
            argument = "variables"
        ),
        c("x", "y")
    )

})


test_that("Duplicated selections are normalised", {

    expect_identical(
        .anon_validate_selection(
            selection = c("x", "x", "y"),
            available = c("x", "y"),
            argument = "variables"
        ),
        c("x", "y")
    )

})


test_that("Empty character selections are accepted", {

    expect_identical(
        .anon_validate_selection(
            selection = character(0),
            available = c("x", "y"),
            argument = "variables"
        ),
        character(0)
    )

})


test_that("Invalid selections are rejected", {

    invalid_values = list(
        1,
        TRUE,
        NA_character_,
        "",
        " ",
        c("x", NA),
        list("x"),
        matrix("x")
    )

    for (value in invalid_values) {

        expect_error(
            .anon_validate_selection(
                selection = value,
                available = c("x", "y"),
                argument = "variables"
            ),
            "ANON-S317"
        )

    }

})


test_that("Unknown variables are rejected", {

    expect_error(
        .anon_validate_selection(
            selection = c("x", "unknown"),
            available = c("x", "y"),
            argument = "variables"
        ),
        "ANON-S318"
    )

})


#### 3. Named Specification Validation ####

test_that("NULL specifications return empty lists", {

    expect_identical(
        .anon_validate_named_specification(
            specification = NULL,
            available = c("x", "y"),
            argument = "methods"
        ),
        list()
    )

})


test_that("Valid named specifications are accepted", {

    specification = list(
        x = "normal",
        y = "poisson"
    )

    expect_identical(
        .anon_validate_named_specification(
            specification = specification,
            available = c("x", "y"),
            argument = "methods"
        ),
        specification
    )

})


test_that("Non-list specifications are rejected", {

    expect_error(
        .anon_validate_named_specification(
            specification = c(x = "normal"),
            available = "x",
            argument = "methods"
        ),
        "ANON-S319"
    )

})


test_that("Unnamed specifications are rejected", {

    expect_error(
        .anon_validate_named_specification(
            specification = list("normal"),
            available = "x",
            argument = "methods"
        ),
        "ANON-S320"
    )

})


test_that("Duplicated specification names are rejected", {

    expect_error(
        .anon_validate_named_specification(
            specification = list(
                x = "normal",
                x = "gamma"
            ),
            available = "x",
            argument = "methods"
        ),
        "ANON-S321"
    )

})


test_that("Unknown specification names are rejected", {

    expect_error(
        .anon_validate_named_specification(
            specification = list(
                unknown = "normal"
            ),
            available = "x",
            argument = "methods"
        ),
        "ANON-S318"
    )

})


#### 4. Transformation Specifications ####

test_that("Simple transformation specifications are accepted", {

    result = .anon_validate_transform_spec(
        specification = "synthetic_id",
        variable = "id"
    )

    expect_identical(
        result$method,
        "synthetic_id"
    )

    expect_identical(
        result$arguments,
        list()
    )

})


test_that("Advanced transformation specifications are accepted", {

    result = .anon_validate_transform_spec(
        specification = list(
            method = "generalise",
            width = 10
        ),
        variable = "age"
    )

    expect_identical(
        result$method,
        "generalise"
    )

    expect_equal(
        result$arguments$width,
        10
    )

})


test_that("Invalid transformation specifications are rejected", {

    invalid_values = list(
        NULL,
        123,
        "",
        NA_character_,
        c("first", "second"),
        list(),
        list(width = 10),
        list(method = NULL),
        list(method = 123),
        list(method = NA_character_),
        list(method = "a", method = "b")
    )

    for (value in invalid_values) {

        expect_error(
            .anon_validate_transform_spec(
                specification = value,
                variable = "age"
            ),
            "ANON-S322"
        )

    }

})


#### 5. Statistical Method Specifications ####

test_that("Simple statistical methods are accepted", {

    result = .anon_validate_method_spec(
        specification = "normal",
        variable = "income"
    )

    expect_identical(
        result$method,
        "normal"
    )

    expect_identical(
        result$arguments,
        list()
    )

})


test_that("Advanced statistical methods are accepted", {

    result = .anon_validate_method_spec(
        specification = list(
            method = "dirichlet",
            alpha = 1,
            concentration = 0.5
        ),
        variable = "gender"
    )

    expect_identical(
        result$method,
        "dirichlet"
    )

    expect_equal(
        result$arguments$alpha,
        1
    )

    expect_equal(
        result$arguments$concentration,
        0.5
    )

})


test_that("Invalid statistical method specifications are rejected", {

    invalid_values = list(
        NULL,
        TRUE,
        123,
        "",
        NA_character_,
        c("normal", "gamma"),
        list(),
        list(alpha = 1),
        list(method = NULL),
        list(method = 123),
        list(method = "a", method = "b")
    )

    for (value in invalid_values) {

        expect_error(
            .anon_validate_method_spec(
                specification = value,
                variable = "income"
            ),
            "ANON-S323"
        )

    }

})


#### 6. Default Selection Behaviour ####

###### 6.1. Anonymise All Variables ####

test_that("Default behaviour anonymises all variables", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data
    )

    expect_identical(
        result$anonymise,
        names(data)
    )

    expect_length(
        result$preserve,
        0
    )

    expect_length(
        result$exclude,
        0
    )

    expect_length(
        result$transform,
        0
    )

    expect_true(
        all(result$selection$method == "auto")
    )

    expect_false(
        any(result$selection$explicit)
    )

    expect_length(
        result$warnings,
        0
    )

})


###### 6.2. Selected Variables ####

test_that("Explicit variables preserve unspecified variables", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,
        variables = c("age", "income"),
        warn = FALSE
    )

    expect_identical(
        result$anonymise,
        c("age", "income")
    )

    expect_identical(
        result$preserve,
        c("id", "gender", "country", "year")
    )

    expect_identical(
        result$default_action,
        "preserve"
    )

    expect_equal(
        result$summary$anonymise,
        2
    )

    expect_equal(
        result$summary$preserve,
        4
    )

})


###### 6.3. Preserved Variables ####

test_that("Explicit preservation anonymises remaining variables", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,
        preserve = c("country", "year")
    )

    expect_identical(
        result$preserve,
        c("country", "year")
    )

    expect_identical(
        result$anonymise,
        c("id", "age", "income", "gender")
    )

    expect_length(
        result$implicit_preserve,
        0
    )

    expect_identical(
        result$default_action,
        "anonymise"
    )

})


###### 6.4. Excluded Variables ####

test_that("Excluded variables are removed from output selection", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,
        exclude = "id"
    )

    expect_identical(
        result$exclude,
        "id"
    )

    expect_identical(
        result$output,
        setdiff(names(data), "id")
    )

    expect_identical(
        result$anonymise,
        setdiff(names(data), "id")
    )

})


###### 6.5. Transformed Variables ####

test_that("Transformations leave remaining variables anonymised", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,
        transform = list(
            id = "synthetic_id"
        )
    )

    expect_identical(
        result$transform,
        "id"
    )

    expect_identical(
        result$anonymise,
        setdiff(names(data), "id")
    )

    expect_identical(
        result$selection$method[
            result$selection$variable == "id"
        ],
        "synthetic_id"
    )

})


#### 7. Combined Variable Selection ####

test_that("Combined selections are resolved correctly", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,

        variables = c(
            "age",
            "income"
        ),

        preserve = "country",

        exclude = "id",

        transform = list(
            year = "generalise"
        ),

        methods = list(
            income = "lognormal"
        ),

        warn = FALSE
    )

    expect_identical(
        result$anonymise,
        c("age", "income")
    )

    expect_identical(
        result$preserve,
        c("gender", "country")
    )

    expect_identical(
        result$exclude,
        "id"
    )

    expect_identical(
        result$transform,
        "year"
    )

    expect_identical(
        result$implicit_preserve,
        "gender"
    )

    expect_identical(
        result$output,
        c(
            "age",
            "income",
            "gender",
            "country",
            "year"
        )
    )

})


test_that("Explicit selections are correctly identified", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,
        variables = "income",
        preserve = "country",
        exclude = "id",
        warn = FALSE
    )

    expect_true(
        all(
            result$selection$explicit[
                result$selection$variable %in%
                    c("income", "country", "id")
            ]
        )
    )

    expect_false(
        any(
            result$selection$explicit[
                result$selection$variable %in%
                    c("age", "gender", "year")
            ]
        )
    )

})


test_that("Original variable order is preserved", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,
        variables = c("income", "age"),
        exclude = "id",
        warn = FALSE
    )

    expect_identical(
        result$selection$variable,
        names(data)
    )

    expect_identical(
        result$anonymise,
        c("age", "income")
    )

})


#### 8. Selection Conflicts ####

test_that("All pairwise action conflicts are rejected", {

    data = selection_data()

    specifications = list(

        list(
            variables = "age",
            preserve = "age"
        ),

        list(
            variables = "age",
            exclude = "age"
        ),

        list(
            variables = "age",
            transform = list(
                age = "generalise"
            )
        ),

        list(
            preserve = "age",
            exclude = "age"
        ),

        list(
            preserve = "age",
            transform = list(
                age = "generalise"
            )
        ),

        list(
            exclude = "age",
            transform = list(
                age = "generalise"
            )
        )

    )

    for (specification in specifications) {

        expect_error(
            do.call(
                .anon_resolve_selection,
                c(
                    list(data = data),
                    specification
                )
            ),
            "ANON-S324"
        )

    }

})


test_that("Conflict errors retain structured metadata", {

    data = selection_data()

    result = tryCatch(

        .anon_resolve_selection(
            data = data,
            variables = "age",
            preserve = "age"
        ),

        anonymiser_error = function(e) e
    )

    expect_identical(
        result$code,
        "ANON-S324"
    )

    expect_identical(
        result$details$variables,
        "age"
    )

    expect_identical(
        result$details$conflicts[[1]]$actions,
        c("anonymise", "preserve")
    )

})


#### 9. Method Assignment ####

test_that("Unspecified statistical methods use auto", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,
        methods = list(
            income = "lognormal"
        )
    )

    expect_identical(
        result$selection$method[
            result$selection$variable == "income"
        ],
        "lognormal"
    )

    expect_true(
        all(
            result$selection$method[
                result$selection$variable != "income"
            ] == "auto"
        )
    )

})


test_that("Method-specific arguments are retained", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,
        methods = list(
            gender = list(
                method = "dirichlet",
                alpha = 1
            )
        )
    )

    expect_identical(
        result$methods$gender$method,
        "dirichlet"
    )

    expect_equal(
        result$methods$gender$arguments$alpha,
        1
    )

})


test_that("Preserved variables cannot receive generation methods", {

    data = selection_data()

    expect_error(
        .anon_resolve_selection(
            data = data,
            preserve = "income",
            methods = list(
                income = "normal"
            )
        ),
        "ANON-S325"
    )

})


test_that("Excluded variables cannot receive generation methods", {

    data = selection_data()

    expect_error(
        .anon_resolve_selection(
            data = data,
            exclude = "income",
            methods = list(
                income = "normal"
            )
        ),
        "ANON-S325"
    )

})


test_that("Transformed variables cannot receive generation methods", {

    data = selection_data()

    expect_error(
        .anon_resolve_selection(
            data = data,
            transform = list(
                age = "generalise"
            ),
            methods = list(
                age = "poisson"
            )
        ),
        "ANON-S325"
    )

})


test_that("Implicitly preserved variables cannot receive generation methods", {

    data = selection_data()

    expect_error(
        .anon_resolve_selection(
            data = data,
            variables = "age",
            methods = list(
                income = "normal"
            )
        ),
        "ANON-S325"
    )

})


#### 10. Transformation Assignment ####

test_that("Transformation arguments are retained", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,
        transform = list(
            age = list(
                method = "generalise",
                width = 5
            )
        )
    )

    expect_identical(
        result$transforms$age$method,
        "generalise"
    )

    expect_equal(
        result$transforms$age$arguments$width,
        5
    )

    expect_identical(
        result$selection$method[
            result$selection$variable == "age"
        ],
        "generalise"
    )

})


#### 11. Selection Boundaries ####

test_that("Excluding all variables is rejected", {

    data = selection_data()

    expect_error(
        .anon_resolve_selection(
            data = data,
            exclude = names(data)
        ),
        "ANON-S326"
    )

})


test_that("Preserving all variables is permitted", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,
        preserve = names(data),
        warn = FALSE
    )

    expect_identical(
        result$preserve,
        names(data)
    )

    expect_length(
        result$anonymise,
        0
    )

    expect_equal(
        result$summary$output,
        ncol(data)
    )

})


test_that("An explicitly empty variables argument preserves all variables", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,
        variables = character(0),
        warn = FALSE
    )

    expect_length(
        result$anonymise,
        0
    )

    expect_identical(
        result$preserve,
        names(data)
    )

    expect_identical(
        result$default_action,
        "preserve"
    )

})


test_that("Single-variable datasets are supported", {

    data = data.frame(
        x = 1:10
    )

    result = .anon_resolve_selection(
        data = data
    )

    expect_identical(
        result$anonymise,
        "x"
    )

    expect_equal(
        result$summary$total,
        1
    )

})


test_that("Non-standard variable names are supported", {

    data = data.frame(
        "Annual Income" = 1:10,
        "Age (Years)" = 21:30,
        check.names = FALSE
    )

    result = .anon_resolve_selection(
        data = data,
        variables = "Annual Income",
        warn = FALSE
    )

    expect_identical(
        result$anonymise,
        "Annual Income"
    )

    expect_identical(
        result$preserve,
        "Age (Years)"
    )

})


#### 12. Preliminary Privacy Warnings ####

###### 12.1. Implicit Preservation ####

test_that("Implicit preservation generates a privacy warning", {

    data = selection_data()

    expect_warning(
        .anon_resolve_selection(
            data = data,
            variables = "income"
        ),
        "ANON-P103",
        class = "anonymiser_warning"
    )

})


test_that("Implicit preservation warnings retain metadata", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,
        variables = "income",
        warn = FALSE
    )

    expect_length(
        result$warnings,
        1
    )

    expect_identical(
        result$warnings[[1]]$code,
        "ANON-P103"
    )

    expect_identical(
        result$warnings[[1]]$details$severity,
        "MEDIUM"
    )

    expect_identical(
        result$warnings[[1]]$details$variables,
        setdiff(names(data), "income")
    )

})


###### 12.2. No Anonymisation ####

test_that("No anonymisation generates a privacy warning", {

    data = selection_data()

    expect_warning(
        .anon_resolve_selection(
            data = data,
            preserve = names(data)
        ),
        "ANON-P104",
        class = "anonymiser_warning"
    )

})


test_that("No anonymisation warnings retain severity", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,
        preserve = names(data),
        warn = FALSE
    )

    expect_identical(
        result$warnings[[1]]$code,
        "ANON-P104"
    )

    expect_identical(
        result$warnings[[1]]$details$severity,
        "HIGH"
    )

})


###### 12.3. Multiple Privacy Warnings ####

test_that("Multiple privacy warnings are retained", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,
        variables = character(0),
        warn = FALSE
    )

    warning_codes = vapply(
        result$warnings,
        function(x) x$code,
        character(1)
    )

    expect_identical(
        warning_codes,
        c(
            "ANON-P103",
            "ANON-P104"
        )
    )

})


###### 12.4. Warning Suppression ####

test_that("Warning emission can be suppressed", {

    data = selection_data()

    expect_silent(
        .anon_resolve_selection(
            data = data,
            variables = "income",
            warn = FALSE
        )
    )

})


test_that("Suppressing warnings does not remove diagnostics", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,
        variables = "income",
        warn = FALSE
    )

    expect_length(
        result$warnings,
        1
    )

})


test_that("Explicit preservation does not trigger implicit preservation warnings", {

    data = selection_data()

    expect_silent(
        .anon_resolve_selection(
            data = data,
            preserve = c("country", "year")
        )
    )

})


#### 13. Selection Summary ####

test_that("Selection summaries report correct counts", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,

        variables = c(
            "age",
            "income"
        ),

        preserve = "country",

        exclude = "id",

        transform = list(
            year = "generalise"
        ),

        warn = FALSE
    )

    expect_equal(result$summary$total, 6)

    expect_equal(result$summary$anonymise, 2)

    expect_equal(result$summary$preserve, 2)

    expect_equal(result$summary$exclude, 1)

    expect_equal(result$summary$transform, 1)

    expect_equal(result$summary$explicit, 5)

    expect_equal(result$summary$implicit, 1)

    expect_equal(result$summary$output, 5)

    expect_equal(result$summary$implicit_preserve, 1)

})


test_that("Every variable receives exactly one action", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data,
        exclude = "id",
        preserve = "country",
        transform = list(
            year = "generalise"
        )
    )

    expect_equal(
        nrow(result$selection),
        ncol(data)
    )

    expect_equal(
        anyDuplicated(result$selection$variable),
        0
    )

    expect_true(
        all(
            result$selection$action %in%
                c(
                    "anonymise",
                    "preserve",
                    "exclude",
                    "transform"
                )
        )
    )

    expect_setequal(
        c(
            result$anonymise,
            result$preserve,
            result$exclude,
            result$transform
        ),
        names(data)
    )

})


#### 14. Input Integrity ####

test_that("Selection resolution does not modify original data", {

    data = selection_data()

    original = data

    .anon_resolve_selection(
        data = data,
        preserve = "country",
        exclude = "id"
    )

    expect_identical(
        data,
        original
    )

})


test_that("Selection resolution does not retain original records", {

    data = selection_data()

    result = .anon_resolve_selection(
        data = data
    )

    expect_false(
        "data" %in% names(result)
    )

    expect_false(
        "original_data" %in% names(result)
    )

    expect_identical(
        names(result$selection),
        c(
            "variable",
            "action",
            "explicit",
            "method"
        )
    )

})


test_that("Selection resolution does not alter the random seed", {

    set.seed(123)

    original_seed = .Random.seed

    data = selection_data()

    .anon_resolve_selection(
        data = data,
        preserve = "country"
    )

    expect_identical(
        .Random.seed,
        original_seed
    )

})


test_that("Invalid warning controls are rejected", {

    data = selection_data()

    expect_error(
        .anon_resolve_selection(
            data = data,
            warn = "FALSE"
        ),
        "ANON-S313"
    )

})