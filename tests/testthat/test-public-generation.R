#### 1. Public Generation Architecture ####

###### 1.1. Generation Strategy Resolution ####

test_that("Public generation strategies resolve correctly", {

    expect_identical(
        .anon_resolve_generation_method("auto"),
        "conditional"
    )

    expect_identical(
        .anon_resolve_generation_method("independent"),
        "independent"
    )

    expect_identical(
        .anon_resolve_generation_method("conditional"),
        "conditional"
    )

    expect_identical(
        .anon_resolve_generation_method("copula"),
        "copula"
    )

    expect_error(
        .anon_resolve_generation_method("invalid"),
        "ANON-G013"
    )

})


###### 1.2. Dataset Assembly ####

test_that("Generated datasets retain requested column ordering", {

    data = data.frame(
        y = 1:5,
        x = 6:10
    )

    synthetic = .anon_assemble_generated_dataset(
        data = data,
        requested = c("x", "y"),
        n = 5
    )

    expect_identical(
        names(synthetic),
        c("x", "y")
    )

    expect_equal(
        nrow(synthetic),
        5
    )

    expect_identical(
        synthetic$x,
        data$x
    )

})


###### 1.3. Invalid Synthetic Datasets ####

test_that("Invalid generated dataset structures are rejected", {

    expect_false(
        .anon_validate_generated_dataset(
            data = NULL,
            requested = "x",
            n = 10
        )
    )

    expect_false(
        .anon_validate_generated_dataset(
            data = data.frame(y = 1:10),
            requested = "x",
            n = 10
        )
    )

    expect_false(
        .anon_validate_generated_dataset(
            data = data.frame(x = 1:20),
            requested = "x",
            n = 10
        )
    )

    expect_false(
        .anon_validate_generated_dataset(
            data = data.frame(x = numeric(0)),
            requested = "x",
            n = 10
        )
    )

})


###### 1.4. Partial Generation ####

test_that("Incomplete generation is not reported as successful", {

    expect_identical(

        .anon_public_generation_status(
            data = data.frame(x = 1:10),
            requested = c("x", "y"),
            n = 10,
            engine_status = "generated"
        ),

        "partially_generated"
    )

    expect_identical(

        .anon_public_generation_status(
            data = data.frame(x = 1:5),
            requested = "x",
            n = 10,
            engine_status = "generated"
        ),

        "partially_generated"
    )

})


###### 1.5. Generation Failure ####

test_that("Generation failures are explicitly recorded", {

    generator = function() {

        stop("Test generation failure.")

    }

    result = .anon_execute_generation_engine(
        engine = generator,
        arguments = list()
    )

    expect_identical(
        result$status,
        "failed"
    )

    expect_null(
        result$data
    )

    expect_true(
        is.character(result$error_class)
    )

})


#### 2. Generation Execution Integrity ####

###### 2.1. Complete Generated Output ####

test_that(
    "Complete generated output passes integrity assessment",
    {

        dat = data.frame(
            age = 1:10,
            income = seq(1000, 10000, by = 1000)
        )

        result = .anon_assess_generation_integrity(

            data = dat,

            requested = c("age", "income"),

            n = 10

        )

        expect_true(result$available)

        expect_true(result$valid)

        expect_true(result$complete)

        expect_true(result$valid_structure)

        expect_true(result$valid_sample_size)

        expect_true(result$valid_variables)

        expect_identical(result$n_requested, 10L)

        expect_identical(result$n_generated, 10L)

        expect_length(result$omitted, 0L)

        expect_length(result$unexpected, 0L)

    }
)


###### 2.2. Incomplete Generated Output ####

test_that(
    "Missing generated variables are identified",
    {

        dat = data.frame(age = 1:10)

        result = .anon_assess_generation_integrity(

            data = dat,

            requested = c("age", "income"),

            n = 10

        )

        expect_true(result$available)

        expect_true(result$valid)

        expect_false(result$complete)

        expect_identical(
            result$omitted,
            "income"
        )

        expect_identical(
            result$generated,
            "age"
        )

    }
)


###### 2.3. Incorrect Generated Sample Size ####

test_that(
    "Incorrect generated sample sizes fail integrity assessment",
    {

        result = .anon_assess_generation_integrity(

            data = data.frame(age = 1:5),

            requested = "age",

            n = 10

        )

        expect_true(result$available)

        expect_false(result$valid)

        expect_false(result$complete)

        expect_false(result$valid_sample_size)

        expect_identical(result$n_generated, 5L)

        expect_identical(result$n_requested, 10L)

    }
)


###### 2.4. Unexpected Generated Variables ####

test_that(
    "Unexpected generated variables invalidate output",
    {

        dat = data.frame(

            age = 1:10,

            id = 101:110

        )

        result = .anon_assess_generation_integrity(

            data = dat,

            requested = "age",

            n = 10

        )

        expect_false(result$valid)

        expect_false(result$complete)

        expect_false(result$valid_variables)

        expect_identical(
            result$unexpected,
            "id"
        )

    }
)


###### 2.5. Duplicated Generated Variable Names ####

test_that(
    "Duplicated generated variable names invalidate output",
    {

        dat = data.frame(

            age = 1:10,

            income = 11:20

        )

        names(dat) = c("age", "age")

        result = .anon_assess_generation_integrity(

            data = dat,

            requested = "age",

            n = 10

        )

        expect_true(result$duplicate_names)

        expect_false(result$valid)

        expect_false(result$complete)

    }
)


###### 2.6. Unavailable and Invalid Output ####

test_that(
    "Unavailable and invalid generation results are distinguished",
    {

        unavailable = .anon_assess_generation_integrity(

            data = NULL,

            requested = "age",

            n = 10

        )

        invalid = .anon_assess_generation_integrity(

            data = 1:10,

            requested = "age",

            n = 10

        )

        expect_false(unavailable$available)

        expect_false(unavailable$valid)

        expect_true(invalid$available)

        expect_false(invalid$valid_structure)

        expect_false(invalid$valid)

    }
)


###### 2.7. Execution Status Resolution ####

test_that(
    "Execution statuses distinguish complete partial and failed generation",
    {

        complete = .anon_assess_generation_integrity(

            data = data.frame(age = 1:10),

            requested = "age",

            n = 10

        )

        partial = .anon_assess_generation_integrity(

            data = data.frame(age = 1:10),

            requested = c("age", "income"),

            n = 10

        )

        unavailable = .anon_assess_generation_integrity(

            data = NULL,

            requested = "age",

            n = 10

        )

        invalid = .anon_assess_generation_integrity(

            data = data.frame(age = 1:5),

            requested = "age",

            n = 10

        )

        expect_identical(

            .anon_resolve_execution_status(
                "generated",
                "generated",
                complete
            ),

            "generated"

        )

        expect_identical(

            .anon_resolve_execution_status(
                "generated",
                "generated",
                partial
            ),

            "partially_generated"

        )

        expect_identical(

            .anon_resolve_execution_status(
                "not_generated",
                "not_generated",
                unavailable
            ),

            "unavailable"

        )

        expect_identical(

            .anon_resolve_execution_status(
                "generated",
                "generated",
                invalid
            ),

            "failed"

        )

        expect_identical(

            .anon_resolve_execution_status(
                "failed",
                "failed",
                complete
            ),

            "failed"

        )

        expect_identical(

            .anon_resolve_execution_status(
                "generated",
                "generated",
                unavailable
            ),

            "failed"

        )

        expect_identical(

            .anon_resolve_execution_status(
                "partially_generated",
                "partially_generated",
                complete
            ),

            "partially_generated"

        )

    }
)


###### 2.8. Generation Finalisation ####

test_that(
    "Public generation finalisation reconciles execution metadata",
    {

        generation = list(

            status = "generated",

            performed = TRUE,

            requested_method = "auto",

            actual_method = "conditional",

            diagnostics = list(
                engine_status = "generated"
            )

        )

        result = .anon_finalise_public_generation(

            data = data.frame(

                income = 11:20,

                age = 1:10

            ),

            generation = generation,

            requested = c("age", "income"),

            n = 10

        )

        execution = result$generation$diagnostics$execution

        expect_identical(

            names(result$data),

            c("age", "income")

        )

        expect_identical(

            result$generation$status,

            "generated"

        )

        expect_true(result$generation$performed)

        expect_identical(

            result$generation$n_generated,

            10L

        )

        expect_identical(

            execution$status,

            "generated"

        )

        expect_identical(

            execution$requested_method,

            "auto"

        )

        expect_identical(

            execution$executed_method,

            "conditional"

        )

        expect_equal(

            execution$variable_coverage,

            1

        )

        expect_true(execution$output_complete)

        expect_false(execution$output_discarded)

    }
)


###### 2.9. Partial Generation Finalisation ####

test_that(
    "Incomplete output cannot be reported as complete generation",
    {

        generation = list(

            status = "generated",

            performed = TRUE,

            requested_method = "independent",

            actual_method = "independent",

            diagnostics = list(
                engine_status = "generated"
            )

        )

        result = .anon_finalise_public_generation(

            data = data.frame(age = 1:10),

            generation = generation,

            requested = c("age", "income"),

            n = 10

        )

        execution = result$generation$diagnostics$execution

        expect_identical(

            result$generation$status,

            "partially_generated"

        )

        expect_true(result$generation$performed)

        expect_true(execution$output_valid)

        expect_false(execution$output_complete)

        expect_equal(

            execution$variable_coverage,

            0.5

        )

        expect_identical(

            result$generation$diagnostics$omitted,

            "income"

        )

    }
)


###### 2.10. Invalid Output Rejection ####

test_that(
    "Invalid generated datasets are discarded",
    {

        generation = list(

            status = "generated",

            performed = TRUE,

            requested_method = "independent",

            actual_method = "independent",

            diagnostics = list(
                engine_status = "generated"
            )

        )

        result = .anon_finalise_public_generation(

            data = data.frame(age = 1:5),

            generation = generation,

            requested = "age",

            n = 10

        )

        execution = result$generation$diagnostics$execution

        expect_null(result$data)

        expect_identical(

            result$generation$status,

            "failed"

        )

        expect_false(
            result$generation$performed
        )

        expect_identical(

            result$generation$n_generated,

            0L

        )

        expect_true(execution$output_discarded)

        expect_false(execution$output_valid)

        expect_false(execution$output_complete)

        expect_null(execution$executed_method)

        expect_identical(

            execution$attempted_method,

            "independent"

        )

        expect_equal(

            execution$variable_coverage,

            0

        )

    }
)


#### 3. Public Variable-Type Integration ####

###### 3.1. Statistical Generation Families ####

test_that(
    "Public statistical types resolve to appropriate families",
    {

        numerical = c(

            "continuous",

            "discrete",

            "count",

            "proportion"

        )

        categorical = c(

            "binary",

            "nominal",

            "ordinal",

            "logical"

        )

        temporal = c(

            "date",

            "datetime",

            "duration"

        )

        for (type in numerical) {

            expect_identical(

                .anon_public_type_family(type),

                "numerical"

            )

        }

        for (type in categorical) {

            expect_identical(

                .anon_public_type_family(type),

                "categorical"

            )

        }

        for (type in temporal) {

            expect_identical(

                .anon_public_type_family(type),

                "temporal"

            )

        }

        expect_identical(

            .anon_public_type_family("identifier"),

            "identifier"

        )

        expect_identical(

            .anon_public_type_family("text"),

            "unsupported"

        )

        expect_identical(

            .anon_public_type_family("unknown"),

            "unsupported"

        )

        expect_identical(

            .anon_public_type_family(

                type = "continuous",

                constant = TRUE

            ),

            "constant"

        )

        expect_identical(

            .anon_public_type_family(

                type = "unknown",

                all_missing = TRUE

            ),

            "all_missing"

        )

    }
)


###### 3.2. Identifier Protection Priority ####

test_that(
    "Identifier protection takes priority over statistical type",
    {

        expect_identical(

            .anon_public_type_family(

                type = "discrete",

                potential_identifier = TRUE

            ),

            "potential_identifier"

        )

        expect_identical(

            .anon_public_type_family(

                type = "continuous",

                potential_identifier = TRUE,

                constant = TRUE

            ),

            "potential_identifier"

        )

        expect_identical(

            .anon_public_type_family(

                type = "identifier",

                all_missing = TRUE

            ),

            "identifier"

        )

    }
)


###### 3.3. Selected Manual Type Overrides ####

test_that(
    "Manual type overrides are restricted to selected variables",
    {

        types = list(

            age = "continuous",

            income = "continuous",

            children = "count"

        )

        result = .anon_public_type_overrides(

            types = types,

            variables = c("age", "children")

        )

        expect_identical(

            names(result),

            c("age", "children")

        )

        expect_identical(

            result$age,

            "continuous"

        )

        expect_identical(

            result$children,

            "count"

        )

        expect_null(

            .anon_public_type_overrides(

                types = NULL,

                variables = "age"

            )

        )

        expect_null(

            .anon_public_type_overrides(

                types = types,

                variables = "gender"

            )

        )

        expect_null(

            .anon_public_type_overrides(

                types = list(),

                variables = "gender"

            )

        )

    }
)


###### 3.4. Automatic Variable-Type Plan ####

test_that(
    "Public type planning integrates automatic classifications",
    {

        dat = data.frame(

            id = 1:60,

            age = rep(20:49, each = 2),

            income = seq(
                20000,
                80000,
                length.out = 60
            ),

            children = rep(0:3, length.out = 60),

            employed = rep(
                c(TRUE, FALSE),
                length.out = 60
            ),

            gender = factor(

                rep(
                    c("Female", "Male"),
                    length.out = 60
                )

            )

        )

        plan = .anon_create_public_type_plan(
            data = dat
        )

        expect_s3_class(

            plan$variables,

            "data.frame"

        )

        expect_equal(
            plan$summary$total,
            6
        )

        expect_equal(
            plan$summary$automatic,
            6
        )

        expect_equal(
            plan$summary$manual,
            0
        )

        expect_false("id" %in% plan$eligible)

        expect_true("id" %in% plan$ineligible)

        expect_true("age" %in% plan$eligible)

        expect_true("income" %in% plan$eligible)

        expect_true("children" %in% plan$eligible)

        expect_true("employed" %in% plan$eligible)

        expect_true("gender" %in% plan$eligible)

        expect_true(plan$local_only)

        expect_false(plan$original_records_retained)

    }
)


###### 3.5. Manual Variable-Type Integration ####

test_that(
    "Public type planning preserves manual classifications",
    {

        dat = data.frame(

            age = rep(20:49, each = 2),

            income = seq(
                20000,
                80000,
                length.out = 60
            )

        )

        plan = .anon_create_public_type_plan(

            data = dat,

            types = list(

                age = "continuous"

            )

        )

        age = plan$variables[
            plan$variables$variable == "age",
            ,
            drop = FALSE
        ]

        expect_identical(

            age$type,

            "continuous"

        )

        expect_identical(

            age$source,

            "manual"

        )

        expect_identical(

            age$family,

            "numerical"

        )

        expect_true(age$eligible)

        expect_equal(

            plan$summary$manual,

            1

        )

        expect_equal(

            plan$summary$automatic,

            1

        )

    }
)


###### 3.6. Constant and Entirely Missing Variables ####

test_that(
    "Constant and entirely missing variables receive special handling",
    {

        dat = data.frame(

            constant_value = rep(7.5, 60),

            missing_value = rep(NA_real_, 60)

        )

        plan = .anon_create_public_type_plan(
            data = dat
        )

        expect_identical(

            plan$variables$family,

            c("constant", "all_missing")

        )

        expect_true(

            all(plan$variables$eligible)

        )

        expect_equal(
            plan$summary$constant,
            1
        )

        expect_equal(
            plan$summary$all_missing,
            1
        )

    }
)


###### 3.7. Temporal Variable-Type Integration ####

test_that(
    "Date datetime and duration variables remain eligible",
    {

        dat = data.frame(

            interview_date = as.Date(

                rep(0:29, each = 2),

                origin = "2020-01-01"

            ),

            interview_time = as.POSIXct(

                rep(0:29, each = 2) * 3600,

                origin = "2020-01-01",

                tz = "UTC"

            ),

            travel_duration = as.difftime(

                rep(1:10, length.out = 60),

                units = "mins"

            )

        )

        plan = .anon_create_public_type_plan(
            data = dat
        )

        expect_identical(

            plan$variables$type,

            c("date", "datetime", "duration")

        )

        expect_true(

            all(plan$variables$family == "temporal")

        )

        expect_true(

            all(plan$variables$eligible)

        )

    }
)


###### 3.8. Type-Compatible Engine Inputs ####

test_that(
    "Protected variables are removed before engine execution",
    {

        dat = data.frame(

            id = 1:60,

            age = rep(20:49, each = 2),

            income = seq(
                20000,
                80000,
                length.out = 60
            )

        )

        original = dat

        result = .anon_prepare_public_type_inputs(

            data = dat,

            types = list(

                id = "identifier",

                age = "continuous"

            )

        )

        expect_identical(

            names(result$data),

            c("age", "income")

        )

        expect_identical(

            names(result$types),

            "age"

        )

        expect_identical(

            result$types$age,

            "continuous"

        )

        expect_identical(

            result$plan$identifiers,

            "id"

        )

        expect_equal(

            nrow(result$data),

            nrow(dat)

        )

        expect_identical(

            dat,

            original

        )

    }
)


###### 3.9. Potential Identifier Integration ####

test_that(
    "Manual type overrides do not bypass identifier protection",
    {

        dat = data.frame(

            age = 20:79,

            income = seq(
                20000,
                80000,
                length.out = 60
            )

        )

        result = .anon_prepare_public_type_inputs(

            data = dat,

            types = list(

                age = "continuous"

            )

        )

        expect_true(

            "age" %in% result$plan$ineligible

        )

        expect_false(

            "age" %in% names(result$data)

        )

        expect_null(result$types)

        expect_identical(

            names(result$data),

            "income"

        )

    }
)


###### 3.10. Empty Eligible Generation Scope ####

test_that(
    "Datasets without eligible variables are handled explicitly",
    {

        dat = data.frame(id = 1:60)

        result = .anon_prepare_public_type_inputs(

            data = dat,

            types = list(
                id = "identifier"
            )

        )

        expect_s3_class(

            result$data,

            "data.frame"

        )

        expect_equal(

            ncol(result$data),

            0

        )

        expect_equal(

            nrow(result$data),

            60

        )

        expect_length(

            result$plan$eligible,

            0

        )

        expect_identical(

            result$plan$ineligible,

            "id"

        )

    }
)


###### 3.11. Type Generation Outcome Assessment ####

test_that(
    "Type outcomes distinguish generated and ineligible variables",
    {

        dat = data.frame(

            id = 1:60,

            age = rep(20:49, each = 2),

            income = seq(
                20000,
                80000,
                length.out = 60
            )

        )

        plan = .anon_create_public_type_plan(

            data = dat,

            types = list(id = "identifier")

        )

        synthetic = data.frame(

            age = rep(20:29, each = 2)

        )

        result = .anon_assess_public_type_outcomes(

            plan = plan,

            data = synthetic

        )

        expect_identical(

            result$variables$status,

            c(
                "ineligible",
                "generated",
                "not_generated"
            )

        )

        expect_equal(
            result$summary$requested,
            3
        )

        expect_equal(
            result$summary$eligible,
            2
        )

        expect_equal(
            result$summary$generated,
            1
        )

        expect_equal(
            result$summary$omitted,
            2
        )

        expect_true(

            result$identifier_protection_satisfied

        )

        expect_false(

            result$original_records_retained

        )

        expect_false(

            result$fitted_models_retained

        )

    }
)


###### 3.12. Unexpected Identifier Output ####

test_that(
    "Unexpected generation of protected variables is detected",
    {

        dat = data.frame(

            id = 1:60,

            age = rep(20:49, each = 2)

        )

        plan = .anon_create_public_type_plan(

            data = dat,

            types = list(id = "identifier")

        )

        synthetic = data.frame(

            id = 1:10,

            age = rep(20:24, each = 2)

        )

        result = .anon_assess_public_type_outcomes(

            plan = plan,

            data = synthetic

        )

        expect_false(

            result$identifier_protection_satisfied

        )

        expect_identical(

            result$unexpected_ineligible,

            "id"

        )

    }
)


#### 4. Special Variable Generation ####

###### 4.1. Constant Numerical Variables ####

test_that(
    "Constant numerical variables receive the requested sample size",
    {

        result = .anon_generate_special_values(

            x = rep(7.5, 60),

            family = "constant",

            n = 100

        )

        expect_length(result, 100)

        expect_equal(

            result,

            rep(7.5, 100)

        )

        expect_type(result, "double")

    }
)


###### 4.2. Entirely Missing Numerical Variables ####

test_that(
    "Entirely missing numerical variables preserve their storage type",
    {

        result = .anon_generate_special_values(

            x = rep(NA_real_, 60),

            family = "all_missing",

            n = 100

        )

        expect_length(result, 100)

        expect_true(all(is.na(result)))

        expect_type(result, "double")

    }
)


###### 4.3. Constant Categorical Variables ####

test_that(
    "Constant factor generation preserves factor levels",
    {

        x = factor(

            rep("A", 60),

            levels = c("A", "B", "C")

        )

        result = .anon_generate_special_values(

            x = x,

            family = "constant",

            n = 100

        )

        expect_s3_class(result, "factor")

        expect_identical(

            levels(result),

            levels(x)

        )

        expect_length(result, 100)

        expect_true(all(result == "A"))

    }
)


###### 4.4. Constant Temporal Variables ####

test_that(
    "Constant date generation preserves the Date class",
    {

        x = rep(

            as.Date("2020-01-01"),

            60

        )

        result = .anon_generate_special_values(

            x = x,

            family = "constant",

            n = 100

        )

        expect_s3_class(result, "Date")

        expect_length(result, 100)

        expect_true(

            all(result == as.Date("2020-01-01"))

        )

    }
)


###### 4.5. Entirely Missing Temporal Variables ####

test_that(
    "Entirely missing date generation preserves the Date class",
    {

        x = rep(

            as.Date(NA),

            60

        )

        result = .anon_generate_special_values(

            x = x,

            family = "all_missing",

            n = 100

        )

        expect_s3_class(result, "Date")

        expect_length(result, 100)

        expect_true(all(is.na(result)))

    }
)


###### 4.6. Unsupported Special Generation Families ####

test_that(
    "Regular numerical variables are not generated by special handling",
    {

        result = .anon_generate_special_values(

            x = 1:10,

            family = "numerical",

            n = 100

        )

        expect_null(result)

    }
)


#### 5. Special Generation Summary ####

###### 5.1. Existing Generation Summary ####

test_that(
    "Existing generation summary statuses are updated",
    {

        summary = data.frame(

            variable = c("income", "constant"),

            status = c(
                "generated",
                "not_generated"
            )

        )

        result = .anon_update_special_generation_summary(

            summary = summary,

            generated = "constant"

        )

        expect_identical(

            result$status,

            c("generated", "generated")

        )

        expect_identical(

            result$variable,

            summary$variable

        )

        expect_equal(nrow(result), 2)

    }
)


###### 5.2. Additional Generation Summary Entries ####

test_that(
    "Special generation appends missing summary entries",
    {

        summary = data.frame(

            variable = "income",

            status = "generated"

        )

        result = .anon_update_special_generation_summary(

            summary = summary,

            generated = c(

                "constant",

                "missing"

            )

        )

        expect_identical(

            result$variable,

            c(
                "income",
                "constant",
                "missing"
            )

        )

        expect_true(

            all(result$status == "generated")

        )

        expect_equal(nrow(result), 3)

    }
)


#### 6. Special Generation Completion ####

###### 6.1. Complete Special-Only Dataset ####

test_that(
    "Special-only datasets can be completed without model fitting",
    {

        arguments = list(

            data = data.frame(

                constant_value = rep(7.5, 60),

                missing_value = rep(NA_real_, 60)

            ),

            n = 100

        )

        result = .anon_complete_special_generation(

            result = list(

                status = "not_generated",

                data = NULL,

                summary = NULL

            ),

            arguments = arguments

        )

        expect_identical(

            result$status,

            "generated"

        )

        expect_s3_class(

            result$data,

            "data.frame"

        )

        expect_equal(

            nrow(result$data),

            100

        )

        expect_identical(

            names(result$data),

            names(arguments$data)

        )

        expect_equal(

            result$data$constant_value,

            rep(7.5, 100)

        )

        expect_length(

            result$data$missing_value,

            100

        )

        expect_true(

            all(is.na(result$data$missing_value))

        )

        expect_identical(

            result$special_generated,

            c(

                "constant_value",

                "missing_value"

            )

        )

    }
)


###### 6.2. Mixed Statistical and Special Generation ####

test_that(
    "Special generation completes partially generated mixed datasets",
    {

        arguments = list(

            data = data.frame(

                income = seq(
                    1000,
                    2000,
                    length.out = 60
                ),

                constant_value = rep(7.5, 60)

            ),

            n = 100

        )

        generated_income = seq(

            1200,

            2500,

            length.out = 100

        )

        result = .anon_complete_special_generation(

            result = list(

                status = "partially_generated",

                data = data.frame(

                    income = generated_income

                )

            ),

            arguments = arguments

        )

        expect_identical(

            result$status,

            "generated"

        )

        expect_identical(

            result$data$income,

            generated_income

        )

        expect_equal(

            result$data$constant_value,

            rep(7.5, 100)

        )

        expect_identical(

            names(result$data),

            names(arguments$data)

        )

    }
)


###### 6.3. Failed Engine Protection ####

test_that(
    "Special generation does not override engine failures",
    {

        initial = list(

            status = "failed",

            data = NULL

        )

        result = .anon_complete_special_generation(

            result = initial,

            arguments = list(

                data = data.frame(

                    constant_value = rep(7.5, 60)

                ),

                n = 100

            )

        )

        expect_identical(result, initial)

    }
)


###### 6.4. Invalid Sample Size Protection ####

test_that(
    "Special generation does not repair malformed sample sizes",
    {

        initial = list(

            status = "partially_generated",

            data = data.frame(

                income = 1:10

            )

        )

        result = .anon_complete_special_generation(

            result = initial,

            arguments = list(

                data = data.frame(

                    income = rep(1:10, 6),

                    constant_value = rep(7.5, 60)

                ),

                n = 100

            )

        )

        expect_identical(result, initial)

    }
)


###### 6.5. Composition Protection ####

test_that(
    "Special generation does not independently generate composition components",
    {

        initial = list(

            status = "not_generated",

            data = NULL

        )

        result = .anon_complete_special_generation(

            result = initial,

            arguments = list(

                data = data.frame(

                    share_a = rep(0.4, 60),

                    share_b = rep(0.6, 60)

                ),

                compositions = list(

                    shares = c(
                        "share_a",
                        "share_b"
                    )

                ),

                n = 100

            )

        )

        expect_identical(result, initial)

    }
)


###### 6.6. Random Number Generator Preservation ####

test_that(
    "Deterministic special generation preserves the RNG state",
    {

        set.seed(123)

        original_seed = .Random.seed

        .anon_generate_special_values(

            x = rep(7.5, 60),

            family = "constant",

            n = 100

        )

        .anon_generate_special_values(

            x = rep(NA_real_, 60),

            family = "all_missing",

            n = 100

        )

        expect_identical(

            .Random.seed,

            original_seed

        )

    }
)


#### 7. Public Distribution Selection ####

###### 7.1. Distribution Compatibility ####

test_that(
    "Public distribution compatibility respects statistical types",
    {

        expect_true(

            .anon_public_distribution_compatible(

                "normal",

                "continuous"

            )

        )

        expect_true(

            .anon_public_distribution_compatible(

                "poisson",

                "count"

            )

        )

        expect_true(

            .anon_public_distribution_compatible(

                "beta",

                "proportion"

            )

        )

        expect_true(

            .anon_public_distribution_compatible(

                "discretised_normal",

                "discrete"

            )

        )

        expect_false(

            .anon_public_distribution_compatible(

                "normal",

                "nominal"

            )

        )

        expect_false(

            .anon_public_distribution_compatible(

                "poisson",

                "continuous"

            )

        )

        expect_false(

            .anon_public_distribution_compatible(

                "normal",

                "identifier"

            )

        )

    }
)


###### 7.2. Explicit Distribution Specifications ####

test_that(
    "Explicit distribution specifications are normalised correctly",
    {

        result = .anon_public_distribution_specs(

            methods = list(

                income = list(

                    method = "lognormal",

                    arguments = list(

                        fallback = "auto"

                    )

                ),

                children = "poisson",

                height = "auto"

            )

        )

        expect_identical(

            names(result),

            c("income", "children")

        )

        expect_identical(

            result$income$model,

            "lognormal"

        )

        expect_identical(

            result$income$fallback,

            "auto"

        )

        expect_identical(

            result$children$model,

            "poisson"

        )

        expect_identical(

            result$children$fallback,

            "none"

        )

        expect_length(

            result$income$arguments,

            0

        )

    }
)


###### 7.3. Distribution Validation ####

test_that(
    "Explicit distribution overrides are validated",
    {

        expect_true(

            .anon_validate_public_distribution_methods(

                methods = list(

                    income = "normal"

                ),

                method = "independent"

            )

        )

        expect_error(

            .anon_validate_public_distribution_methods(

                methods = list(

                    income = "normal"

                ),

                method = "conditional"

            ),

            "ANON-G013"

        )

        expect_error(

            .anon_validate_public_distribution_methods(

                methods = list(

                    income = "invalid"

                ),

                method = "independent"

            ),

            "ANON-G013"

        )

        expect_error(

            .anon_validate_public_distribution_methods(

                methods = list(

                    share_a = "beta"

                ),

                method = "independent",

                compositions = list(

                    shares = c(

                        "share_a",

                        "share_b"

                    )

                )

            ),

            "ANON-G013"

        )

    }
)


###### 7.4. Distribution Override Seed ####

test_that(
    "Distribution override seeds are deterministic and distinct",
    {

        expect_identical(

            .anon_public_distribution_seed(123, 1),

            .anon_public_distribution_seed(123, 1)

        )

        expect_false(

            identical(

                .anon_public_distribution_seed(123, 1),

                .anon_public_distribution_seed(123, 2)

            )

        )

        expect_null(

            .anon_public_distribution_seed(NULL, 1)

        )

    }
)


###### 7.5. Normal Distribution Override ####

test_that(
    "Explicit normal distribution generation succeeds",
    {

        x = seq(

            150.1,

            190.1,

            length.out = 100

        )

        result = .anon_execute_distribution_override(

            x = x,

            type = "continuous",

            specification = list(

                model = "normal",

                arguments = list(),

                fallback = "none"

            ),

            n = 200,

            seed = 123

        )

        expect_identical(

            result$status,

            "generated"

        )

        expect_true(result$fitted)

        expect_identical(

            result$actual_model,

            "normal"

        )

        expect_length(result$values, 200)

        expect_true(

            all(is.finite(result$values))

        )

    }
)


###### 7.6. Count Distribution Override ####

test_that(
    "Explicit count generation preserves count boundaries",
    {

        result = .anon_execute_distribution_override(

            x = rep(0:5, 20),

            type = "count",

            specification = list(

                model = "poisson",

                arguments = list(),

                fallback = "none"

            ),

            n = 200,

            seed = 123

        )

        expect_identical(

            result$status,

            "generated"

        )

        expect_identical(

            result$actual_model,

            "poisson"

        )

        expect_length(result$values, 200)

        expect_true(

            all(result$values >= 0)

        )

        expect_true(

            all(result$values == round(result$values))

        )

    }
)


###### 7.7. Invalid Distribution Compatibility ####

test_that(
    "Incompatible distribution overrides produce no observations",
    {

        result = .anon_execute_distribution_override(

            x = rep(0:5, 20),

            type = "count",

            specification = list(

                model = "normal",

                arguments = list(),

                fallback = "none"

            ),

            n = 200,

            seed = 123

        )

        expect_identical(

            result$status,

            "incompatible"

        )

        expect_false(result$fitted)

        expect_null(result$values)

    }
)


###### 7.8. Automatic Distribution Fitting Diagnostics ####

test_that(
    "Automatic distribution diagnostics report selected models",
    {

        dat = data.frame(

            income = rep(

                seq(

                    20000.5,

                    80000.5,

                    length.out = 60

                ),

                2

            )

        )

        result =

            .anon_public_distribution_fit_diagnostics(

                data = dat

            )

        expect_s3_class(result, "data.frame")

        expect_identical(

            result$variable,

            "income"

        )

        expect_true(result$fitted)

        expect_false(

            is.na(result$selected_model)

        )

    }
)


#### 8. Public Bayesian Categorical Generation ####

###### 8.1. Categorical Method Resolution ####

test_that(
    "Public categorical method aliases resolve correctly",
    {

        expect_identical(

            .anon_resolve_public_categorical_method(

                "dirichlet"

            ),

            "dirichlet_categorical"

        )

        expect_identical(

            .anon_resolve_public_categorical_method(

                "dirichlet_categorical"

            ),

            "dirichlet_categorical"

        )

        expect_identical(

            .anon_resolve_public_categorical_method(

                "beta_bernoulli"

            ),

            "beta_bernoulli"

        )

    }
)


###### 8.2. Bayesian Prior Specification ####

test_that(
    "Public categorical prior specifications are normalised",
    {

        alpha_config =

            .anon_public_categorical_config(

                arguments = list(

                    alpha = 2

                )

            )

        prior_config =

            .anon_public_categorical_config(

                arguments = list(

                    prior = 2

                )

            )

        expect_identical(

            alpha_config,

            prior_config

        )

        expect_equal(

            alpha_config$prior,

            2

        )

        expect_error(

            .anon_public_categorical_config(

                arguments = list(

                    alpha = 1,

                    prior = 2

                )

            ),

            "ANON-G013"

        )

        expect_error(

            .anon_public_categorical_config(

                arguments = list(

                    invalid = TRUE

                )

            ),

            "ANON-G013"

        )

    }
)


###### 8.3. Posterior Probability Strategies ####

test_that(
    "Public categorical configuration supports posterior strategies",
    {

        posterior_draw =

            .anon_public_categorical_config(

                arguments = list(

                    probabilities = "posterior_draw"

                )

            )

        posterior_mean =

            .anon_public_categorical_config(

                arguments = list(

                    probabilities = "posterior_mean"

                )

            )

        expect_identical(

            posterior_draw$probabilities,

            "posterior_draw"

        )

        expect_identical(

            posterior_mean$probabilities,

            "posterior_mean"

        )

    }
)


###### 8.4. Nominal Categorical Generation ####

test_that(
    "Explicit Dirichlet generation preserves nominal factor levels",
    {

        x = factor(

            rep(

                c("A", "B", "C"),

                times = c(60, 40, 20)

            )

        )

        result = .anon_execute_categorical_override(

            x = x,

            variable = "country",

            type = "nominal",

            specification = list(

                model = "dirichlet",

                arguments = list(

                    alpha = 1

                )

            ),

            n = 200,

            seed = 123

        )

        expect_identical(

            result$status,

            "generated"

        )

        expect_identical(

            result$actual_model,

            "dirichlet_categorical"

        )

        expect_true(result$fitted)

        expect_true(result$posterior_estimated)

        expect_s3_class(result$values, "factor")

        expect_identical(

            levels(result$values),

            levels(x)

        )

        expect_length(result$values, 200)

        expect_true(

            all(result$values %in% levels(x))

        )

    }
)


###### 8.5. Ordinal Categorical Generation ####

test_that(
    "Explicit Dirichlet generation preserves ordinal factor ordering",
    {

        x = ordered(

            rep(

                c("Low", "Medium", "High"),

                each = 40

            ),

            levels = c(

                "Low",

                "Medium",

                "High"

            )

        )

        result = .anon_execute_categorical_override(

            x = x,

            variable = "education",

            type = "ordinal",

            specification = list(

                model = "dirichlet",

                arguments = list(

                    prior = 1

                )

            ),

            n = 200,

            seed = 123

        )

        expect_identical(

            result$status,

            "generated"

        )

        expect_true(is.ordered(result$values))

        expect_identical(

            levels(result$values),

            levels(x)

        )

        expect_true(result$posterior_estimated)

        expect_length(result$values, 200)

    }
)


###### 8.6. Beta-Bernoulli Generation ####

test_that(
    "Explicit Beta-Bernoulli generation preserves logical variables",
    {

        x = rep(

            c(TRUE, FALSE),

            times = c(80, 40)

        )

        result = .anon_execute_categorical_override(

            x = x,

            variable = "employed",

            type = "binary",

            specification = list(

                model = "beta_bernoulli",

                arguments = list(

                    prior = 1

                )

            ),

            n = 200,

            seed = 123

        )

        expect_identical(

            result$status,

            "generated"

        )

        expect_identical(

            result$actual_model,

            "beta_bernoulli"

        )

        expect_true(result$fitted)

        expect_true(result$posterior_estimated)

        expect_type(result$values, "logical")

        expect_length(result$values, 200)

        expect_false(anyNA(result$values))

    }
)


###### 8.7. Bayesian Categorical Identifier Protection ####

test_that(
    "Bayesian categorical fitting cannot bypass identifier protection",
    {

        result = .anon_execute_categorical_override(

            x = factor(rep(c("A", "B"), 60)),

            variable = "identifier",

            type = "nominal",

            specification = list(

                model = "dirichlet",

                arguments = list()

            ),

            n = 200,

            seed = 123,

            potential_identifier = TRUE

        )

        expect_identical(

            result$status,

            "ineligible"

        )

        expect_false(result$fitted)

        expect_false(result$posterior_estimated)

        expect_null(result$values)

    }
)


###### 8.8. Sparse Category Protection ####

test_that(
    "Public Bayesian generation respects rare-category suppression",
    {

        x = factor(

            c(

                rep("A", 60),

                rep("B", 59),

                "Rare"

            )

        )

        result = .anon_execute_categorical_override(

            x = x,

            variable = "category",

            type = "nominal",

            specification = list(

                model = "dirichlet",

                arguments = list(

                    min_count = 5

                )

            ),

            n = 500,

            seed = 123

        )

        expect_identical(

            result$status,

            "generated"

        )

        expect_length(result$values, 500)

        expect_false(

            any(

                as.character(result$values) == "Rare"

            )

        )

    }
)


###### 8.9. Categorical Constant Generation Protection ####

test_that(
    "Special generation does not bypass constant-category protection",
    {

        initial = list(

            status = "not_generated",

            data = NULL

        )

        result = .anon_complete_special_generation(

            result = initial,

            arguments = list(

                data = data.frame(

                    category = factor(

                        rep("A", 60)

                    )

                ),

                types = list(

                    category = "nominal"

                ),

                n = 100

            )

        )

        expect_identical(

            result,

            initial

        )

    }
)


###### 8.10. Categorical Method Validation ####

test_that(
    "Explicit categorical methods are validated correctly",
    {

        expect_true(

            .anon_validate_public_distribution_methods(

                methods = list(

                    gender = "dirichlet",

                    employed = "beta_bernoulli"

                ),

                method = "independent"

            )

        )

        expect_error(

            .anon_validate_public_distribution_methods(

                methods = list(

                    gender = "dirichlet"

                ),

                method = "conditional"

            ),

            "ANON-G013"

        )

        expect_error(

            .anon_validate_public_distribution_methods(

                methods = list(

                    gender = list(

                        method = "dirichlet",

                        fallback = "auto"

                    )

                ),

                method = "independent"

            ),

            "ANON-G013"

        )

    }
)


###### 8.11. Raw Categorical Method Specifications ####

test_that(
    "Raw categorical method arguments are retained",
    {

        result = .anon_public_distribution_specs(

            methods = list(

                gender = list(

                    method = "dirichlet",

                    alpha = 2,

                    probabilities = "posterior_mean"

                )

            )

        )

        expect_identical(

            result$gender$model,

            "dirichlet"

        )

        expect_equal(

            result$gender$arguments$alpha,

            2

        )

        expect_identical(

            result$gender$arguments$probabilities,

            "posterior_mean"

        )

    }
)


#### 9. Public Compositional Data Generation ####

###### 9.1. Scalar Composition Totals ####

test_that(
    "Scalar composition totals apply to all specified groups",
    {

        compositions = list(

            shares = c("a", "b"),

            expenditure = c("c", "d")

        )

        result = .anon_public_composition_totals(

            compositions = compositions,

            totals = 100

        )

        expect_identical(

            names(result),

            c("shares", "expenditure")

        )

        expect_equal(

            unname(result),

            c(100, 100)

        )

    }
)


###### 9.2. Group-Specific Composition Totals ####

test_that(
    "Named composition totals are matched to group names",
    {

        compositions = list(

            shares = c("a", "b"),

            expenditure = c("c", "d")

        )

        result = .anon_public_composition_totals(

            compositions = compositions,

            totals = c(

                expenditure = 100,

                shares = 1

            )

        )

        expect_identical(

            names(result),

            c("shares", "expenditure")

        )

        expect_equal(

            unname(result),

            c(1, 100)

        )

        expect_error(

            .anon_public_composition_totals(

                compositions = compositions,

                totals = c(shares = 1)

            ),

            "ANON-G013"

        )

        expect_error(

            .anon_public_composition_totals(

                compositions = compositions,

                totals = 0

            ),

            "ANON-G013"

        )

        expect_error(

            .anon_public_composition_totals(

                compositions = compositions,

                totals = Inf

            ),

            "ANON-G013"

        )

    }
)


###### 9.3. Composition Group Validation ####

test_that(
    "Public composition groups require distinct available variables",
    {

        expect_true(

            .anon_validate_public_composition_groups(

                compositions = list(

                    shares = c("a", "b")

                ),

                available = c("a", "b", "c")

            )

        )

        expect_error(

            .anon_validate_public_composition_groups(

                compositions = list(

                    shares = "a"

                ),

                available = c("a", "b")

            ),

            "ANON-G013"

        )

        expect_error(

            .anon_validate_public_composition_groups(

                compositions = list(

                    shares = c("a", "a")

                ),

                available = c("a", "b")

            ),

            "ANON-G013"

        )

        expect_error(

            .anon_validate_public_composition_groups(

                compositions = list(

                    shares = c("a", "c")

                ),

                available = c("a", "b")

            ),

            "ANON-G013"

        )

    }
)


###### 9.4. Overlapping Composition Groups ####

test_that(
    "Overlapping composition groups are rejected",
    {

        expect_error(

            .anon_validate_public_composition_groups(

                compositions = list(

                    group_a = c("a", "b"),

                    group_b = c("b", "c")

                ),

                available = c("a", "b", "c")

            ),

            "ANON-G013"

        )

    }
)


###### 9.5. Valid Composition Input ####

test_that(
    "Valid interior compositions are eligible",
    {

        x = rep(

            seq(0.1, 0.9, length.out = 30),

            2

        )

        dat = data.frame(

            a = x,

            b = 1 - x

        )

        result = .anon_assess_public_composition_input(

            data = dat,

            variables = c("a", "b"),

            total = 1

        )

        expect_true(result$eligible)

        expect_identical(

            result$status,

            "eligible"

        )

        expect_equal(result$n_original, 60)

        expect_equal(result$n_complete, 60)

        expect_equal(result$n_boundary, 0)

        expect_false(

            result$zero_replacement_performed

        )

    }
)


###### 9.6. Boundary Composition Protection ####

test_that(
    "Boundary compositions are explicitly identified",
    {

        x = c(

            0,

            1,

            rep(0.4, 58)

        )

        dat = data.frame(

            a = x,

            b = 1 - x

        )

        result = .anon_assess_public_composition_input(

            data = dat,

            variables = c("a", "b"),

            total = 1

        )

        expect_false(result$eligible)

        expect_identical(

            result$status,

            "boundary_not_supported"

        )

        expect_equal(result$n_boundary, 2)

        expect_equal(

            result$n_zero_components,

            2

        )

        expect_false(

            result$zero_replacement_performed

        )

    }
)


###### 9.7. Invalid Composition Totals ####

test_that(
    "Original composition observations must satisfy the requested total",
    {

        dat = data.frame(

            a = rep(0.6, 60),

            b = rep(0.6, 60)

        )

        expect_error(

            .anon_assess_public_composition_input(

                data = dat,

                variables = c("a", "b"),

                total = 1

            ),

            "ANON-G013"

        )

    }
)


###### 9.8. Composition Output Integrity ####

test_that(
    "Generated composition integrity verifies totals and boundaries",
    {

        x = seq(

            0.1,

            0.9,

            length.out = 100

        )

        result = .anon_assess_public_composition_output(

            data = data.frame(

                a = x,

                b = 1 - x

            ),

            variables = c("a", "b"),

            total = 1,

            n = 100

        )

        expect_true(result$available)

        expect_true(result$complete)

        expect_true(result$valid)

        expect_true(result$non_negative)

        expect_true(result$totals_preserved)

        expect_equal(result$n_generated, 100)

        expect_equal(

            result$max_total_error,

            0,

            tolerance = 1e-8

        )

        expect_identical(

            result$status,

            "generated"

        )

    }
)


###### 9.9. Invalid Generated Composition Totals ####

test_that(
    "Incorrect generated composition totals invalidate the group",
    {

        result = .anon_assess_public_composition_output(

            data = data.frame(

                a = rep(0.6, 100),

                b = rep(0.6, 100)

            ),

            variables = c("a", "b"),

            total = 1,

            n = 100

        )

        expect_false(result$valid)

        expect_true(result$non_negative)

        expect_false(result$totals_preserved)

        expect_identical(

            result$status,

            "invalid_output"

        )

    }
)


###### 9.10. Partial Composition Groups ####

test_that(
    "Individual generated components do not constitute a complete composition",
    {

        result = .anon_assess_public_composition_output(

            data = data.frame(

                a = rep(0.4, 100)

            ),

            variables = c("a", "b"),

            total = 1,

            n = 100

        )

        expect_false(result$complete)

        expect_false(result$valid)

        expect_identical(

            result$status,

            "partial_group"

        )

        expect_identical(

            result$omitted,

            "b"

        )

    }
)


###### 9.11. Atomic Composition Generation ####

test_that(
    "Incomplete composition groups are discarded together",
    {

        x = rep(

            seq(0.1, 0.9, length.out = 30),

            2

        )

        dat = data.frame(

            a = x,

            b = 1 - x

        )

        plan = .anon_create_public_composition_plan(

            data = dat,

            compositions = list(

                shares = c("a", "b")

            )

        )

        result = .anon_finalise_public_compositions(

            data = data.frame(

                income = seq_len(100),

                a = rep(0.4, 100)

            ),

            generation = list(

                status = "partially_generated",

                diagnostics = list(

                    engine_status = "partially_generated"

                )

            ),

            plan = plan,

            n = 100

        )

        expect_identical(

            names(result$data),

            "income"

        )

        expect_identical(

            result$generation$status,

            "partially_generated"

        )

        expect_identical(

            result$generation$diagnostics$
                composition_generation$
                    discarded_variables,

            "a"

        )

        expect_equal(

            result$generation$diagnostics$
                composition_generation$counts$generated,

            0

        )

    }
)


#### 10. Public Multivariate Generation Integration ####


###### 10.1. Informative Dependence Variables ####

test_that("Dependence assessment identifies informative variables", {

    original = data.frame(

        income = c(1.5, 2.5, 3.5, 4.5),

        height = c(150.5, 160.5, 170.5, 180.5),

        constant = rep(5, 4),

        missing = rep(NA_real_, 4)

    )

    synthetic = original

    variables = .anon_public_dependence_variables(

        original = original,

        synthetic = synthetic

    )

    expect_identical(

        variables,

        c("income", "height")

    )

})


###### 10.2. Unavailable Dependence Variables ####

test_that("Dependence assessment excludes unavailable variables", {

    original = data.frame(

        income = c(1.5, 2.5, 3.5),

        height = c(150.5, 160.5, 170.5)

    )

    synthetic = data.frame(

        income = c(2.5, 3.5, 4.5)

    )

    result = .anon_assess_public_dependence(

        original = original,

        synthetic = synthetic

    )

    expect_identical(

        result$status,

        "not_applicable"

    )

    expect_false(result$performed)

    expect_identical(

        result$unavailable,

        "height"

    )

    expect_equal(result$n_possible_pairs, 0)

})


###### 10.3. Independent Engine Diagnostics ####

test_that("Independent generation does not claim dependence modelling", {

    result = .anon_public_multivariate_engine_diagnostics(

        engine_result = list(

            status = "generated"

        ),

        method = "independent"

    )

    expect_false(result$multivariate_requested)

    expect_false(result$copula_fitted)

    expect_false(result$dependence_modelled)

    expect_false(result$conditional_nominal_performed)

    expect_false(result$fitted_models_retained)

    expect_true(result$local_only)

})


###### 10.4. Multivariate Engine Diagnostics ####

test_that("Multivariate diagnostics recognise fitted copula evidence", {

    result = .anon_public_multivariate_engine_diagnostics(

        engine_result = list(

            status = "generated",

            generation = list(

                copula_fitted = TRUE,

                dependence_modelled = TRUE

            )

        ),

        method = "copula"

    )

    expect_true(result$multivariate_requested)

    expect_true(result$copula_fitted)

    expect_true(result$dependence_modelled)

    expect_false(result$conditional_nominal_performed)

    expect_false(result$fitted_models_retained)

})


###### 10.5. Conditional Fallback Diagnostics ####

test_that("Conditional generation reports available fallback information", {

    result = .anon_public_multivariate_engine_diagnostics(

        engine_result = list(

            status = "generated",

            components = list(

                nominal = list(

                    n_conditional = c(90L, 80L),

                    n_fallback = c(10L, 20L)

                )

            )

        ),

        method = "conditional"

    )

    expect_true(result$conditional_nominal_performed)

    expect_true(result$dependence_modelled)

    expect_true(result$fallback_information_available)

    expect_equal(result$conditional_fallback, 30)

})


###### 10.6. Dependence Assessment ####

test_that("Public dependence assessment compares statistical associations", {

    set.seed(123)

    x = rnorm(300)

    original = data.frame(

        income = 50000 + 5000 * x,

        height = 170 + 5 * x + rnorm(300)

    )

    synthetic = original

    result = .anon_assess_public_dependence(

        original = original,

        synthetic = synthetic

    )

    expect_true(result$performed)

    expect_true(result$n_compared > 0L)

    expect_equal(result$n_variables, 2)

    expect_equal(result$n_possible_pairs, 1)

    expect_s3_class(

        result$comparison,

        "data.frame"

    )

    expect_false(result$original_records_retained)

    expect_false(result$fitted_models_retained)

    expect_false(result$preservation_guaranteed)

})


###### 10.7. Missing Synthetic Output ####

test_that("Dependence assessment handles unavailable synthetic output", {

    result = .anon_assess_public_dependence(

        original = data.frame(

            income = c(1.5, 2.5, 3.5),

            height = c(150.5, 160.5, 170.5)

        ),

        synthetic = NULL

    )

    expect_identical(

        result$status,

        "unavailable"

    )

    expect_false(result$performed)

    expect_null(result$comparison)

    expect_null(result$summary)

})


###### 10.8. Unknown Multivariate Modelling Evidence ####

test_that("An executed multivariate engine does not establish modelling by itself", {

    result = .anon_public_multivariate_engine_diagnostics(

        engine_result = list(

            status = "generated"

        ),

        method = "copula"

    )

    expect_true(result$multivariate_requested)

    expect_false(result$copula_fitted)

    expect_false(result$dependence_modelled)

    expect_false(result$fallback_information_available)

})


#### 11. Public Generation Reproducibility ####


###### 11.1. Explicit Seed Reproducibility ####

test_that("Explicit public generation seeds are reproducible", {

    set.seed(123)

    first = .anon_with_public_generation_rng(

        seed = 456,

        fun = function() {

            runif(100)

        }

    )

    set.seed(789)

    second = .anon_with_public_generation_rng(

        seed = 456,

        fun = function() {

            runif(100)

        }

    )

    expect_identical(first, second)

    expect_length(first, 100)

})


###### 11.2. Different Explicit Seeds ####

test_that("Different public generation seeds produce different draws", {

    first = .anon_with_public_generation_rng(

        seed = 123,

        fun = function() {

            runif(100)

        }

    )

    second = .anon_with_public_generation_rng(

        seed = 456,

        fun = function() {

            runif(100)

        }

    )

    expect_false(

        identical(first, second)

    )

})


###### 11.3. Caller Random State Preservation ####

test_that("Scoped public generation preserves the caller RNG state", {

    set.seed(123)

    original_seed = .Random.seed

    original_kind = RNGkind()

    result = .anon_with_public_generation_rng(

        seed = 456,

        fun = function() {

            runif(100)

        }

    )

    expect_length(result, 100)

    expect_identical(

        .Random.seed,

        original_seed

    )

    expect_identical(

        RNGkind(),

        original_kind

    )

})


###### 11.4. Random State Restoration Following Errors ####

test_that("Public generation restores the RNG state following errors", {

    set.seed(123)

    original_seed = .Random.seed

    original_kind = RNGkind()

    expect_error(

        .anon_with_public_generation_rng(

            seed = 456,

            fun = function() {

                runif(100)

                stop("Generation failed")

            }

        ),

        "Generation failed"

    )

    expect_identical(

        .Random.seed,

        original_seed

    )

    expect_identical(

        RNGkind(),

        original_kind

    )

})


###### 11.5. Initially Unavailable Random State ####

test_that("Explicit generation does not leave a newly created RNG state", {

    seed_exists = exists(

        ".Random.seed",

        envir = .GlobalEnv,

        inherits = FALSE

    )

    original_seed = if (seed_exists) {

        get(

            ".Random.seed",

            envir = .GlobalEnv,

            inherits = FALSE

        )

    } else {

        NULL

    }

    tryCatch(

        {

            if (seed_exists) {

                rm(

                    list = ".Random.seed",

                    envir = .GlobalEnv

                )

            }

            result = .anon_with_public_generation_rng(

                seed = 123,

                fun = function() {

                    runif(100)

                }

            )

            expect_length(result, 100)

            expect_false(

                exists(

                    ".Random.seed",

                    envir = .GlobalEnv,

                    inherits = FALSE

                )

            )

        },

        finally = {

            if (seed_exists) {

                assign(

                    ".Random.seed",

                    original_seed,

                    envir = .GlobalEnv

                )

            }

        }

    )

})


###### 11.6. Ambient Random Number Generation ####

test_that("Unspecified seeds use the ambient random number generator", {

    set.seed(123)

    original_seed = .Random.seed

    first = .anon_with_public_generation_rng(

        seed = NULL,

        fun = function() {

            runif(100)

        }

    )

    expect_false(

        identical(

            .Random.seed,

            original_seed

        )

    )

    set.seed(123)

    second = .anon_with_public_generation_rng(

        seed = NULL,

        fun = function() {

            runif(100)

        }

    )

    expect_identical(first, second)

})


###### 11.7. Derived Generation Seeds ####

test_that("Derived generation seeds are reproducible and distinct", {

    indices = c(-1L, 0L, 1L, 2L, 3L)

    seeds = vapply(

        indices,

        function(index) {

            .anon_public_distribution_seed(

                seed = 123,

                index = index

            )

        },

        integer(1)

    )

    expect_length(seeds, 5)

    expect_length(unique(seeds), 5)

    expect_true(all(seeds >= 0L))

    expect_true(

        all(seeds <= .Machine$integer.max)

    )

    expect_identical(

        seeds[3L],

        .anon_public_distribution_seed(

            seed = 123,

            index = 1L

        )

    )

    expect_null(

        .anon_public_distribution_seed(

            seed = NULL,

            index = 1L

        )

    )

})


###### 11.8. Seed Boundary Conditions ####

test_that("Derived seeds support the complete integer seed range", {

    minimum = .anon_public_distribution_seed(

        seed = 0L,

        index = 1L

    )

    maximum = .anon_public_distribution_seed(

        seed = .Machine$integer.max,

        index = 1L

    )

    expect_type(minimum, "integer")

    expect_type(maximum, "integer")

    expect_false(is.na(minimum))

    expect_false(is.na(maximum))

    expect_false(

        identical(minimum, maximum)

    )

    expect_true(minimum >= 0L)

    expect_true(maximum >= 0L)

})


###### 11.9. Explicit Reproducibility Metadata ####

test_that("Explicit seed metadata records reproducibility configuration", {

    result = .anon_public_reproducibility_metadata(

        seed = 123,

        rng_kind = RNGkind()

    )

    expect_true(result$available)

    expect_true(result$seed_specified)

    expect_equal(result$requested_seed, 123)

    expect_identical(result$mode, "explicit")

    expect_true(result$deterministic_seed)

    expect_true(result$caller_random_seed_restored)

    expect_true(result$caller_rng_kind_restored)

    expect_true(result$derived_seeds_available)

    expect_false(result$random_state_retained)

    expect_false(result$original_records_retained)

    expect_identical(result$rng_kind, RNGkind())

})


###### 11.10. Ambient Reproducibility Metadata ####

test_that("Ambient seed metadata does not claim explicit reproducibility", {

    result = .anon_public_reproducibility_metadata(

        seed = NULL,

        rng_kind = RNGkind()

    )

    expect_false(result$seed_specified)

    expect_null(result$requested_seed)

    expect_identical(result$mode, "ambient")

    expect_false(result$deterministic_seed)

    expect_false(result$caller_random_seed_restored)

    expect_false(result$caller_rng_kind_restored)

    expect_false(result$random_state_retained)

})


#### 12. Public Synthetic Dataset Assembly ####


###### 12.1. Integer Storage Preservation ####

test_that("Dataset assembly preserves lossless integer storage", {

    result = .anon_prepare_public_column(

        values = c(1, 2, 3),

        reference = c(4L, 5L, 6L),

        n = 3

    )

    expect_true(result$valid)

    expect_type(result$values, "integer")

    expect_identical(

        result$values,

        c(1L, 2L, 3L)

    )

})


###### 12.2. Invalid Integer Conversion ####

test_that("Dataset assembly prevents lossy integer conversion", {

    result = .anon_prepare_public_column(

        values = c(1.5, 2.5, 3.5),

        reference = c(1L, 2L, 3L),

        n = 3

    )

    expect_false(result$valid)

    expect_null(result$values)

    expect_identical(

        result$reason,

        "invalid_integer_conversion"

    )

})


###### 12.3. Continuous Integer Overrides ####

test_that("Continuous generation permits double storage", {

    result = .anon_prepare_public_column(

        values = c(1.5, 2.5, 3.5),

        reference = c(1L, 2L, 3L),

        n = 3,

        allow_double = TRUE

    )

    expect_true(result$valid)

    expect_type(result$values, "double")

    expect_equal(

        result$values,

        c(1.5, 2.5, 3.5)

    )

})


###### 12.4. Categorical Level Preservation ####

test_that("Dataset assembly preserves categorical levels", {

    reference = factor(

        c("A", "B", "C"),

        levels = c("A", "B", "C", "D")

    )

    values = factor(

        c("C", "A", "C")

    )

    result = .anon_prepare_public_column(

        values = values,

        reference = reference,

        n = 3

    )

    expect_true(result$valid)

    expect_true(is.factor(result$values))

    expect_identical(

        levels(result$values),

        levels(reference)

    )

    expect_identical(

        as.character(result$values),

        c("C", "A", "C")

    )

})


###### 12.5. Ordinal Level Preservation ####

test_that("Dataset assembly preserves ordinal level ordering", {

    reference = ordered(

        c("Low", "Medium", "High"),

        levels = c("Low", "Medium", "High")

    )

    result = .anon_prepare_public_column(

        values = c("High", "Low", "High"),

        reference = reference,

        n = 3

    )

    expect_true(result$valid)

    expect_true(is.ordered(result$values))

    expect_identical(

        levels(result$values),

        levels(reference)

    )

})


###### 12.6. Unexpected Categorical Levels ####

test_that("Dataset assembly rejects unexpected categorical levels", {

    result = .anon_prepare_public_column(

        values = c("A", "B", "Unknown"),

        reference = factor(c("A", "B", "C")),

        n = 3

    )

    expect_false(result$valid)

    expect_null(result$values)

    expect_identical(

        result$reason,

        "unexpected_categorical_levels"

    )

})


###### 12.7. Logical Storage Preservation ####

test_that("Dataset assembly preserves logical variables", {

    result = .anon_prepare_public_column(

        values = c(1, 0, NA),

        reference = c(TRUE, FALSE, TRUE),

        n = 3

    )

    expect_true(result$valid)

    expect_type(result$values, "logical")

    expect_identical(

        result$values,

        c(TRUE, FALSE, NA)

    )

})


###### 12.8. Date Class Preservation ####

test_that("Dataset assembly preserves date classes", {

    reference = as.Date(

        c("2020-01-01", "2020-01-02", "2020-01-03")

    )

    values = reference + 30

    result = .anon_prepare_public_column(

        values = values,

        reference = reference,

        n = 3

    )

    expect_true(result$valid)

    expect_s3_class(result$values, "Date")

    expect_equal(result$values, values)

})


###### 12.9. Datetime Class Preservation ####

test_that("Dataset assembly preserves datetime time zones", {

    reference = as.POSIXct(

        c(

            "2020-01-01 10:00:00",

            "2020-01-02 10:00:00"

        ),

        tz = "Europe/Berlin"

    )

    values = reference + 3600

    result = .anon_prepare_public_column(

        values = values,

        reference = reference,

        n = 2

    )

    expect_true(result$valid)

    expect_s3_class(result$values, "POSIXct")

    expect_identical(

        attr(result$values, "tzone"),

        "Europe/Berlin"

    )

    expect_equal(

        as.numeric(result$values),

        as.numeric(values)

    )

})


###### 12.10. Duration Unit Preservation ####

test_that("Dataset assembly preserves duration units", {

    reference = as.difftime(

        c(10, 20, 30),

        units = "mins"

    )

    values = as.difftime(

        c(3600, 7200, 10800),

        units = "secs"

    )

    result = .anon_prepare_public_column(

        values = values,

        reference = reference,

        n = 3

    )

    expect_true(result$valid)

    expect_s3_class(result$values, "difftime")

    expect_identical(

        attr(result$values, "units"),

        "mins"

    )

    expect_equal(

        as.numeric(result$values),

        c(60, 120, 180)

    )

})


###### 12.11. Complete Dataset Assembly ####

test_that("Public dataset assembly preserves column ordering", {

    original = data.frame(

        income = c(1000, 2000, 3000),

        children = c(0L, 1L, 2L),

        employed = c(TRUE, FALSE, TRUE)

    )

    synthetic = original[
        ,
        c("employed", "children", "income")
    ]

    result = .anon_assemble_public_output(

        data = synthetic,

        original = original,

        requested = names(original),

        n = 3

    )

    expect_s3_class(result$data, "data.frame")

    expect_identical(

        names(result$data),

        names(original)

    )

    expect_equal(result$data, original)

    expect_true(result$diagnostics$valid)

    expect_true(result$diagnostics$complete)

    expect_true(result$diagnostics$performed)

    expect_identical(

        result$diagnostics$status,

        "assembled"

    )

})


###### 12.12. Record-Level Attribute Removal ####

test_that("Dataset assembly removes record-level metadata", {

    original = data.frame(

        income = c(1000, 2000, 3000)

    )

    synthetic = data.frame(

        income = c(1500, 2500, 3500)

    )

    rownames(synthetic) = c(

        "record_1",

        "record_2",

        "record_3"

    )

    attr(synthetic, "source_indices") = c(8, 4, 2)

    attr(synthetic$income, "record_ids") = c(

        "A",

        "B",

        "C"

    )

    result = .anon_assemble_public_output(

        data = synthetic,

        original = original,

        requested = "income",

        n = 3

    )

    expect_identical(

        rownames(result$data),

        as.character(1:3)

    )

    expect_null(

        attr(result$data, "source_indices")

    )

    expect_null(

        attr(result$data$income, "record_ids")

    )

    expect_true(result$diagnostics$row_names_reset)

    expect_true(

        result$diagnostics$record_attributes_removed

    )

    expect_false(

        result$diagnostics$
            row_matching_information_retained

    )

})


###### 12.13. Partial Dataset Assembly ####

test_that("Dataset assembly preserves valid partial output", {

    original = data.frame(

        income = c(1000, 2000, 3000),

        children = c(0L, 1L, 2L)

    )

    result = .anon_assemble_public_output(

        data = original["income"],

        original = original,

        requested = names(original),

        n = 3

    )

    expect_true(result$diagnostics$valid)

    expect_false(result$diagnostics$complete)

    expect_identical(

        result$diagnostics$status,

        "partially_assembled"

    )

    expect_identical(

        result$diagnostics$omitted,

        "children"

    )

    expect_identical(

        names(result$data),

        "income"

    )

})


###### 12.14. Invalid Column Structures ####

test_that("Dataset assembly rejects unsupported list columns", {

    result = .anon_prepare_public_column(

        values = list(1, 2, 3),

        reference = c(1, 2, 3),

        n = 3

    )

    expect_false(result$valid)

    expect_null(result$values)

    expect_identical(

        result$reason,

        "unsupported_column_structure"

    )

})


###### 12.15. Invalid Dataset Assembly ####

test_that("Invalid generated columns prevent dataset assembly", {

    original = data.frame(

        income = c(1000, 2000, 3000),

        gender = factor(c("A", "B", "A"))

    )

    synthetic = data.frame(

        income = c(1500, 2500, 3500),

        gender = factor(c("A", "Unknown", "B"))

    )

    result = .anon_assemble_public_output(

        data = synthetic,

        original = original,

        requested = names(original),

        n = 3

    )

    expect_null(result$data)

    expect_false(result$diagnostics$valid)

    expect_false(result$diagnostics$complete)

    expect_true(result$diagnostics$output_discarded)

    expect_identical(

        result$diagnostics$status,

        "failed"

    )

    expect_identical(

        result$diagnostics$invalid,

        "gender"

    )

})


###### 12.16. Invalid Synthetic Sample Size ####

test_that("Dataset assembly rejects incorrect sample sizes", {

    original = data.frame(

        income = c(1000, 2000, 3000)

    )

    result = .anon_assemble_public_output(

        data = original,

        original = original,

        requested = "income",

        n = 100

    )

    expect_null(result$data)

    expect_false(result$diagnostics$valid)

    expect_true(result$diagnostics$output_discarded)

    expect_identical(

        result$diagnostics$status,

        "failed"

    )

})


###### 12.17. Unavailable Dataset Assembly ####

test_that("Dataset assembly handles unavailable generation output", {

    result = .anon_assemble_public_output(

        data = NULL,

        original = data.frame(income = 1:10),

        requested = "income",

        n = 100

    )

    expect_null(result$data)

    expect_false(result$diagnostics$performed)

    expect_false(result$diagnostics$valid)

    expect_false(result$diagnostics$output_discarded)

    expect_identical(

        result$diagnostics$status,

        "unavailable"

    )

})


#### 13. Public Generation Metadata Integration ####


###### 13.1. Metadata Variable Alignment ####

test_that("Generation metadata follows requested variable ordering", {

    table = data.frame(

        variable = c("height", "income"),

        type = c("continuous", "continuous"),

        stringsAsFactors = FALSE

    )

    result = .anon_public_metadata_values(

        table = table,

        variables = c("income", "height", "missing"),

        field = "type"

    )

    expect_identical(

        result,

        c("continuous", "continuous", NA_character_)

    )

})


###### 13.2. Unavailable Metadata Fields ####

test_that("Unavailable model metadata is not inferred", {

    result = .anon_public_metadata_values(

        table = NULL,

        variables = c("income", "height"),

        field = "actual_model"

    )

    expect_identical(

        result,

        rep(NA_character_, 2)

    )

})


###### 13.3. Reference and Actual Generation Models ####

test_that("Reference models are not reported as actual generation models", {

    generation = list(

        diagnostics = list(

            distribution_selection = list(

                variables = data.frame(

                    variable = c("income", "height"),

                    requested_model = c("auto", "normal"),

                    selected_model = c("gamma", "normal"),

                    actual_model = c(NA, "normal"),

                    fitted = c(TRUE, TRUE),

                    stringsAsFactors = FALSE

                )

            )

        )

    )

    result = .anon_public_variable_metadata(

        generation = generation,

        requested = c("income", "height"),

        returned = c("income", "height")

    )

    expect_identical(

        result$reference_model,

        c("gamma", "normal")

    )

    expect_identical(

        result$actual_model,

        c(NA_character_, "normal")

    )

    expect_identical(

        result$actual_model_known,

        c(FALSE, TRUE)

    )

})


###### 13.4. Omitted Model Metadata ####

test_that("Omitted variables cannot claim returned generation models", {

    generation = list(

        diagnostics = list(

            distribution_selection = list(

                variables = data.frame(

                    variable = c("income", "height"),

                    actual_model = c("normal", "normal"),

                    stringsAsFactors = FALSE

                )

            )

        )

    )

    result = .anon_public_variable_metadata(

        generation = generation,

        requested = c("income", "height"),

        returned = "income"

    )

    expect_identical(

        result$returned,

        c(TRUE, FALSE)

    )

    expect_identical(

        result$actual_model,

        c("normal", NA_character_)

    )

    expect_identical(

        result$status,

        c("returned", "not_returned")

    )

})


###### 13.5. Component Execution Status ####

test_that("Component metadata distinguishes generation outcomes", {

    expect_identical(

        .anon_public_component_status(

            requested = character(0),

            returned = character(0),

            generation_status = "generated"

        ),

        "not_requested"

    )

    expect_identical(

        .anon_public_component_status(

            requested = c("income", "height"),

            returned = "income",

            generation_status = "partially_generated"

        ),

        "partially_generated"

    )

    expect_identical(

        .anon_public_component_status(

            requested = "income",

            returned = character(0),

            generation_status = "failed"

        ),

        "failed"

    )

    expect_identical(

        .anon_public_component_status(

            requested = "income",

            returned = "income",

            generation_status = "generated"

        ),

        "generated"

    )

})


###### 13.6. Final Return Indicators ####

test_that("Final return indicators preserve attempted generation information", {

    table = data.frame(

        variable = c("income", "height"),

        status = c("generated", "generated")

    )

    result = .anon_public_return_indicators(

        table = table,

        returned = "income"

    )

    expect_identical(

        result$status,

        c("generated", "generated")

    )

    expect_identical(

        result$returned,

        c(TRUE, FALSE)

    )

    expect_identical(

        result$return_status,

        c("returned", "not_returned")

    )

})


###### 13.7. Returned Composition Groups ####

test_that("Composition metadata requires all group components to be returned", {

    compositions = list(

        expenditure = c("housing", "food"),

        income = c("wages", "benefits")

    )

    diagnostics = list(

        summary = data.frame(

            group = c("expenditure", "income"),

            generated = c(TRUE, TRUE)

        )

    )

    result = .anon_public_returned_compositions(

        compositions = compositions,

        diagnostics = diagnostics,

        returned = c("housing", "food", "wages")

    )

    expect_identical(

        result,

        "expenditure"

    )

})


###### 13.8. Complete Generation Metadata ####

test_that("Completion metadata reflects the returned synthetic dataset", {

    data = data.frame(

        income = c(1000, 2000, 3000),

        height = c(160, 170, 180)

    )

    generation = list(

        status = "generated",

        requested_method = "independent",

        diagnostics = list(

            execution = list(

                attempted_method = "independent",

                executed_method = "independent"

            )

        )

    )

    result = .anon_public_completion_metadata(

        generation = generation,

        data = data,

        requested = names(data),

        n = 3,

        structure = "auto"

    )

    expect_true(result$performed)

    expect_true(result$complete)

    expect_true(result$output_returned)

    expect_equal(result$n_requested, 3)

    expect_equal(result$n_returned, 3)

    expect_equal(result$p_requested, 2)

    expect_equal(result$p_returned, 2)

    expect_equal(result$variable_coverage, 1)

    expect_true(result$sample_size_satisfied)

    expect_true(result$column_order_satisfied)

    expect_identical(

        result$dependence_components,

        "independent_marginals"

    )

    expect_false(

        result$dependence_preservation_guaranteed

    )

})


###### 13.9. Partial Generation Metadata ####

test_that("Partial generation metadata records incomplete variable coverage", {

    generation = list(

        status = "partially_generated",

        requested_method = "independent",

        diagnostics = list(

            execution = list(

                attempted_method = "independent",

                executed_method = "independent"

            )

        )

    )

    result = .anon_public_completion_metadata(

        generation = generation,

        data = data.frame(income = 1:10),

        requested = c("income", "height"),

        n = 10,

        structure = "auto"

    )

    expect_true(result$performed)

    expect_false(result$complete)

    expect_equal(result$variable_coverage, 0.5)

    expect_identical(result$omitted, "height")

    expect_equal(result$p_returned, 1)

    expect_true(result$sample_size_satisfied)

})


###### 13.10. Failed Generation Metadata ####

test_that("Failed generation does not claim returned observations", {

    generation = list(

        status = "failed",

        requested_method = "copula",

        diagnostics = list(

            execution = list(

                attempted_method = "copula",

                executed_method = NULL

            )

        )

    )

    result = .anon_public_completion_metadata(

        generation = generation,

        data = NULL,

        requested = c("income", "height"),

        n = 100,

        structure = "auto"

    )

    expect_identical(result$status, "failed")

    expect_false(result$performed)

    expect_false(result$complete)

    expect_false(result$output_returned)

    expect_equal(result$n_returned, 0)

    expect_equal(result$p_returned, 0)

    expect_equal(result$variable_coverage, 0)

    expect_null(result$executed_method)

    expect_length(result$dependence_components, 0)

    expect_false(result$original_records_retained)

    expect_false(result$fitted_models_retained)

})


#### 14. Public Selective Generation Integration ####


###### 14.1. Selective Generation Metadata ####

test_that("Selective metadata distinguishes generated and preserved variables", {

    data = data.frame(

        income = 1:10,

        country = factor(

            rep(c("A", "B"), 5)

        ),

        id = 1:10

    )

    selection = .anon_resolve_selection(

        data = data,

        preserve = "country",

        exclude = "id"

    )

    result = .anon_public_selection_metadata(

        selection = selection,

        synthetic = "income",

        preserved = "country",

        returned = c("income", "country"),

        n_requested = 10,

        n_returned = 10,

        status = "generated"

    )

    expect_true(result$complete)

    expect_true(result$partially_synthetic_output)

    expect_false(result$fully_synthetic_output)

    expect_true(result$original_values_retained)

    expect_true(result$preservation_explicit)

    expect_true(result$excluded_protection_satisfied)

    expect_equal(result$p_synthetic, 1)

    expect_equal(result$p_preserved, 1)

    expect_equal(result$p_returned, 2)

    expect_identical(

        result$variables$actual_action,

        c("synthetic", "preserved", "excluded")

    )

})


###### 14.2. Exclusion Protection Metadata ####

test_that("Selective metadata detects unexpected excluded output", {

    data = data.frame(

        income = 1:10,

        id = 1:10

    )

    selection = .anon_resolve_selection(

        data = data,

        exclude = "id"

    )

    result = .anon_public_selection_metadata(

        selection = selection,

        synthetic = "income",

        preserved = character(0),

        returned = c("income", "id"),

        n_requested = 10,

        n_returned = 10,

        status = "generated"

    )

    expect_false(result$complete)

    expect_false(

        result$excluded_protection_satisfied

    )

})


###### 14.3. Preserved Variable Preparation ####

test_that("Preserved variables originate from consistently selected rows", {

    data = data.frame(

        country = factor(

            rep(c("A", "B", "C"), 10)

        ),

        year = rep(

            2020:2022,

            10

        )

    )

    set.seed(123)

    result = .anon_prepare_public_preserved_data(

        original = data,

        variables = c("country", "year"),

        n = 20

    )

    expect_identical(

        names(result),

        c("country", "year")

    )

    expect_length(result$country, 20)

    expect_length(result$year, 20)

    expect_true(

        all(

            as.integer(result$country) + 2019L ==

                result$year

        )

    )

    expect_identical(

        levels(result$country),

        levels(data$country)

    )

})


###### 14.4. Unavailable Selective Synthetic Output ####

test_that("Unavailable generation does not return preserved-only datasets", {

    original = data.frame(

        id = 1:10,

        country = factor(

            rep(c("A", "B"), 5)

        )

    )

    selection = .anon_resolve_selection(

        data = original,

        preserve = "country"

    )

    result = .anon_integrate_public_selection(

        result = list(

            data = NULL,

            generation = list(

                status = "not_generated",

                diagnostics = list()

            )

        ),

        original = original,

        selection = selection,

        n = 10

    )

    diagnostics = result$generation$diagnostics$
        selection_integration

    expect_null(result$data)

    expect_false(diagnostics$complete)

    expect_false(diagnostics$original_values_retained)

    expect_length(diagnostics$preserved, 0)

    expect_equal(diagnostics$p_returned, 0)

})


#### 15. Public Preserved Variable Alignment ####


###### 15.1. Original Row Index Validation ####

test_that("Preserved alignment validates original row indices", {

    expect_true(

        .anon_public_alignment_indices_valid(

            indices = c(3L, 1L, 5L),

            n_original = 10,

            n = 3

        )

    )

    expect_false(

        .anon_public_alignment_indices_valid(

            indices = c(1L, 1L, 2L),

            n_original = 10,

            n = 3

        )

    )

    expect_false(

        .anon_public_alignment_indices_valid(

            indices = c(1L, 2L, 11L),

            n_original = 10,

            n = 3

        )

    )

    expect_false(

        .anon_public_alignment_indices_valid(

            indices = c(0L, 1L, 2L),

            n_original = 10,

            n = 3

        )

    )

    expect_false(

        .anon_public_alignment_indices_valid(

            indices = c(1L, NA_integer_, 3L),

            n_original = 10,

            n = 3

        )

    )

    expect_false(

        .anon_public_alignment_indices_valid(

            indices = c(1.5, 2, 3),

            n_original = 10,

            n = 3

        )

    )

})


###### 15.2. Preserved Observation Sampling ####

test_that("Preserved sampling selects unique original observations", {

    indices = .anon_public_preservation_sample(

        n_original = 300,

        n = 100,

        seed = 123

    )

    expect_length(indices, 100)

    expect_length(unique(indices), 100)

    expect_true(all(indices >= 1L))

    expect_true(all(indices <= 300L))

    expect_error(

        .anon_public_preservation_sample(

            n_original = 100,

            n = 101,

            seed = 123

        ),

        "ANON-G013"

    )

})


###### 15.3. Complete Original Observation Sampling ####

test_that("Full sample preservation selects every original row exactly once", {

    indices = .anon_public_preservation_sample(

        n_original = 100,

        n = 100,

        seed = 123

    )

    expect_identical(

        sort(indices),

        seq_len(100)

    )

    expect_length(unique(indices), 100)

})


###### 15.4. Preserved Sampling Reproducibility ####

test_that("Preserved sampling uses a reproducible dedicated random stream", {

    set.seed(456)

    original_seed = .Random.seed

    first = .anon_public_preservation_sample(

        n_original = 300,

        n = 100,

        seed = 123

    )

    second = .anon_public_preservation_sample(

        n_original = 300,

        n = 100,

        seed = 123

    )

    third = .anon_public_preservation_sample(

        n_original = 300,

        n = 100,

        seed = 456

    )

    expect_identical(first, second)

    expect_false(identical(first, third))

    expect_identical(

        .Random.seed,

        original_seed

    )

})


###### 15.5. Preserved Numerical Value Verification ####

test_that("Preserved value verification detects numerical changes", {

    expect_true(

        .anon_public_preserved_column_equal(

            original = c(1.5, 2.5, NA_real_),

            preserved = c(1.5, 2.5, NA_real_)

        )

    )

    expect_false(

        .anon_public_preserved_column_equal(

            original = c(1.5, 2.5, NA_real_),

            preserved = c(1.5, 2.6, NA_real_)

        )

    )

    expect_false(

        .anon_public_preserved_column_equal(

            original = c(1.5, 2.5, NA_real_),

            preserved = c(NA_real_, 2.5, 1.5)

        )

    )

})


###### 15.6. Preserved Categorical Value Verification ####

test_that("Preserved categorical verification checks levels and values", {

    original = ordered(

        c("Low", "High", NA),

        levels = c("Low", "Medium", "High")

    )

    changed = ordered(

        c("Low", "High", NA),

        levels = c("High", "Medium", "Low")

    )

    expect_true(

        .anon_public_preserved_column_equal(

            original = original,

            preserved = original

        )

    )

    expect_false(

        .anon_public_preserved_column_equal(

            original = original,

            preserved = changed

        )

    )

})


###### 15.7. Consistent Preserved Row Alignment ####

test_that("Preserved variables use a shared original row selection", {

    data = data.frame(

        country = factor(

            rep(c("A", "B", "C"), 10)

        ),

        year = rep(

            2020:2022,

            10

        )

    )

    indices = c(5L, 10L, 20L, 25L)

    result =

        .anon_prepare_public_preservation_alignment(

            original = data,

            variables = names(data),

            n = 4,

            indices = indices

        )

    expect_identical(

        result$data$country,

        data$country[indices]

    )

    expect_identical(

        result$data$year,

        data$year[indices]

    )

    expect_true(

        result$diagnostics$alignment_verified

    )

    expect_true(

        result$diagnostics$values_verified

    )

    expect_equal(

        result$diagnostics$n_unique_source_rows,

        4

    )

    expect_false(

        result$diagnostics$source_row_indices_retained

    )

    expect_null(result$indices)

})


###### 15.8. Invalid Preserved Row Alignment ####

test_that("Preserved alignment rejects repeated original row indices", {

    data = data.frame(

        income = c(1000, 2000, 3000)

    )

    expect_error(

        .anon_prepare_public_preservation_alignment(

            original = data,

            variables = "income",

            n = 3,

            indices = c(1L, 1L, 2L)

        ),

        "ANON-G013"

    )

})


###### 15.9. Preserved Missingness Verification ####

test_that("Preserved variable alignment retains original missing values", {

    data = data.frame(

        country = factor(

            c("A", NA, "B", "A")

        ),

        year = c(

            2020L,

            NA_integer_,

            2021L,

            2022L

        )

    )

    indices = c(2L, 4L, 1L)

    result =

        .anon_prepare_public_preservation_alignment(

            original = data,

            variables = names(data),

            n = 3,

            indices = indices

        )

    expect_identical(

        result$data$country,

        data$country[indices]

    )

    expect_identical(

        result$data$year,

        data$year[indices]

    )

    expect_true(

        result$diagnostics$missingness_verified

    )

    expect_true(

        all(

            result$diagnostics$
                columns$missingness_verified

        )

    )

})


###### 15.10. Preserved Temporal Values ####

test_that("Preserved variable alignment retains temporal values and units", {

    data = data.frame(

        interview_date = as.Date(

            "2020-01-01"

        ) + 0:4,

        interview_time = as.POSIXct(

            "2020-01-01 10:00:00",

            tz = "Europe/Berlin"

        ) + (0:4) * 3600,

        duration = as.difftime(

            1:5,

            units = "mins"

        )

    )

    indices = c(5L, 2L, 1L)

    result =

        .anon_prepare_public_preservation_alignment(

            original = data,

            variables = names(data),

            n = 3,

            indices = indices

        )

    expect_equal(

        result$data$interview_date,

        data$interview_date[indices]

    )

    expect_equal(

        result$data$interview_time,

        data$interview_time[indices]

    )

    expect_equal(

        result$data$duration,

        data$duration[indices]

    )

    expect_identical(

        attr(result$data$interview_time, "tzone"),

        "Europe/Berlin"

    )

    expect_identical(

        attr(result$data$duration, "units"),

        "mins"

    )

    expect_true(result$diagnostics$values_verified)

})


#### 16. Public Conditional Generation with Preserved Variables ####


###### 16.1. Numerical Preserved Predictor Preparation ####

test_that("Numerical preserved predictors use original Gaussian score mappings", {

    original = data.frame(

        income = seq(

            1000.5,

            5000.5,

            length.out = 100

        )

    )

    preserved = list(

        income = original$income[
            c(10, 30, 50, 70, 90)
        ]

    )

    result = .anon_prepare_public_conditional_predictors(

        original = original,

        preserved = preserved

    )

    expect_identical(

        result$eligible,

        "income"

    )

    expect_equal(nrow(result$source), 100)

    expect_equal(nrow(result$preserved), 5)

    expect_equal(ncol(result$source), 1)

    expect_equal(

        result$preserved[, 1],

        result$source[
            c(10, 30, 50, 70, 90),
            1
        ]

    )

})


###### 16.2. Categorical Preserved Predictor Preparation ####

test_that("Categorical preserved predictors are encoded consistently", {

    original = data.frame(

        country = factor(

            rep(c("A", "B", "C"), 40)

        )

    )

    indices = c(1L, 3L, 5L, 7L)

    result = .anon_prepare_public_conditional_predictors(

        original = original,

        preserved = list(

            country = original$country[indices]

        )

    )

    expect_identical(

        result$eligible,

        "country"

    )

    expect_equal(ncol(result$source), 2)

    expect_equal(

        result$preserved,

        result$source[
            indices,
            ,
            drop = FALSE
        ]

    )

})


###### 16.3. Protected Predictor Exclusion ####

test_that("Protected identifiers are excluded from conditional predictors", {

    original = data.frame(

        id = seq_len(100)

    )

    result = .anon_prepare_public_conditional_predictors(

        original = original,

        preserved = list(

            id = original$id[1:50]

        )

    )

    expect_length(result$eligible, 0)

    expect_equal(ncol(result$source), 0)

    expect_false(result$variables$eligible)

})


###### 16.4. Joint Conditional Latent Score Generation ####

test_that("Joint conditional scores retain numerical predictor relationships", {

    set.seed(123)

    latent = rnorm(300)

    original = data.frame(

        height = 170 + 5 * latent,

        income = 50000 + 5000 * latent +
            rnorm(300, sd = 500),

        expenditure = 10000 + 1000 * latent +
            rnorm(300, sd = 100)

    )

    predictors = .anon_prepare_public_conditional_predictors(

        original = original,

        preserved = list(

            height = original$height[1:200]

        )

    )

    result = .anon_generate_public_conditional_scores(

        original = original,

        targets = c("income", "expenditure"),

        predictors = predictors,

        seed = 123

    )

    expect_identical(

        result$status,

        "generated"

    )

    expect_equal(nrow(result$scores), 200)

    expect_equal(ncol(result$scores), 2)

    expect_equal(result$n_conditioned, 200)

    expect_true(

        cor(

            result$scores[, "income"],

            predictors$preserved[, 1]

        ) > 0.7

    )

    expect_true(

        cor(

            result$scores[, "expenditure"],

            predictors$preserved[, 1]

        ) > 0.7

    )

})


###### 16.5. Conditional Synthetic Marginal Inversion ####

test_that("Conditional marginal inversion preserves numerical support", {

    synthetic = c(

        10L,

        20L,

        30L,

        40L,

        50L

    )

    result = .anon_public_conditional_marginal(

        synthetic = synthetic,

        scores = c(-1, 0, 1),

        rows = c(TRUE, FALSE, TRUE, FALSE, TRUE)

    )

    expect_type(result, "integer")

    expect_length(result, 5)

    expect_true(

        all(result %in% synthetic)

    )

    expect_identical(

        result[c(2L, 4L)],

        synthetic[c(2L, 4L)]

    )

})


###### 16.6. Conditional Ordinal Marginal Inversion ####

test_that("Conditional marginal inversion preserves ordinal levels", {

    synthetic = ordered(

        c("Low", "Medium", "High", "Medium"),

        levels = c("Low", "Medium", "High")

    )

    result = .anon_public_conditional_marginal(

        synthetic = synthetic,

        scores = c(1, -1),

        rows = c(TRUE, FALSE, TRUE, FALSE)

    )

    expect_true(is.ordered(result))

    expect_identical(

        levels(result),

        levels(synthetic)

    )

    expect_length(result, 4)

})


#### 17. Public Variable Transformations ####


###### 17.1. Transformation Specification Validation ####

test_that("Public transformation specifications are validated", {

    specification = .anon_public_transformation_spec(

        list(

            method = "generalise",

            arguments = list(width = 5)

        )

    )

    expect_identical(

        specification$method,

        "generalise"

    )

    expect_equal(

        specification$arguments$width,

        5

    )

    expect_equal(

        specification$arguments$origin,

        0

    )

    expect_error(

        .anon_public_transformation_spec(

            list(

                method = "generalise",

                arguments = list(width = 0)

            )

        ),

        "ANON-G013"

    )

    expect_error(

        .anon_public_transformation_spec(

            list(

                method = "clip",

                arguments = list(
                    lower = 10,
                    upper = 5
                )

            )

        ),

        "ANON-G013"

    )

    expect_error(

        .anon_public_transformation_spec(

            list(

                method = "round",

                arguments = list(digits = 1.5)

            )

        ),

        "ANON-G013"

    )

    expect_error(

        .anon_public_transformation_spec(

            list(

                method = "unsupported",

                arguments = list()

            )

        ),

        "ANON-G013"

    )

    expect_error(

        .anon_public_transformation_spec(

            list(

                method = "round",

                arguments = list(unknown = TRUE)

            )

        ),

        "ANON-G013"

    )

})


###### 17.2. Numeric Generalisation ####

test_that("Generalisation preserves numeric classes and missingness", {

    values = c(-3L, 2L, 7L, NA_integer_)

    specification = .anon_public_transformation_spec(

        list(

            method = "generalise",

            arguments = list(width = 5)

        )

    )

    transformed = .anon_execute_public_transformation(

        values = values,

        reference = values,

        specification = specification,

        n = length(values)

    )

    expect_identical(

        transformed,

        c(-5L, 0L, 5L, NA_integer_)

    )

    expect_identical(

        class(transformed),

        class(values)

    )

    expect_identical(

        is.na(transformed),

        is.na(values)

    )

})


###### 17.3. Numerical Precision Reduction ####

test_that("Rounding reduces numerical precision", {

    values = c(1.234, 2.567, NA_real_)

    specification = .anon_public_transformation_spec(

        list(

            method = "round",

            arguments = list(digits = 1)

        )

    )

    transformed = .anon_execute_public_transformation(

        values = values,

        reference = values,

        specification = specification,

        n = length(values)

    )

    expect_equal(

        transformed,

        c(1.2, 2.6, NA_real_)

    )

    expect_type(

        transformed,

        "double"

    )

})


###### 17.4. Numerical Clipping ####

test_that("Clipping respects the requested numerical bounds", {

    values = c(1, 5, 10, NA_real_)

    specification = .anon_public_transformation_spec(

        list(

            method = "clip",

            arguments = list(
                lower = 3,
                upper = 8
            )

        )

    )

    transformed = .anon_execute_public_transformation(

        values = values,

        reference = values,

        specification = specification,

        n = length(values)

    )

    expect_equal(

        transformed,

        c(3, 5, 8, NA_real_)

    )

    expect_identical(

        is.na(transformed),

        is.na(values)

    )

})


###### 17.5. Categorical and Text Redaction ####

test_that("Redaction removes original categorical levels", {

    values = ordered(

        c("low", "high", NA),

        levels = c("low", "medium", "high")

    )

    specification = .anon_public_transformation_spec(

        list(

            method = "redact",

            arguments = list()

        )

    )

    transformed = .anon_execute_public_transformation(

        values = values,

        reference = values,

        specification = specification,

        n = length(values)

    )

    expect_true(

        is.ordered(transformed)

    )

    expect_identical(

        levels(transformed),

        "[REDACTED]"

    )

    expect_identical(

        as.character(transformed),

        c("[REDACTED]", "[REDACTED]", NA_character_)

    )

    expect_false(

        any(levels(values) %in% levels(transformed))

    )

    expect_identical(

        is.na(transformed),

        is.na(values)

    )

})


###### 17.6. Temporal Generalisation ####

test_that("Temporal generalisation preserves Date classes", {

    values = as.Date(

        c(
            "2025-01-03",
            "2025-01-10",
            NA
        )

    )

    specification = .anon_public_transformation_spec(

        list(

            method = "generalise",

            arguments = list(width = 7)

        )

    )

    transformed = .anon_execute_public_transformation(

        values = values,

        reference = values,

        specification = specification,

        n = length(values)

    )

    expect_s3_class(

        transformed,

        "Date"

    )

    expect_identical(

        is.na(transformed),

        is.na(values)

    )

    expect_true(

        all(as.numeric(transformed[!is.na(transformed)]) %% 7 == 0)

    )

})


###### 17.7. Invalid Transformation Structures ####

test_that("Transformations cannot silently alter variable structures", {

    specification = .anon_public_transformation_spec(

        list(

            method = "generalise",

            arguments = list(width = 2.5)

        )

    )

    expect_error(

        .anon_execute_public_transformation(

            values = c(3L, 8L),

            reference = c(3L, 8L),

            specification = specification,

            n = 2

        ),

        "ANON-G013"

    )

    expect_error(

        .anon_execute_public_transformation(

            values = c(3, 8),

            reference = c(3, 8),

            specification = specification,

            n = 10

        ),

        "ANON-G013"

    )

    expect_error(

        .anon_validate_public_transformation_type(

            values = factor(c("A", "B")),

            specification = specification

        ),

        "ANON-G013"

    )

})


###### 17.8. Unavailable Transformation Metadata ####

test_that("Unavailable transformations do not claim completed execution", {

    diagnostics = .anon_public_transformation_metadata(

        variables = c("income", "gender"),

        n_original = 300,

        n_requested = 100,

        status = "unavailable"

    )

    expect_identical(

        diagnostics$status,

        "unavailable"

    )

    expect_false(diagnostics$performed)

    expect_false(diagnostics$complete)

    expect_length(diagnostics$transformed, 0)

    expect_identical(

        diagnostics$omitted,

        c("income", "gender")

    )

    expect_false(

        diagnostics$original_derived_values_retained

    )

    expect_false(

        diagnostics$transformation_privacy_verified

    )

    expect_false(

        diagnostics$source_indices_retained

    )

})


#### 18. Public Identifier and Text Protection ####


###### 18.1. Replacement Method Validation ####

test_that("Public replacement methods are recognised", {

    expect_true(

        .anon_public_replacement_method("synthetic_id")

    )

    expect_true(

        .anon_public_replacement_method("text_placeholder")

    )

    expect_false(

        .anon_public_replacement_method("generalise")

    )

    expect_false(

        .anon_public_replacement_method("redact")

    )

    expect_false(

        .anon_public_replacement_method(NULL)

    )

    expect_false(

        .anon_public_replacement_method(NA_character_)

    )

    expect_error(

        .anon_public_transformation_spec(

            list(

                method = "synthetic_id",

                arguments = list(prefix = "private")

            )

        ),

        "ANON-G013"

    )

    expect_error(

        .anon_public_transformation_spec(

            list(

                method = "text_placeholder",

                arguments = list(replacement = "private")

            )

        ),

        "ANON-G013"

    )

})


###### 18.2. Synthetic Identifier Uniqueness ####

test_that("Synthetic identifiers are unique and complete", {

    identifiers =

        .anon_generate_public_synthetic_identifiers(

            reference = 1:50,

            n = 100

        )

    expect_type(

        identifiers,

        "character"

    )

    expect_length(

        identifiers,

        100

    )

    expect_equal(

        anyDuplicated(identifiers),

        0

    )

    expect_false(

        anyNA(identifiers)

    )

    expect_false(

        any(identifiers %in% as.character(1:50))

    )

})


###### 18.3. Original Identifier Collision Protection ####

test_that("Synthetic identifiers cannot reproduce original identifiers", {

    original = c(

        "SYN-1",

        "SYN-2",

        "SYN-3",

        NA_character_

    )

    identifiers =

        .anon_generate_public_synthetic_identifiers(

            reference = original,

            n = 100

        )

    expect_length(

        identifiers,

        100

    )

    expect_false(

        any(identifiers %in% original)

    )

    expect_equal(

        anyDuplicated(identifiers),

        0

    )

})


###### 18.4. Original Factor Level Protection ####

test_that("Identifier generation avoids original factor levels", {

    original = factor(

        c("SYN-1", "SYN-2"),

        levels = c(
            "SYN-1",
            "SYN-2",
            "SYN-3"
        )

    )

    identifiers =

        .anon_generate_public_synthetic_identifiers(

            reference = original,

            n = 20

        )

    expect_false(

        any(identifiers %in% levels(original))

    )

    expect_length(

        identifiers,

        20

    )

})


###### 18.5. Text Placeholder Protection ####

test_that("Text replacement does not reproduce original text", {

    original = c(

        "Confidential information",

        "Private observation",

        NA_character_

    )

    values = .anon_generate_public_text_placeholders(

        reference = original,

        n = 100

    )

    expect_identical(

        values,

        rep("[TEXT REDACTED]", 100)

    )

    expect_false(

        any(values %in% original)

    )

    expect_false(

        anyNA(values)

    )

})


###### 18.6. Text Placeholder Collision Protection ####

test_that("Text placeholders avoid collisions with original labels", {

    original = c(

        "[TEXT REDACTED]",

        "[TEXT REDACTED]-1",

        "Private information"

    )

    values = .anon_generate_public_text_placeholders(

        reference = original,

        n = 100

    )

    expect_length(

        values,

        100

    )

    expect_length(

        unique(values),

        1

    )

    expect_false(

        any(values %in% original)

    )

})


###### 18.7. Replacement Sample Size Independence ####

test_that("Replacement generation does not depend on original sample size", {

    specification = .anon_public_transformation_spec(

        list(

            method = "synthetic_id",

            arguments = list()

        )

    )

    values = .anon_execute_public_replacement(

        reference = c(1L, 2L, 3L),

        specification = specification,

        n = 200

    )

    expect_length(

        values,

        200

    )

    expect_equal(

        anyDuplicated(values),

        0

    )

    expect_false(

        anyNA(values)

    )

})


###### 18.8. Invalid Replacement Requests ####

test_that("Invalid replacement requests are rejected", {

    specification = .anon_public_transformation_spec(

        list(

            method = "synthetic_id",

            arguments = list()

        )

    )

    expect_error(

        .anon_execute_public_replacement(

            reference = 1:10,

            specification = specification,

            n = 0

        ),

        "ANON-G013"

    )

    expect_error(

        .anon_execute_public_replacement(

            reference = 1:10,

            specification = specification,

            n = 10.5

        ),

        "ANON-G013"

    )

    expect_error(

        .anon_execute_public_replacement(

            reference = as.Date("2026-01-01"),

            specification = specification,

            n = 10

        ),

        "ANON-G013"

    )

})


###### 18.9. Replacement Metadata Initialization ####

test_that("Replacement metadata does not claim unperformed protection", {

    diagnostics = .anon_public_transformation_metadata(

        variables = c("id", "notes"),

        n_original = 100,

        n_requested = 200,

        status = "unavailable",

        specifications = list(

            id = list(method = "synthetic_id"),

            notes = list(method = "text_placeholder")

        )

    )

    expect_identical(

        diagnostics$replacement_requested,

        c("id", "notes")

    )

    expect_false(

        diagnostics$replacement_performed

    )

    expect_false(

        diagnostics$replacement_complete

    )

    expect_false(

        diagnostics$replacement_collision_checked

    )

    expect_false(

        diagnostics$replacement_privacy_verified

    )

    expect_true(

        is.na(diagnostics$original_replacement_values_reproduced)

    )

    expect_equal(

        diagnostics$p_replaced,

        0

    )

})


#### 19. Public Missingness Generation ####


###### 19.1. Missingness Configuration Validation ####

test_that("Public missingness methods are validated", {

    for (
        method in c(
            "independent",
            "joint",
            "conditional",
            "none"
        )
    ) {

        configuration = .anon_validate_public_missingness(

            method = method

        )

        expect_identical(

            configuration$method,

            method

        )

    }

    expect_error(

        .anon_validate_public_missingness(

            method = "unsupported"

        ),

        "ANON-G013"

    )

    expect_error(

        .anon_validate_public_missingness(

            method = "independent",

            predictors = list(

                income = "age"

            )

        ),

        "ANON-G013"

    )

    expect_error(

        .anon_validate_public_missingness(

            method = "conditional",

            predictors = list(

                income = "income"

            )

        ),

        "ANON-G013"

    )

})


###### 19.2. Missingness Output Structure ####

test_that("Missingness generation preserves observed values", {

    before = data.frame(

        age = c(20L, 30L, 40L),

        income = c(1000, 2000, 3000)

    )

    after = before

    after$income[2] = NA_real_

    expect_true(

        .anon_validate_public_missingness_output(

            before = before,

            after = after

        )

    )

    after$age[1] = 99L

    expect_false(

        .anon_validate_public_missingness_output(

            before = before,

            after = after

        )

    )

})


###### 19.3. Missingness Class Protection ####

test_that("Missingness generation cannot alter variable classes", {

    before = data.frame(

        age = c(20L, 30L, 40L)

    )

    after = before

    after$age = as.double(after$age)

    expect_false(

        .anon_validate_public_missingness_output(

            before = before,

            after = after

        )

    )

})


###### 19.4. Missingness Composition Protection ####

test_that("Compositional missingness must remain synchronized", {

    before = data.frame(

        first = c(0.3, 0.4),

        second = c(0.7, 0.6)

    )

    after = before

    after$first[1] = NA_real_

    groups = list(

        shares = c(
            "first",
            "second"
        )

    )

    expect_false(

        .anon_validate_public_missingness_output(

            before = before,

            after = after,

            groups = groups

        )

    )

    after$second[1] = NA_real_

    expect_true(

        .anon_validate_public_missingness_output(

            before = before,

            after = after,

            groups = groups

        )

    )

})


###### 19.5. Missingness Diagnostics ####

test_that("Missingness diagnostics record generated missing observations", {

    original = data.frame(

        income = c(1, 2, NA_real_, NA_real_)

    )

    before = data.frame(

        income = c(1, 2, 3, 4)

    )

    after = before

    after$income[1:2] = NA_real_

    diagnostics = .anon_public_missingness_variables(

        original = original,

        before = before,

        after = after

    )

    expect_equal(

        diagnostics$original_missing_rate,

        0.5

    )

    expect_equal(

        diagnostics$after_missing_rate,

        0.5

    )

    expect_equal(

        diagnostics$missingness_added,

        2

    )

})


#### 20. Public Structural Constraint Integration ####


###### 20.1. Constraint Repair Protection ####

test_that("Constraint repair cannot modify preserved variables", {

    before = data.frame(

        income = c(1000, 2000, 3000),

        age = c(20L, 30L, 40L)

    )

    after = before

    after$income[1] = 1500

    expect_true(

        .anon_validate_public_constraint_repair(

            before = before,

            after = after,

            synthetic = "income"

        )

    )

    after$age[1] = 99L

    expect_false(

        .anon_validate_public_constraint_repair(

            before = before,

            after = after,

            synthetic = "income"

        )

    )

})


###### 20.2. Constraint Repair Missingness Protection ####

test_that("Constraint repair cannot silently remove missingness", {

    before = data.frame(

        income = c(1000, NA_real_, 3000)

    )

    after = before

    after$income[2] = 2000

    expect_false(

        .anon_validate_public_constraint_repair(

            before = before,

            after = after,

            synthetic = "income"

        )

    )

})


###### 20.3. Constraint Repair Class Protection ####

test_that("Constraint repair preserves variable classes", {

    before = data.frame(

        children = c(1L, 2L, 3L)

    )

    after = before

    after$children = as.double(after$children)

    expect_false(

        .anon_validate_public_constraint_repair(

            before = before,

            after = after,

            synthetic = "children"

        )

    )

})


###### 20.4. Constraint Assessment Summary ####

test_that("Public constraint summaries distinguish unknown checks", {

    data = data.frame(

        income = c(1000, NA_real_, 3000)

    )

    assessment = .anon_check_constraints(

        data = data,

        constraints = list(

            income = list(min = 0)

        ),

        config = .anon_constraints_config(

            missing = "ignore"

        )

    )

    summary = .anon_public_constraint_summary(

        assessment

    )

    expect_equal(

        summary$n_unknown,

        1

    )

    expect_equal(

        summary$n_violated,

        0

    )

    expect_false(

        summary$complete

    )

    expect_true(

        summary$satisfied

    )

    expect_false(

        "row_valid" %in% names(summary)

    )

})


###### 20.5. Constraint Dataset Assembly ####

test_that("Constraint assessment includes aligned selected components", {

    synthetic = data.frame(

        income = c(1000, 2000, 3000)

    )

    preservation = list(

        data = list(

            age = c(20L, 30L, 40L)

        )

    )

    transformation = list(

        data = list(

            id = c("SYN-1", "SYN-2", "SYN-3")

        )

    )

    candidate = .anon_public_constraint_dataset(

        synthetic = synthetic,

        selection = list(

            output = c(
                "id",
                "age",
                "income"
            )

        ),

        preservation = preservation,

        transformation = transformation

    )

    expect_identical(

        names(candidate),

        c("id", "age", "income")

    )

    expect_equal(

        nrow(candidate),

        3

    )

    expect_identical(

        candidate$age,

        preservation$data$age

    )

    expect_identical(

        candidate$id,

        transformation$data$id

    )

})


#### 21. Final Public Dataset Structure Validation ####


###### 21.1. Numerical Structure Validation ####

test_that("Final numerical validation preserves variable semantics", {

    result = .anon_validate_public_final_column(

        values = c(1L, 2L, 3L),

        reference = c(1L, 2L, 3L),

        action = "synthetic",

        type = "count"

    )

    expect_true(result$valid)

    expect_true(result$class_preserved)

    expect_true(result$storage_preserved)

    expect_true(result$semantics_valid)

    invalid = .anon_validate_public_final_column(

        values = c(-1, 2, 3),

        reference = c(1L, 2L, 3L),

        action = "synthetic",

        type = "count"

    )

    expect_false(invalid$valid)

    expect_false(invalid$semantics_valid)

})


###### 21.2. Categorical Level Validation ####

test_that("Final categorical validation protects factor levels", {

    reference = factor(

        c("A", "B"),

        levels = c("A", "B", "C")

    )

    valid = .anon_validate_public_final_column(

        values = factor(

            c("B", "A"),

            levels = levels(reference)

        ),

        reference = reference,

        action = "synthetic",

        type = "nominal"

    )

    expect_true(valid$valid)

    expect_true(valid$levels_preserved)

    invalid = .anon_validate_public_final_column(

        values = factor(c("A", "D")),

        reference = reference,

        action = "synthetic",

        type = "nominal"

    )

    expect_false(invalid$valid)

    expect_false(invalid$levels_preserved)

})


###### 21.3. Logical Variable Validation ####

test_that("Final validation protects logical storage semantics", {

    reference = c(TRUE, FALSE, NA)

    result = .anon_validate_public_final_column(

        values = c(FALSE, TRUE, NA),

        reference = reference,

        action = "synthetic",

        type = "binary"

    )

    expect_true(result$valid)

    expect_true(result$logical_preserved)

    invalid = .anon_validate_public_final_column(

        values = c(0, 1, NA_real_),

        reference = reference,

        action = "synthetic",

        type = "binary"

    )

    expect_false(invalid$valid)

    expect_false(invalid$logical_preserved)

})


###### 21.4. Entirely Missing Variable Validation ####

test_that("Final validation protects entirely missing variables", {

    reference = rep(NA_real_, 50)

    valid = .anon_validate_public_final_column(

        values = rep(NA_real_, 100),

        reference = reference,

        action = "synthetic",

        type = "continuous"

    )

    expect_true(valid$valid)

    expect_true(valid$entirely_missing_preserved)

    invalid = .anon_validate_public_final_column(

        values = c(1, rep(NA_real_, 99)),

        reference = reference,

        action = "synthetic",

        type = "continuous"

    )

    expect_false(invalid$valid)

    expect_false(invalid$entirely_missing_preserved)

})


###### 21.5. Preserved Component Equality ####

test_that("Final validation verifies preserved component values", {

    expected = c(20L, 30L, 40L)

    valid = .anon_validate_public_final_column(

        values = expected,

        reference = expected,

        action = "preserved",

        expected = expected

    )

    expect_true(valid$valid)

    expect_true(valid$component_verified)

    invalid = .anon_validate_public_final_column(

        values = c(20L, 99L, 40L),

        reference = expected,

        action = "preserved",

        expected = expected

    )

    expect_false(invalid$valid)

    expect_false(invalid$component_verified)

})


###### 21.6. Transformed Component Equality ####

test_that("Final validation verifies transformed component values", {

    reference = c(1234.5, 2456.5)

    expected = c(1000, 2000)

    result = .anon_validate_public_final_column(

        values = expected,

        reference = reference,

        action = "transformed",

        expected = expected

    )

    expect_true(result$valid)

    expect_true(result$component_verified)

    invalid = .anon_validate_public_final_column(

        values = c(1000, 3000),

        reference = reference,

        action = "transformed",

        expected = expected

    )

    expect_false(invalid$valid)

})


###### 21.7. Replacement Identifier Structure ####

test_that("Replacement identifiers are validated independently of original storage", {

    reference = 1:3

    expected = c("SYN-1", "SYN-2", "SYN-3")

    result = .anon_validate_public_final_column(

        values = expected,

        reference = reference,

        action = "replaced",

        expected = expected,

        replacement_method = "synthetic_id"

    )

    expect_true(result$valid)

    expect_true(result$class_compatible)

    expect_false(result$class_preserved)

    expect_true(result$replacement_collision_free)

    expect_true(result$identifiers_unique)

    duplicate = c("SYN-1", "SYN-1", "SYN-3")

    invalid = .anon_validate_public_final_column(

        values = duplicate,

        reference = reference,

        action = "replaced",

        expected = duplicate,

        replacement_method = "synthetic_id"

    )

    expect_false(invalid$valid)

    expect_false(invalid$identifiers_unique)

})


###### 21.8. Final Compositional Totals ####

test_that("Final composition validation protects required totals", {

    data = data.frame(

        first = c(0.3, 0.4),

        second = c(0.7, 0.6)

    )

    groups = list(

        shares = c(
            "first",
            "second"
        )

    )

    result = .anon_public_final_compositions(

        data = data,

        compositions = groups,

        totals = 1

    )

    expect_true(result$valid)

    expect_true(result$totals_verified)

    expect_equal(result$n_violated, 0)

    data$first[1] = 0.9

    invalid = .anon_public_final_compositions(

        data = data,

        compositions = groups,

        totals = 1

    )

    expect_false(invalid$valid)

    expect_equal(invalid$n_violated, 1)

})


###### 21.9. Compositional Missingness Validation ####

test_that("Final composition validation distinguishes missing and invalid rows", {

    data = data.frame(

        first = c(0.3, NA_real_),

        second = c(0.7, NA_real_)

    )

    groups = list(

        shares = c(
            "first",
            "second"
        )

    )

    result = .anon_public_final_compositions(

        data = data,

        compositions = groups,

        totals = 1

    )

    expect_true(result$valid)

    expect_equal(result$n_evaluated, 1)

    expect_equal(result$n_entirely_missing, 1)

    data$second[2] = 0.5

    invalid = .anon_public_final_compositions(

        data = data,

        compositions = groups,

        totals = 1

    )

    expect_false(invalid$valid)

    expect_equal(invalid$n_partially_missing, 1)

})