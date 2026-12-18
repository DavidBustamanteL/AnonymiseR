######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Supported Association Comparisons ####

test_that("Dependence utility respects statistical association types", {

    expect_identical(

        .anon_dependence_utility_measures(
            "pearson"
        ),

        c(
            "pearson",
            "spearman",
            "kendall"
        )
    )

    expect_identical(

        .anon_dependence_utility_measures(
            "cramers_v"
        ),

        c(
            "cramers_v",
            "cramers_v_corrected"
        )
    )

    expect_identical(

        .anon_dependence_utility_measures(
            "eta"
        ),

        c(
            "eta",
            "eta_squared"
        )
    )

    expect_length(
        .anon_dependence_utility_measures(
            NA_character_
        ),
        0
    )
})


#### 2. Dependence Error Metrics ####

test_that("Dependence utility metrics are calculated correctly", {

    differences = c(
        -0.1,
        0.2,
        -0.3
    )

    result =
        .anon_dependence_utility_metrics(
            differences
        )

    expect_equal(
        result$n_compared,
        3
    )

    expect_equal(
        result$bias,
        mean(differences)
    )

    expect_equal(
        result$mae,
        0.2
    )

    expect_equal(
        result$rmse,
        sqrt(
            mean(differences^2)
        )
    )

    expect_equal(
        result$maximum_error,
        0.3
    )
})


test_that("Unavailable differences are explicitly excluded", {

    result =
        .anon_dependence_utility_metrics(
            c(
                0.1,
                NA,
                Inf,
                -0.1
            )
        )

    expect_equal(
        result$n_compared,
        2
    )

    expect_equal(
        result$bias,
        0
    )

    expect_equal(
        result$mae,
        0.1
    )
})


test_that("Empty dependence comparisons return undefined metrics", {

    result =
        .anon_dependence_utility_metrics(
            numeric(0)
        )

    expect_equal(
        result$n_compared,
        0
    )

    expect_true(is.na(result$mae))

    expect_true(is.na(result$rmse))

    expect_true(is.na(result$bias))
})


#### 3. Dependence Utility Test Data ####

dependence_utility_test_data = function() {

    data.frame(

        x = rep(
            c(1.5, 2.5, 3.5, 4.5),
            times = 25
        ),

        y = rep(
            c(2.5, 4.5, 6.5, 8.5),
            times = 25
        )
    )
}


#### 4. Identical Dependence Recovery ####

test_that("Identical dependence structures produce zero errors", {

    data = dependence_utility_test_data()

    result =
        .anon_assess_dependence_utility(
            original = data,
            synthetic = data,

            types = list(
                x = "continuous",
                y = "continuous"
            )
        )

    expect_s3_class(
        result,
        "anonymiser_dependence_utility"
    )

    expect_true(
        result$assessed
    )

    expect_equal(
        result$summary$primary_mae,
        0
    )

    expect_equal(
        result$summary$primary_rmse,
        0
    )

    expect_equal(
        result$summary$primary_maximum_error,
        0
    )
})


#### 5. Reversed Dependence ####

test_that("Reversed correlations produce the expected difference", {

    original = dependence_utility_test_data()

    synthetic = original

    synthetic$y =
        -synthetic$y

    result =
        .anon_assess_dependence_utility(
            original = original,
            synthetic = synthetic,

            types = list(
                x = "continuous",
                y = "continuous"
            )
        )

    pearson = subset(
        result$comparison,
        measure == "pearson"
    )

    expect_equal(
        pearson$original,
        1
    )

    expect_equal(
        pearson$synthetic,
        -1
    )

    expect_equal(
        pearson$difference,
        -2
    )

    expect_equal(
        pearson$absolute_difference,
        2
    )
})


#### 6. Common Variable Selection ####

test_that("Only common variables enter dependence comparisons", {

    original = dependence_utility_test_data()

    original$z = rep(
        c(3.5, 6.5),
        times = 50
    )

    synthetic = original[
        ,
        c("x", "y")
    ]

    result =
        .anon_assess_dependence_utility(
            original,
            synthetic,

            types = list(
                x = "continuous",
                y = "continuous"
            )
        )

    expect_identical(
        result$variables,
        c("x", "y")
    )

    expect_false(
        "z" %in%
            result$comparison$variable_x
    )

    expect_false(
        "z" %in%
            result$comparison$variable_y
    )
})


test_that("Single common variables do not produce dependence claims", {

    original = dependence_utility_test_data()

    synthetic = original[
        ,
        "x",
        drop = FALSE
    ]

    result =
        .anon_assess_dependence_utility(
            original,
            synthetic
        )

    expect_false(result$assessed)

    expect_identical(
        result$status,
        "not_assessable"
    )

    expect_equal(
        nrow(result$comparison),
        0
    )
})


#### 7. Categorical Dependence Comparison ####

test_that("Identical categorical associations yield zero differences", {

    data = data.frame(

        country = factor(
            rep(
                c("A", "B", "C"),
                each = 30
            )
        ),

        group = factor(
            rep(
                c("X", "Y", "Z"),
                each = 30
            )
        )
    )

    result =
        .anon_assess_dependence_utility(
            data,
            data
        )

    expect_true(
        "cramers_v" %in%
            result$comparison$measure
    )

    expect_true(
        "cramers_v_corrected" %in%
            result$comparison$measure
    )

    expect_equal(
        result$summary$primary_mae,
        0
    )
})


#### 8. Privacy Protections ####

test_that("Potential identifiers are not compared", {

    data = dependence_utility_test_data()

    data$id = 1:nrow(data)

    result =
        .anon_assess_dependence_utility(
            data,
            data
        )

    expect_false(
        "id" %in%
            result$comparison$variable_x
    )

    expect_false(
        "id" %in%
            result$comparison$variable_y
    )
})


test_that("Dependence diagnostics remain local-only", {

    data = dependence_utility_test_data()

    result =
        .anon_assess_dependence_utility(
            data,
            data
        )

    expect_true(
        result$privacy$local_only
    )

    expect_true(
        result$privacy$aggregate_only
    )

    expect_false(
        result$privacy$raw_observations_retained
    )

    expect_false(
        result$privacy$disclosure_risk_assessed
    )

    expect_false(
        result$privacy$safe_for_external_release
    )
})