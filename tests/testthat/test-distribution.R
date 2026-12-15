#### 1. Test Helpers ####

###### 1.1. Individual Variable Profile ####

distribution_test_profile = function(
    x,
    variable = "measurement",
    type = NULL
) {

    classification = .anon_detect_type(

        x = x,

        variable = variable,

        override = type
    )

    .anon_profile_variable(

        x = x,

        variable = variable,

        classification = classification
    )
}


###### 1.2. Distribution Compatibility Helper ####

distribution_test_compatibility = function(
    distribution,
    x,
    type = NULL,
    variable = "measurement"
) {

    profile = distribution_test_profile(

        x = x,

        variable = variable,

        type = type
    )

    .anon_distribution_compatibility(

        distribution = distribution,

        profile = profile
    )
}


###### 1.3. Dataset Test Data ####

distribution_test_data = function() {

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

        height = seq(
            150.1,
            190.1,
            length.out = 100
        ),

        children = rep(
            0:4,
            20
        ),

        employed = rep(
            c(TRUE, FALSE),
            50
        ),

        country = factor(

            rep(
                c("Germany", "France", "Spain", "France"),
                25
            )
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

        proportion = rep(
            c(0, 0.25, 0.5, 0.75, 1),
            20
        ),

        unknown = rep(
            NA_real_,
            100
        )
    )
}


#### 2. Registry Configuration ####

test_that("Distribution families are uniquely defined", {

    families = .anon_distribution_families()

    expect_length(
        families,
        14
    )

    expect_equal(
        anyDuplicated(families),
        0
    )

})


test_that("Distribution support categories are uniquely defined", {

    supports = .anon_distribution_supports()

    expect_length(
        supports,
        16
    )

    expect_equal(
        anyDuplicated(supports),
        0
    )

})


test_that("Distribution mechanisms are uniquely defined", {

    mechanisms = .anon_distribution_mechanisms()

    expect_length(
        mechanisms,
        8
    )

    expect_equal(
        anyDuplicated(mechanisms),
        0
    )

})


test_that("Compatibility statuses are correctly defined", {

    expect_identical(

        .anon_compatibility_statuses(),

        c(
            "compatible",
            "conditional",
            "incompatible",
            "insufficient_information"
        )
    )

})


#### 3. Distribution Registry ####

test_that("Registry contains all expected distributions", {

    registry = .anon_distribution_registry()

    expect_length(
        registry,
        38
    )

    expect_equal(
        anyDuplicated(names(registry)),
        0
    )

    expect_true(
        "normal" %in% names(registry)
    )

    expect_true(
        "dirichlet" %in% names(registry)
    )

    expect_true(
        "synthetic_id" %in% names(registry)
    )

    expect_true(
        "all_missing" %in% names(registry)
    )

})


test_that("Registry definitions have valid families and supports", {

    registry = .anon_distribution_registry()

    for (definition in registry) {

        expect_true(

            definition$family %in%
                .anon_distribution_families()
        )

        expect_true(

            definition$support %in%
                .anon_distribution_supports()
        )

        expect_true(

            definition$mechanism %in%
                .anon_distribution_mechanisms()
        )

        expect_true(

            all(

                definition$supported_types %in%

                    .anon_supported_types(
                        include_unknown = TRUE
                    )
            )
        )

    }

})


test_that("Registry names match distribution definitions", {

    registry = .anon_distribution_registry()

    for (distribution in names(registry)) {

        expect_identical(

            registry[[distribution]]$name,

            distribution
        )

    }

})


#### 4. Distribution Lookup ####

test_that("Distribution definitions are correctly retrieved", {

    result = .anon_distribution_definition(
        "normal"
    )

    expect_identical(
        result$name,
        "normal"
    )

    expect_identical(
        result$family,
        "continuous"
    )

    expect_identical(
        result$support,
        "real"
    )

    expect_identical(

        result$parameters,

        c("mean", "sd")
    )

})


test_that("Unknown distributions are rejected", {

    invalid = list(

        NULL,

        "",

        NA_character_,

        "invalid",

        1,

        TRUE,

        c("normal", "gamma")
    )

    for (value in invalid) {

        expect_error(

            .anon_validate_distribution(value),

            "ANON-M408"
        )

    }

})


test_that("Distribution supports are correctly retrieved", {

    expect_identical(

        .anon_distribution_support("normal"),

        "real"
    )

    expect_identical(

        .anon_distribution_support("lognormal"),

        "strictly_positive"
    )

    expect_identical(

        .anon_distribution_support("poisson"),

        "non_negative_integer"
    )

    expect_identical(

        .anon_distribution_support("beta"),

        "open_unit_interval"
    )

})


test_that("Distribution parameters are correctly retrieved", {

    expect_identical(

        .anon_distribution_parameters("lognormal"),

        c("meanlog", "sdlog")
    )

    expect_identical(

        .anon_distribution_parameters("poisson"),

        "lambda"
    )

    expect_identical(

        .anon_distribution_parameters("dirichlet"),

        "alpha"
    )

})


#### 5. Registry Filtering ####

test_that("Distributions can be filtered by statistical type", {

    result = .anon_supported_distributions(

        type = "count"
    )

    expect_true(
        "poisson" %in% result
    )

    expect_true(
        "negative_binomial" %in% result
    )

    expect_false(
        "normal" %in% result
    )

    expect_false(
        "lognormal" %in% result
    )

})


test_that("Distributions can be filtered by family", {

    result = .anon_supported_distributions(

        family = "positive_continuous"
    )

    expect_length(
        result,
        5
    )

    expect_true(
        "lognormal" %in% result
    )

    expect_true(
        "inverse_gaussian" %in% result
    )

})


test_that("Type and family filters can be combined", {

    result = .anon_supported_distributions(

        type = "count",

        family = "count"
    )

    expect_identical(

        result,

        c(
            "poisson",
            "negative_binomial",
            "binomial",
            "geometric"
        )
    )

})


test_that("Invalid statistical type filters are rejected", {

    expect_error(

        .anon_supported_distributions(

            type = "invalid"
        ),

        "ANON-M409"
    )

})


test_that("Invalid distribution family filters are rejected", {

    expect_error(

        .anon_supported_distributions(

            family = "invalid"
        ),

        "ANON-S312"
    )

})


#### 6. Distribution Registry Tables ####

test_that("Registry tables contain all registered distributions", {

    result = .anon_distribution_registry_table()

    expect_s3_class(
        result,
        "data.frame"
    )

    expect_equal(
        nrow(result),
        38
    )

    expect_equal(
        ncol(result),
        12
    )

    expect_identical(

        result$distribution,

        .anon_supported_distributions()
    )

})


test_that("Registry tables identify required bounds", {

    result = .anon_distribution_registry_table()

    expect_true(

        result$requires_bounds[
            result$distribution == "uniform"
        ]
    )

    expect_true(

        result$requires_bounds[
            result$distribution == "binomial"
        ]
    )

    expect_false(

        result$requires_bounds[
            result$distribution == "normal"
        ]
    )

})


#### 7. Distribution Availability ####

test_that("Registered distributions do not imply implemented engines", {

    result = .anon_distribution_availability()

    expect_equal(
        nrow(result),
        38
    )

    expect_false(
        any(result$estimation_available)
    )

    expect_false(
        any(result$generation_available)
    )

    expect_false(
        any(result$differential_privacy_available)
    )

})


test_that("Individual distribution availability is correctly reported", {

    result = .anon_distribution_availability(
        "normal"
    )

    expect_identical(
        result$distribution,
        "normal"
    )

    expect_false(
        result$estimation_available
    )

    expect_false(
        result$generation_available
    )

    expect_false(
        result$differential_privacy_available
    )

})


#### 8. Diagnostic Configuration ####

test_that("Default diagnostic configuration is correct", {

    result = .anon_distribution_config()

    expect_equal(
        result$dispersion_tolerance,
        0.20
    )

    expect_equal(
        result$zero_excess_tolerance,
        0.05
    )

    expect_identical(
        result$minimum_observations,
        10L
    )

})


test_that("Diagnostic configuration can be customised", {

    result = .anon_distribution_config(

        dispersion_tolerance = 0.1,

        zero_excess_tolerance = 0.02,

        minimum_observations = 25
    )

    expect_equal(
        result$dispersion_tolerance,
        0.1
    )

    expect_equal(
        result$zero_excess_tolerance,
        0.02
    )

    expect_identical(
        result$minimum_observations,
        25L
    )

})


test_that("Invalid diagnostic configuration is rejected", {

    expect_error(

        .anon_distribution_config(

            dispersion_tolerance = -0.1
        ),

        "ANON-S314"
    )

    expect_error(

        .anon_distribution_config(

            zero_excess_tolerance = 1.1
        ),

        "ANON-S315"
    )

    expect_error(

        .anon_distribution_config(

            minimum_observations = 0
        ),

        "ANON-S314"
    )

})


#### 9. Statistical Profile Validation ####

test_that("Valid individual profiles are accepted", {

    profile = distribution_test_profile(

        c(1.2, 2.5, 3.7)
    )

    expect_true(

        .anon_validate_distribution_profile(
            profile
        )
    )

})


test_that("Invalid individual profiles are rejected", {

    expect_error(

        .anon_validate_distribution_profile(
            list()
        ),

        "ANON-M410"
    )

})


test_that("Invalid profile classifications are rejected", {

    profile = distribution_test_profile(

        c(1.2, 2.5, 3.7)
    )

    profile$type = "invalid"

    expect_error(

        .anon_validate_distribution_profile(
            profile
        ),

        "ANON-M410"
    )

})


#### 10. Distribution Diagnostic Context ####

test_that("Numerical diagnostic context is correctly constructed", {

    profile = distribution_test_profile(

        c(-1.5, 0.5, 2.5, NA, Inf),

        type = "continuous"
    )

    result = .anon_distribution_context(
        profile
    )

    expect_identical(
        result$type,
        "continuous"
    )

    expect_equal(
        result$n,
        5
    )

    expect_equal(
        result$n_available,
        3
    )

    expect_equal(
        result$n_missing,
        1
    )

    expect_true(
        result$has_infinite
    )

    expect_true(
        result$small_sample
    )

    expect_true(
        result$numeric_available
    )

    expect_false(
        result$categorical_available
    )

})


test_that("Categorical diagnostic context retains category counts", {

    profile = distribution_test_profile(

        factor(
            rep(c("A", "B", "C"), 10)
        ),

        type = "nominal"
    )

    result = .anon_distribution_context(
        profile
    )

    expect_true(
        result$categorical_available
    )

    expect_false(
        result$numeric_available
    )

    expect_equal(
        result$n_categories,
        3
    )

    expect_equal(
        result$n_observed_categories,
        3
    )

})


#### 11. Continuous Distribution Compatibility ####

test_that("Normal distributions support real-valued observations", {

    result = distribution_test_compatibility(

        distribution = "normal",

        x = c(-1.5, 0.5, 2.5, 3.5),

        type = "continuous"
    )

    expect_identical(
        result$status,
        "compatible"
    )

    expect_true(
        result$candidate
    )

})


test_that("Normal distributions require support review for nonnegative data", {

    result = distribution_test_compatibility(

        distribution = "normal",

        x = c(1.2, 2.5, 3.7, 4.5),

        type = "continuous"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "nonnegative_support_review" %in%

            result$requirements
    )

    expect_true(
        result$candidate
    )

})


test_that("Continuous uniform distributions require bounds review", {

    result = distribution_test_compatibility(

        distribution = "uniform",

        x = c(-1.2, 0.5, 2.7),

        type = "continuous"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "generation_bounds_review" %in%

            result$requirements
    )

})


test_that("Student-t distributions require a minimum sample size", {

    result = distribution_test_compatibility(

        distribution = "student_t",

        x = c(-1.2, 0.5, 2.7),

        type = "continuous"
    )

    expect_identical(

        result$status,

        "insufficient_information"
    )

    expect_false(
        result$candidate
    )

})


#### 12. Positive Continuous Distributions ####

test_that("Positive distributions support strictly positive observations", {

    distributions = c(

        "lognormal",

        "gamma",

        "weibull",

        "exponential",

        "inverse_gaussian"
    )

    for (distribution in distributions) {

        result = distribution_test_compatibility(

            distribution = distribution,

            x = c(1.2, 2.5, 3.7, 4.5),

            type = "continuous"
        )

        expect_identical(
            result$status,
            "compatible"
        )

        expect_true(
            result$candidate
        )

    }

})


test_that("Positive distributions reject negative observations", {

    distributions = c(

        "lognormal",

        "gamma",

        "weibull",

        "exponential",

        "inverse_gaussian"
    )

    for (distribution in distributions) {

        result = distribution_test_compatibility(

            distribution = distribution,

            x = c(-1.2, 2.5, 3.7, 4.5),

            type = "continuous"
        )

        expect_identical(
            result$status,
            "incompatible"
        )

        expect_false(
            result$candidate
        )

    }

})


test_that("Ordinary positive distributions reject zero observations under current conventions", {

    distributions = c(

        "lognormal",

        "gamma",

        "weibull",

        "exponential",

        "inverse_gaussian"
    )

    for (distribution in distributions) {

        result = distribution_test_compatibility(

            distribution = distribution,

            x = c(0, 1.2, 2.5, 3.7),

            type = "continuous"
        )

        expect_identical(
            result$status,
            "incompatible"
        )

    }

})


#### 13. Bounded Continuous Distributions ####

test_that("Beta distributions support interior proportions", {

    result = distribution_test_compatibility(

        distribution = "beta",

        x = c(0.1, 0.2, 0.5, 0.8),

        type = "proportion"
    )

    expect_identical(
        result$status,
        "compatible"
    )

})


test_that("Ordinary beta distributions reject boundary observations", {

    result = distribution_test_compatibility(

        distribution = "beta",

        x = c(0, 0.2, 0.5, 1),

        type = "proportion"
    )

    expect_identical(
        result$status,
        "incompatible"
    )

})


test_that("Ordinary beta distributions reject observations outside the unit interval", {

    result = distribution_test_compatibility(

        distribution = "beta",

        x = c(1.2, 2.5, 3.7),

        type = "continuous"
    )

    expect_identical(
        result$status,
        "incompatible"
    )

})


test_that("Transformed beta distributions require explicit bounds review", {

    result = distribution_test_compatibility(

        distribution = "transformed_beta",

        x = c(10.2, 20.5, 30.7),

        type = "continuous"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "strict_interior_bounds" %in%

            result$requirements
    )

})


#### 14. Discrete Distribution Compatibility ####

test_that("Discrete uniform distributions support integer observations conditionally", {

    result = distribution_test_compatibility(

        distribution = "discrete_uniform",

        x = rep(-2:4, 10),

        type = "discrete"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "generation_bounds_review" %in%

            result$requirements
    )

})


test_that("Empirical discrete distributions require privacy review", {

    result = distribution_test_compatibility(

        distribution = "empirical_discrete",

        x = rep(1:5, 20),

        type = "discrete"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "empirical_support_privacy_review" %in%

            result$requirements
    )

})


test_that("Discretised normal distributions support discrete variables", {

    result = distribution_test_compatibility(

        distribution = "discretised_normal",

        x = rep(-2:4, 10),

        type = "discrete"
    )

    expect_identical(
        result$status,
        "compatible"
    )

})


test_that("Discrete distributions are not automatically assigned to continuous variables", {

    result = distribution_test_compatibility(

        distribution = "discrete_uniform",

        x = c(1.2, 2.5, 3.7),

        type = "continuous"
    )

    expect_identical(
        result$status,
        "incompatible"
    )

    expect_true(

        "unsupported_statistical_type" %in%

            result$reasons
    )

})


#### 15. Count Distribution Compatibility ####

test_that("Poisson distributions are compatible with count observations", {

    result = distribution_test_compatibility(

        distribution = "poisson",

        x = rep(0:4, 20),

        type = "count"
    )

    expect_identical(
        result$status,
        "compatible"
    )

})


test_that("Poisson distributions are not automatically compatible with discrete variables", {

    result = distribution_test_compatibility(

        distribution = "poisson",

        x = rep(1:5, 20),

        type = "discrete"
    )

    expect_identical(
        result$status,
        "incompatible"
    )

})


test_that("Binomial models require a known trial count", {

    result = distribution_test_compatibility(

        distribution = "binomial",

        x = rep(0:4, 20),

        type = "count"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "known_binomial_trial_count" %in%

            result$requirements
    )

})


test_that("Geometric distributions support nonnegative counts", {

    result = distribution_test_compatibility(

        distribution = "geometric",

        x = rep(0:4, 20),

        type = "count"
    )

    expect_identical(
        result$status,
        "compatible"
    )

})


#### 16. Count Dispersion Diagnostics ####

test_that("Overdispersed counts are identified", {

    profile = distribution_test_profile(

        x = c(

            rep(0, 80),

            rep(10, 20)
        ),

        type = "count"
    )

    result = .anon_distribution_context(
        profile
    )

    expect_identical(
        result$dispersion,
        "overdispersed"
    )

    expect_gt(
        result$dispersion_ratio,
        1.2
    )

})


test_that("Underdispersed counts are identified", {

    profile = distribution_test_profile(

        x = rep(c(4, 5, 6), 50),

        type = "count"
    )

    result = .anon_distribution_context(
        profile
    )

    expect_identical(
        result$dispersion,
        "underdispersed"
    )

    expect_lt(
        result$dispersion_ratio,
        0.8
    )

})


test_that("Poisson compatibility is not rejected solely by overdispersion", {

    result = distribution_test_compatibility(

        distribution = "poisson",

        x = c(

            rep(0, 80),

            rep(10, 20)
        ),

        type = "count"
    )

    expect_true(
        result$candidate
    )

    expect_true(

        any(
            grepl(
                "overdispersed",
                result$notes,
                fixed = TRUE
            )
        )
    )

})


test_that("Negative binomial diagnostics retain overdispersion evidence", {

    result = distribution_test_compatibility(

        distribution = "negative_binomial",

        x = c(

            rep(0, 80),

            rep(10, 20)
        ),

        type = "count"
    )

    expect_true(
        result$candidate
    )

    expect_true(

        "observed_overdispersion" %in%

            result$reasons
    )

})


#### 17. Zero-Heavy Count Models ####

test_that("Excess-zero candidate diagnostics are correctly identified", {

    profile = distribution_test_profile(

        x = c(

            rep(0, 80),

            rep(10, 20)
        ),

        type = "count"
    )

    result = .anon_distribution_context(
        profile
    )

    expect_true(
        result$excess_zero_candidate
    )

    expect_gt(
        result$zero_excess,
        0.05
    )

})


test_that("Zero-heavy models require component identifiability review", {

    distributions = c(

        "zip",

        "zinb",

        "hurdle_poisson",

        "hurdle_negative_binomial"
    )

    for (distribution in distributions) {

        result = distribution_test_compatibility(

            distribution = distribution,

            x = c(

                rep(0, 80),

                rep(10, 20)
            ),

            type = "count"
        )

        expect_identical(
            result$status,
            "conditional"
        )

        expect_true(

            "zero_component_identifiability_review" %in%

                result$requirements
        )

    }

})


test_that("Zero-heavy candidates require observed zeros under current screening rules", {

    result = distribution_test_compatibility(

        distribution = "zip",

        x = rep(1:5, 20),

        type = "count"
    )

    expect_identical(
        result$status,
        "incompatible"
    )

    expect_true(

        "zero_and_positive_components_required" %in%

            result$reasons
    )

})


#### 18. Binary Distribution Compatibility ####

test_that("Bernoulli distributions are compatible with binary data", {

    result = distribution_test_compatibility(

        distribution = "bernoulli",

        x = rep(c(TRUE, FALSE), 50),

        type = "binary"
    )

    expect_identical(
        result$status,
        "compatible"
    )

})


test_that("Beta-Bernoulli models require prior specification", {

    result = distribution_test_compatibility(

        distribution = "beta_bernoulli",

        x = rep(c(0, 1), 50),

        type = "binary"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "prior_specification" %in%

            result$requirements
    )

})


test_that("Unmapped binary outcomes require outcome definition", {

    result = distribution_test_compatibility(

        distribution = "bernoulli",

        x = rep("A", 10),

        type = "binary"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "binary_outcome_mapping_required" %in%

            result$requirements
    )

})


#### 19. Nominal Distribution Compatibility ####

test_that("Categorical models support nominal variables", {

    result = distribution_test_compatibility(

        distribution = "categorical",

        x = factor(
            rep(c("A", "B", "C"), 20)
        ),

        type = "nominal"
    )

    expect_identical(
        result$status,
        "compatible"
    )

})


test_that("Dirichlet categorical models require prior specification", {

    result = distribution_test_compatibility(

        distribution = "dirichlet",

        x = factor(
            rep(c("A", "B", "C"), 20)
        ),

        type = "nominal"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "prior_specification" %in%

            result$requirements
    )

})


#### 20. Ordinal Distribution Compatibility ####

test_that("Ordered categorical models support ordinal variables", {

    result = distribution_test_compatibility(

        distribution = "ordered_categorical",

        x = ordered(
            rep(c("Low", "Medium", "High"), 20)
        ),

        type = "ordinal"
    )

    expect_identical(
        result$status,
        "compatible"
    )

})


test_that("Ordered Dirichlet models preserve Bayesian requirements", {

    result = distribution_test_compatibility(

        distribution = "ordered_dirichlet",

        x = ordered(
            rep(c("Low", "Medium", "High"), 20)
        ),

        type = "ordinal"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "prior_specification" %in%

            result$requirements
    )

})


test_that("Latent normal models require threshold identification", {

    result = distribution_test_compatibility(

        distribution = "latent_normal",

        x = ordered(
            rep(c("Low", "Medium", "High"), 20)
        ),

        type = "ordinal"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "latent_threshold_identification" %in%

            result$requirements
    )

})


#### 21. Proportion Mixture Compatibility ####

test_that("Zero-inflated beta supports zero and interior observations", {

    result = distribution_test_compatibility(

        distribution = "zero_inflated_beta",

        x = c(0, 0, 0.2, 0.5, 0.8),

        type = "proportion"
    )

    expect_identical(
        result$status,
        "compatible"
    )

})


test_that("Zero-inflated beta rejects probability mass at one", {

    result = distribution_test_compatibility(

        distribution = "zero_inflated_beta",

        x = c(0, 0.2, 0.5, 0.8, 1),

        type = "proportion"
    )

    expect_identical(
        result$status,
        "incompatible"
    )

    expect_true(

        "unsupported_boundary_mass_at_one" %in%

            result$reasons
    )

})


test_that("One-inflated beta supports interior and one observations", {

    result = distribution_test_compatibility(

        distribution = "one_inflated_beta",

        x = c(0.2, 0.5, 0.8, 1, 1),

        type = "proportion"
    )

    expect_identical(
        result$status,
        "compatible"
    )

})


test_that("One-inflated beta rejects probability mass at zero", {

    result = distribution_test_compatibility(

        distribution = "one_inflated_beta",

        x = c(0, 0.2, 0.5, 0.8, 1),

        type = "proportion"
    )

    expect_identical(
        result$status,
        "incompatible"
    )

})


test_that("Zero-one-inflated beta supports both boundary masses", {

    result = distribution_test_compatibility(

        distribution = "zero_one_inflated_beta",

        x = c(0, 0, 0.2, 0.5, 0.8, 1, 1),

        type = "proportion"
    )

    expect_identical(
        result$status,
        "compatible"
    )

})


test_that("Beta mixtures require interior observations", {

    result = distribution_test_compatibility(

        distribution = "zero_one_inflated_beta",

        x = rep(c(0, 1), 20),

        type = "proportion"
    )

    expect_identical(
        result$status,
        "incompatible"
    )

    expect_true(

        "no_interior_proportion_observations" %in%

            result$reasons
    )

})


test_that("Unobserved mixture components require justification", {

    result = distribution_test_compatibility(

        distribution = "zero_one_inflated_beta",

        x = c(0, 0.2, 0.5, 0.8),

        type = "proportion"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "boundary_component_justification" %in%

            result$requirements
    )

})


#### 22. Temporal Compatibility ####

test_that("Temporal uniform distributions require temporal review", {

    result = distribution_test_compatibility(

        distribution = "temporal_uniform",

        x = as.Date("2020-01-01") + 0:20,

        type = "date"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "temporal_precision_review" %in%

            result$requirements
    )

})


test_that("Temporal normal distributions support duration profiles", {

    result = distribution_test_compatibility(

        distribution = "temporal_normal",

        x = as.difftime(
            c(1, 2, 3, 5, 10),
            units = "hours"
        ),

        type = "duration"
    )

    expect_identical(
        result$status,
        "conditional"
    )

})


#### 23. Degenerate Distribution Compatibility ####

test_that("Constant numerical variables receive constant candidates", {

    result = distribution_test_compatibility(

        distribution = "constant",

        x = rep(10.5, 100),

        type = "continuous"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "constant_value_privacy_review" %in%

            result$requirements
    )

})


test_that("Nonconstant variables reject constant distributions", {

    result = distribution_test_compatibility(

        distribution = "constant",

        x = c(1.2, 2.5, 3.7),

        type = "continuous"
    )

    expect_identical(
        result$status,
        "incompatible"
    )

})


test_that("Entirely missing variables receive an all-missing candidate", {

    result = distribution_test_compatibility(

        distribution = "all_missing",

        x = rep(NA_real_, 100)
    )

    expect_identical(
        result$status,
        "compatible"
    )

})


test_that("Observed variables reject all-missing generation", {

    result = distribution_test_compatibility(

        distribution = "all_missing",

        x = c(1.2, 2.5, 3.7)
    )

    expect_identical(
        result$status,
        "incompatible"
    )

})


test_that("Missing numerical information prevents ordinary model screening", {

    result = distribution_test_compatibility(

        distribution = "normal",

        x = rep(NA_real_, 100),

        type = "continuous"
    )

    expect_identical(

        result$status,

        "insufficient_information"
    )

})


#### 24. Identifier Compatibility ####

test_that("Protected identifiers receive synthetic identifier candidates", {

    result = distribution_test_compatibility(

        distribution = "synthetic_id",

        x = 1:100,

        variable = "id"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "identifier_role_review" %in%

            result$requirements
    )

})


test_that("Protected identifiers reject ordinary numerical distributions", {

    result = distribution_test_compatibility(

        distribution = "normal",

        x = 1:100,

        type = "continuous",

        variable = "id"
    )

    expect_identical(
        result$status,
        "incompatible"
    )

    expect_true(

        "protected_identifier_profile" %in%

            result$reasons
    )

})


test_that("Synthetic identifier mechanisms reject ordinary measurements", {

    result = distribution_test_compatibility(

        distribution = "synthetic_id",

        x = c(1.2, 2.5, 3.7),

        type = "continuous"
    )

    expect_identical(
        result$status,
        "incompatible"
    )

})


#### 25. Text Compatibility ####

test_that("Text profiles receive placeholder candidates", {

    result = distribution_test_compatibility(

        distribution = "synthetic_placeholder",

        x = rep(

            "An artificial example of free-text information.",

            100
        ),

        type = "text"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "safe_placeholder_design" %in%

            result$requirements
    )

})


test_that("Text profiles reject ordinary categorical generation", {

    result = distribution_test_compatibility(

        distribution = "categorical",

        x = rep(

            "An artificial example of free-text information.",

            100
        ),

        type = "text"
    )

    expect_identical(
        result$status,
        "incompatible"
    )

})


#### 26. Infinite Observation Handling ####

test_that("Infinite numerical observations require handling before estimation", {

    result = distribution_test_compatibility(

        distribution = "normal",

        x = c(-1.5, 0.5, 2.5, Inf),

        type = "continuous"
    )

    expect_identical(
        result$status,
        "conditional"
    )

    expect_true(

        "infinite_value_handling" %in%

            result$requirements
    )

})


#### 27. Individual Variable Diagnostics ####

test_that("Distribution diagnostics return the expected class", {

    profile = distribution_test_profile(

        x = seq(

            100.5,

            500.5,

            length.out = 100
        ),

        type = "continuous"
    )

    result = .anon_distribution_diagnostics(
        profile
    )

    expect_s3_class(

        result,

        "anonymiser_distribution_diagnostics"
    )

    expect_equal(
        nrow(result$table),
        38
    )

    expect_true(
        "lognormal" %in% result$candidates
    )

    expect_true(
        "gamma" %in% result$candidates
    )

    expect_false(
        "poisson" %in% result$candidates
    )

})


test_that("Compatibility counts account for every screened distribution", {

    profile = distribution_test_profile(

        x = c(1.2, 2.5, 3.7),

        type = "continuous"
    )

    result = .anon_distribution_diagnostics(
        profile
    )

    counts = result$summary

    expect_equal(

        counts$compatible +

            counts$conditional +

            counts$incompatible +

            counts$insufficient_information,

        counts$total
    )

    expect_equal(

        counts$candidates,

        counts$compatible + counts$conditional
    )

})


test_that("Distribution diagnostics can screen selected distributions", {

    profile = distribution_test_profile(

        x = c(1.2, 2.5, 3.7),

        type = "continuous"
    )

    result = .anon_distribution_diagnostics(

        profile = profile,

        distributions = c(

            "normal",

            "lognormal",

            "poisson"
        )
    )

    expect_equal(
        nrow(result$table),
        3
    )

    expect_identical(

        result$table$distribution,

        c("normal", "lognormal", "poisson")
    )

})


test_that("Duplicate candidate specifications are normalised", {

    profile = distribution_test_profile(

        x = c(1.2, 2.5, 3.7),

        type = "continuous"
    )

    result = .anon_distribution_diagnostics(

        profile = profile,

        distributions = c(

            "normal",

            "normal",

            "lognormal"
        )
    )

    expect_equal(
        nrow(result$table),
        2
    )

})


test_that("Empty candidate specifications are supported", {

    profile = distribution_test_profile(

        x = c(1.2, 2.5, 3.7),

        type = "continuous"
    )

    result = .anon_distribution_diagnostics(

        profile = profile,

        distributions = character(0)
    )

    expect_equal(
        nrow(result$table),
        0
    )

    expect_equal(
        result$summary$total,
        0
    )

})


test_that("Invalid candidate specifications are rejected", {

    profile = distribution_test_profile(

        x = c(1.2, 2.5, 3.7),

        type = "continuous"
    )

    expect_error(

        .anon_distribution_diagnostics(

            profile = profile,

            distributions = 1
        ),

        "ANON-M411"
    )

    expect_error(

        .anon_distribution_diagnostics(

            profile = profile,

            distributions = "invalid"
        ),

        "ANON-M408"
    )

})


#### 28. Candidate Extraction ####

test_that("Candidate extraction includes conditional candidates by default", {

    profile = distribution_test_profile(

        x = seq(
            100.5,
            500.5,
            length.out = 100
        ),

        type = "continuous"
    )

    result = .anon_distribution_candidates(
        profile
    )

    expect_true(

        all(

            result$status %in%

                c(
                    "compatible",
                    "conditional"
                )
        )
    )

    expect_true(

        "normal" %in%

            result$distribution
    )

})


test_that("Conditional candidates can be excluded", {

    profile = distribution_test_profile(

        x = seq(
            100.5,
            500.5,
            length.out = 100
        ),

        type = "continuous"
    )

    result = .anon_distribution_candidates(

        profile = profile,

        include_conditional = FALSE
    )

    expect_true(

        all(
            result$status == "compatible"
        )
    )

    expect_false(

        "normal" %in%

            result$distribution
    )

    expect_true(

        "lognormal" %in%

            result$distribution
    )

})


#### 29. Dataset-Level Diagnostics ####

test_that("Dataset diagnostics contain the expected class", {

    profile = .anon_profile_data(

        distribution_test_data()
    )

    result = .anon_distribution_diagnostics_data(
        profile
    )

    expect_s3_class(

        result,

        "anonymiser_distribution_assessment"
    )

    expect_equal(
        nrow(result$table),
        10
    )

    expect_equal(
        result$summary$total_variables,
        10
    )

})


test_that("Dataset diagnostics preserve variable names and ordering", {

    data = distribution_test_data()

    profile = .anon_profile_data(data)

    result = .anon_distribution_diagnostics_data(
        profile
    )

    expect_identical(

        names(result$diagnostics),

        names(data)
    )

    expect_identical(

        result$table$variable,

        names(data)
    )

})


test_that("Dataset diagnostics preserve candidate counts", {

    profile = .anon_profile_data(

        distribution_test_data()
    )

    result = .anon_distribution_diagnostics_data(
        profile
    )

    expect_equal(

        result$summary$total_candidates,

        sum(result$table$candidates)
    )

    expect_equal(

        result$summary$variables_with_candidates +

            result$summary$variables_without_candidates,

        result$summary$total_variables
    )

    expect_equal(

        sum(

            result$table$compatible +

                result$table$conditional +

                result$table$incompatible +

                result$table$insufficient_information
        ),

        10 * 38
    )

})


test_that("Dataset diagnostics identify missing-variable candidates", {

    profile = .anon_profile_data(

        distribution_test_data()
    )

    result = .anon_distribution_diagnostics_data(
        profile
    )

    expect_identical(

        result$diagnostics$unknown$candidates,

        "all_missing"
    )

})


test_that("Dataset diagnostics retain identifier protection", {

    profile = .anon_profile_data(

        distribution_test_data()
    )

    result = .anon_distribution_diagnostics_data(
        profile
    )

    expect_identical(

        result$diagnostics$id$candidates,

        "synthetic_id"
    )

})


test_that("Invalid dataset profiles are rejected", {

    expect_error(

        .anon_distribution_diagnostics_data(
            list()
        ),

        "ANON-M412"
    )

})


#### 30. Local-Only Diagnostics ####

test_that("Individual diagnostics remain local-only", {

    profile = distribution_test_profile(

        x = c(1.2, 2.5, 3.7),

        type = "continuous"
    )

    result = .anon_distribution_diagnostics(
        profile
    )

    expect_true(
        result$metadata$local_only
    )

    expect_false(
        result$metadata$model_selected
    )

    expect_false(
        result$metadata$distribution_fitted
    )

    expect_false(
        result$metadata$differential_privacy
    )

})


test_that("Dataset diagnostics do not imply export eligibility", {

    profile = .anon_profile_data(

        distribution_test_data()
    )

    result = .anon_distribution_diagnostics_data(
        profile
    )

    expect_true(
        result$metadata$local_only
    )

    expect_false(
        result$metadata$export_eligible
    )

    expect_false(
        result$metadata$generation_performed
    )

    expect_false(
        result$metadata$distribution_fitting_performed
    )

    expect_false(
        result$metadata$model_selection_performed
    )

})


#### 31. Input Integrity ####

test_that("Distribution diagnostics do not modify statistical profiles", {

    profile = .anon_profile_data(

        distribution_test_data()
    )

    original = profile

    result = .anon_distribution_diagnostics_data(
        profile
    )

    expect_identical(
        profile,
        original
    )

})


test_that("Distribution diagnostics do not alter the random seed", {

    set.seed(123)

    original_seed = .Random.seed

    profile = .anon_profile_data(

        distribution_test_data()
    )

    result = .anon_distribution_diagnostics_data(
        profile
    )

    expect_identical(
        .Random.seed,
        original_seed
    )

})


test_that("Distribution diagnostics do not retain original identifier values", {

    profile = distribution_test_profile(

        x = paste0(

            "PRIVATE-ID-",

            1:100
        ),

        variable = "customer_id"
    )

    result = .anon_distribution_diagnostics(
        profile
    )

    output = paste(

        capture.output(
            str(result)
        ),

        collapse = "\n"
    )

    expect_false(

        grepl(

            "PRIVATE-ID-",

            output,

            fixed = TRUE
        )
    )

})


test_that("Distribution diagnostics do not retain complete statistical profiles", {

    profile = .anon_profile_data(

        distribution_test_data()
    )

    result = .anon_distribution_diagnostics_data(
        profile
    )

    expect_false(

        "profiles" %in%

            names(result)
    )

    expect_false(

        "original_data" %in%

            names(result)
    )

})


test_that("Nonstandard variable names remain supported", {

    data = data.frame(

        "Annual Income" = c(
            100.5,
            200.5,
            300.5
        ),

        check.names = FALSE
    )

    profile = .anon_profile_data(data)

    result = .anon_distribution_diagnostics_data(
        profile
    )

    expect_identical(

        result$table$variable,

        "Annual Income"
    )

    expect_identical(

        names(result$diagnostics),

        "Annual Income"
    )

})