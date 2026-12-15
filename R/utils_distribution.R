#### 1. Distribution Registry Configuration ####

###### 1.1. Supported Distribution Families ####

.anon_distribution_families = function() {

    c(
        "continuous",
        "positive_continuous",
        "bounded_continuous",
        "discrete",
        "count",
        "zero_heavy_count",
        "binary",
        "nominal",
        "ordinal",
        "proportion_mixture",
        "temporal",
        "degenerate",
        "identifier",
        "text"
    )
}


###### 1.2. Supported Distribution Supports ####

.anon_distribution_supports = function() {

    c(
        "real",
        "strictly_positive",
        "bounded",
        "open_unit_interval",
        "closed_unit_interval",
        "integer",
        "non_negative_integer",
        "bounded_integer",
        "binary",
        "categorical",
        "ordered_categorical",
        "temporal",
        "constant",
        "missing",
        "identifier",
        "text"
    )
}


###### 1.3. Supported Distribution Mechanisms ####

.anon_distribution_mechanisms = function() {

    c(
        "parametric",
        "empirical",
        "bayesian",
        "mixture",
        "hurdle",
        "latent_variable",
        "deterministic",
        "specialised"
    )
}


###### 1.4. Compatibility Statuses ####

.anon_compatibility_statuses = function() {

    c(
        "compatible",
        "conditional",
        "incompatible",
        "insufficient_information"
    )
}


#### 2. Distribution Definition Construction ####

.anon_create_distribution_definition = function(
    name,
    family,
    support,
    mechanism,
    parameters,
    supported_types,
    minimum_observations = 2L,
    requires_bounds = FALSE,
    description = ""
) {

    list(
        name = name,
        family = family,
        support = support,
        mechanism = mechanism,
        parameters = parameters,
        supported_types = supported_types,
        minimum_observations = as.integer(
            minimum_observations
        ),
        requires_bounds = requires_bounds,
        description = description,
        estimation_available = FALSE,
        generation_available = FALSE,
        differential_privacy_available = FALSE
    )
}


#### 3. Continuous Distribution Definitions ####

.anon_registry_continuous = function() {

    list(

        normal = .anon_create_distribution_definition(

            name = "normal",

            family = "continuous",

            support = "real",

            mechanism = "parametric",

            parameters = c(
                "mean",
                "sd"
            ),

            supported_types = "continuous",

            description = "Gaussian distribution."
        ),

        student_t = .anon_create_distribution_definition(

            name = "student_t",

            family = "continuous",

            support = "real",

            mechanism = "parametric",

            parameters = c(
                "location",
                "scale",
                "df"
            ),

            supported_types = "continuous",

            minimum_observations = 4L,

            description = "Location-scale Student-t distribution."
        ),

        logistic = .anon_create_distribution_definition(

            name = "logistic",

            family = "continuous",

            support = "real",

            mechanism = "parametric",

            parameters = c(
                "location",
                "scale"
            ),

            supported_types = "continuous",

            description = "Logistic distribution."
        ),

        uniform = .anon_create_distribution_definition(

            name = "uniform",

            family = "continuous",

            support = "bounded",

            mechanism = "parametric",

            parameters = c(
                "min",
                "max"
            ),

            supported_types = c(
                "continuous",
                "proportion"
            ),

            requires_bounds = TRUE,

            description = "Continuous uniform distribution."
        )
    )
}


#### 4. Positive Continuous Distribution Definitions ####

.anon_registry_positive_continuous = function() {

    list(

        lognormal = .anon_create_distribution_definition(

            name = "lognormal",

            family = "positive_continuous",

            support = "strictly_positive",

            mechanism = "parametric",

            parameters = c(
                "meanlog",
                "sdlog"
            ),

            supported_types = "continuous",

            description = "Log-normal distribution."
        ),

        gamma = .anon_create_distribution_definition(

            name = "gamma",

            family = "positive_continuous",

            support = "strictly_positive",

            mechanism = "parametric",

            parameters = c(
                "shape",
                "rate"
            ),

            supported_types = "continuous",

            description = "Gamma distribution."
        ),

        weibull = .anon_create_distribution_definition(

            name = "weibull",

            family = "positive_continuous",

            support = "strictly_positive",

            mechanism = "parametric",

            parameters = c(
                "shape",
                "scale"
            ),

            supported_types = "continuous",

            description = "Weibull distribution."
        ),

        exponential = .anon_create_distribution_definition(

            name = "exponential",

            family = "positive_continuous",

            support = "strictly_positive",

            mechanism = "parametric",

            parameters = "rate",

            supported_types = "continuous",

            minimum_observations = 1L,

            description = "Exponential distribution."
        ),

        inverse_gaussian = .anon_create_distribution_definition(

            name = "inverse_gaussian",

            family = "positive_continuous",

            support = "strictly_positive",

            mechanism = "parametric",

            parameters = c(
                "mean",
                "shape"
            ),

            supported_types = "continuous",

            description = "Inverse Gaussian distribution."
        )
    )
}


#### 5. Bounded Continuous Distribution Definitions ####

.anon_registry_bounded_continuous = function() {

    list(

        beta = .anon_create_distribution_definition(

            name = "beta",

            family = "bounded_continuous",

            support = "open_unit_interval",

            mechanism = "parametric",

            parameters = c(
                "shape1",
                "shape2"
            ),

            supported_types = c(
                "continuous",
                "proportion"
            ),

            description = "Beta distribution on the open unit interval."
        ),

        transformed_beta = .anon_create_distribution_definition(

            name = "transformed_beta",

            family = "bounded_continuous",

            support = "bounded",

            mechanism = "parametric",

            parameters = c(
                "shape1",
                "shape2",
                "lower",
                "upper"
            ),

            supported_types = "continuous",

            requires_bounds = TRUE,

            description = "Beta distribution transformed to a bounded interval."
        )
    )
}


#### 6. Discrete Distribution Definitions ####

.anon_registry_discrete = function() {

    list(

        discrete_uniform = .anon_create_distribution_definition(

            name = "discrete_uniform",

            family = "discrete",

            support = "bounded_integer",

            mechanism = "parametric",

            parameters = c(
                "min",
                "max"
            ),

            supported_types = "discrete",

            requires_bounds = TRUE,

            description = "Discrete uniform distribution."
        ),

        empirical_discrete = .anon_create_distribution_definition(

            name = "empirical_discrete",

            family = "discrete",

            support = "integer",

            mechanism = "empirical",

            parameters = c(
                "values",
                "probabilities"
            ),

            supported_types = c(
                "discrete",
                "count"
            ),

            minimum_observations = 1L,

            description = "Empirical discrete probability distribution."
        ),

        discretised_normal = .anon_create_distribution_definition(

            name = "discretised_normal",

            family = "discrete",

            support = "integer",

            mechanism = "parametric",

            parameters = c(
                "mean",
                "sd"
            ),

            supported_types = "discrete",

            description = "Gaussian distribution discretised to integer values."
        )
    )
}


#### 7. Count Distribution Definitions ####

.anon_registry_count = function() {

    list(

        poisson = .anon_create_distribution_definition(

            name = "poisson",

            family = "count",

            support = "non_negative_integer",

            mechanism = "parametric",

            parameters = "lambda",

            supported_types = "count",

            minimum_observations = 1L,

            description = "Poisson count distribution."
        ),

        negative_binomial = .anon_create_distribution_definition(

            name = "negative_binomial",

            family = "count",

            support = "non_negative_integer",

            mechanism = "parametric",

            parameters = c(
                "size",
                "mu"
            ),

            supported_types = "count",

            minimum_observations = 3L,

            description = "Negative binomial count distribution."
        ),

        binomial = .anon_create_distribution_definition(

            name = "binomial",

            family = "count",

            support = "bounded_integer",

            mechanism = "parametric",

            parameters = c(
                "size",
                "prob"
            ),

            supported_types = "count",

            requires_bounds = TRUE,

            description = "Binomial distribution with a specified trial count."
        ),

        geometric = .anon_create_distribution_definition(

            name = "geometric",

            family = "count",

            support = "non_negative_integer",

            mechanism = "parametric",

            parameters = "prob",

            supported_types = "count",

            description = "Geometric distribution counting failures before success."
        )
    )
}


#### 8. Zero-Heavy Count Distribution Definitions ####

.anon_registry_zero_heavy_count = function() {

    list(

        zip = .anon_create_distribution_definition(

            name = "zip",

            family = "zero_heavy_count",

            support = "non_negative_integer",

            mechanism = "mixture",

            parameters = c(
                "lambda",
                "zero_probability"
            ),

            supported_types = "count",

            minimum_observations = 3L,

            description = "Zero-inflated Poisson distribution."
        ),

        zinb = .anon_create_distribution_definition(

            name = "zinb",

            family = "zero_heavy_count",

            support = "non_negative_integer",

            mechanism = "mixture",

            parameters = c(
                "size",
                "mu",
                "zero_probability"
            ),

            supported_types = "count",

            minimum_observations = 4L,

            description = "Zero-inflated negative binomial distribution."
        ),

        hurdle_poisson = .anon_create_distribution_definition(

            name = "hurdle_poisson",

            family = "zero_heavy_count",

            support = "non_negative_integer",

            mechanism = "hurdle",

            parameters = c(
                "lambda",
                "zero_probability"
            ),

            supported_types = "count",

            minimum_observations = 3L,

            description = "Hurdle model with a zero-truncated Poisson component."
        ),

        hurdle_negative_binomial =
            .anon_create_distribution_definition(

                name = "hurdle_negative_binomial",

                family = "zero_heavy_count",

                support = "non_negative_integer",

                mechanism = "hurdle",

                parameters = c(
                    "size",
                    "mu",
                    "zero_probability"
                ),

                supported_types = "count",

                minimum_observations = 4L,

                description = paste0(
                    "Hurdle model with a zero-truncated ",
                    "negative binomial component."
                )
            )
    )
}


#### 9. Binary Distribution Definitions ####

.anon_registry_binary = function() {

    list(

        bernoulli = .anon_create_distribution_definition(

            name = "bernoulli",

            family = "binary",

            support = "binary",

            mechanism = "parametric",

            parameters = "prob",

            supported_types = "binary",

            minimum_observations = 1L,

            description = "Bernoulli binary outcome distribution."
        ),

        beta_bernoulli = .anon_create_distribution_definition(

            name = "beta_bernoulli",

            family = "binary",

            support = "binary",

            mechanism = "bayesian",

            parameters = c(
                "alpha",
                "beta"
            ),

            supported_types = "binary",

            minimum_observations = 1L,

            description = "Bernoulli model with a Beta prior."
        )
    )
}


#### 10. Nominal Distribution Definitions ####

.anon_registry_nominal = function() {

    list(

        categorical = .anon_create_distribution_definition(

            name = "categorical",

            family = "nominal",

            support = "categorical",

            mechanism = "parametric",

            parameters = "probabilities",

            supported_types = c(
                "nominal",
                "binary"
            ),

            minimum_observations = 1L,

            description = "Categorical probability distribution."
        ),

        dirichlet = .anon_create_distribution_definition(

            name = "dirichlet",

            family = "nominal",

            support = "categorical",

            mechanism = "bayesian",

            parameters = "alpha",

            supported_types = c(
                "nominal",
                "binary",
                "ordinal"
            ),

            minimum_observations = 1L,

            description = "Categorical model with a Dirichlet prior."
        )
    )
}


#### 11. Ordinal Distribution Definitions ####

.anon_registry_ordinal = function() {

    list(

        ordered_categorical = .anon_create_distribution_definition(

            name = "ordered_categorical",

            family = "ordinal",

            support = "ordered_categorical",

            mechanism = "parametric",

            parameters = "probabilities",

            supported_types = "ordinal",

            minimum_observations = 1L,

            description = "Categorical distribution preserving category order."
        ),

        ordered_dirichlet = .anon_create_distribution_definition(

            name = "ordered_dirichlet",

            family = "ordinal",

            support = "ordered_categorical",

            mechanism = "bayesian",

            parameters = "alpha",

            supported_types = "ordinal",

            minimum_observations = 1L,

            description = "Ordered categorical model with a Dirichlet prior."
        ),

        latent_normal = .anon_create_distribution_definition(

            name = "latent_normal",

            family = "ordinal",

            support = "ordered_categorical",

            mechanism = "latent_variable",

            parameters = "thresholds",

            supported_types = "ordinal",

            minimum_observations = 3L,

            description = paste0(
                "Ordered outcomes represented by thresholding ",
                "a standard normal latent variable."
            )
        )
    )
}


#### 12. Proportion Mixture Distribution Definitions ####

.anon_registry_proportion_mixture = function() {

    list(

        zero_inflated_beta = .anon_create_distribution_definition(

            name = "zero_inflated_beta",

            family = "proportion_mixture",

            support = "closed_unit_interval",

            mechanism = "mixture",

            parameters = c(
                "shape1",
                "shape2",
                "zero_probability"
            ),

            supported_types = "proportion",

            minimum_observations = 3L,

            description = "Beta distribution with a probability mass at zero."
        ),

        one_inflated_beta = .anon_create_distribution_definition(

            name = "one_inflated_beta",

            family = "proportion_mixture",

            support = "closed_unit_interval",

            mechanism = "mixture",

            parameters = c(
                "shape1",
                "shape2",
                "one_probability"
            ),

            supported_types = "proportion",

            minimum_observations = 3L,

            description = "Beta distribution with a probability mass at one."
        ),

        zero_one_inflated_beta =
            .anon_create_distribution_definition(

                name = "zero_one_inflated_beta",

                family = "proportion_mixture",

                support = "closed_unit_interval",

                mechanism = "mixture",

                parameters = c(
                    "shape1",
                    "shape2",
                    "zero_probability",
                    "one_probability"
                ),

                supported_types = "proportion",

                minimum_observations = 4L,

                description = paste0(
                    "Beta distribution with separate probability ",
                    "masses at zero and one."
                )
            )
    )
}


#### 13. Temporal Distribution Definitions ####

.anon_registry_temporal = function() {

    list(

        temporal_uniform = .anon_create_distribution_definition(

            name = "temporal_uniform",

            family = "temporal",

            support = "temporal",

            mechanism = "specialised",

            parameters = c(
                "min",
                "max"
            ),

            supported_types = c(
                "date",
                "datetime",
                "duration"
            ),

            requires_bounds = TRUE,

            description = "Uniform generation on a temporal numerical scale."
        ),

        temporal_normal = .anon_create_distribution_definition(

            name = "temporal_normal",

            family = "temporal",

            support = "temporal",

            mechanism = "specialised",

            parameters = c(
                "mean",
                "sd"
            ),

            supported_types = c(
                "date",
                "datetime",
                "duration"
            ),

            description = "Gaussian generation on a temporal numerical scale."
        )
    )
}


#### 14. Degenerate Distribution Definitions ####

.anon_registry_degenerate = function() {

    list(

        constant = .anon_create_distribution_definition(

            name = "constant",

            family = "degenerate",

            support = "constant",

            mechanism = "deterministic",

            parameters = "value",

            supported_types = c(
                "continuous",
                "discrete",
                "count",
                "binary",
                "nominal",
                "ordinal",
                "proportion",
                "date",
                "datetime",
                "duration"
            ),

            minimum_observations = 1L,

            description = "Degenerate distribution concentrated at one value."
        ),

        all_missing = .anon_create_distribution_definition(

            name = "all_missing",

            family = "degenerate",

            support = "missing",

            mechanism = "deterministic",

            parameters = character(0),

            supported_types = .anon_supported_types(
                include_unknown = TRUE
            ),

            minimum_observations = 0L,

            description = "Generation of an entirely missing variable."
        )
    )
}


#### 15. Specialised Generation Mechanisms ####

###### 15.1. Identifier Generation ####

.anon_registry_identifier = function() {

    list(

        synthetic_id = .anon_create_distribution_definition(

            name = "synthetic_id",

            family = "identifier",

            support = "identifier",

            mechanism = "specialised",

            parameters = c(
                "format",
                "prefix"
            ),

            supported_types = "identifier",

            minimum_observations = 0L,

            description = "Synthetic identifier generation."
        )
    )
}


###### 15.2. Text Generation ####

.anon_registry_text = function() {

    list(

        synthetic_placeholder = .anon_create_distribution_definition(

            name = "synthetic_placeholder",

            family = "text",

            support = "text",

            mechanism = "specialised",

            parameters = "format",

            supported_types = "text",

            minimum_observations = 0L,

            description = "Synthetic text placeholder generation."
        )
    )
}


#### 16. Central Distribution Registry ####

###### 16.1. Construct Registry ####

.anon_distribution_registry = function() {

    c(

        .anon_registry_continuous(),

        .anon_registry_positive_continuous(),

        .anon_registry_bounded_continuous(),

        .anon_registry_discrete(),

        .anon_registry_count(),

        .anon_registry_zero_heavy_count(),

        .anon_registry_binary(),

        .anon_registry_nominal(),

        .anon_registry_ordinal(),

        .anon_registry_proportion_mixture(),

        .anon_registry_temporal(),

        .anon_registry_degenerate(),

        .anon_registry_identifier(),

        .anon_registry_text()
    )
}


###### 16.2. Validate Distribution Name ####

.anon_validate_distribution = function(
    distribution,
    registry = .anon_distribution_registry()
) {

    if (

        !is.character(distribution) ||

        length(distribution) != 1L ||

        is.na(distribution) ||

        !(distribution %in% names(registry))
    ) {

        .anon_error(

            message = "Unknown statistical distribution or generation mechanism.",

            code = "ANON-M408"
        )

    }

    distribution
}


###### 16.3. Retrieve Distribution Definition ####

.anon_distribution_definition = function(
    distribution,
    registry = .anon_distribution_registry()
) {

    distribution = .anon_validate_distribution(

        distribution = distribution,

        registry = registry
    )

    registry[[distribution]]
}


###### 16.4. Retrieve Distribution Support ####

.anon_distribution_support = function(
    distribution
) {

    .anon_distribution_definition(
        distribution
    )$support
}


###### 16.5. Retrieve Distribution Parameters ####

.anon_distribution_parameters = function(
    distribution
) {

    .anon_distribution_definition(
        distribution
    )$parameters
}


###### 16.6. Supported Distribution Names ####

.anon_supported_distributions = function(
    type = NULL,
    family = NULL
) {

    registry = .anon_distribution_registry()

    if (!is.null(type)) {

        if (

            !is.character(type) ||

            length(type) != 1L ||

            is.na(type) ||

            !(type %in%
                .anon_supported_types(
                    include_unknown = TRUE
                ))
        ) {

            .anon_error(

                message = "Invalid statistical type filter.",

                code = "ANON-M409"
            )

        }

        keep = vapply(

            registry,

            function(x) {

                type %in% x$supported_types

            },

            logical(1)
        )

        registry = registry[keep]

    }

    if (!is.null(family)) {

        family = .anon_validate_choice(

            value = family,

            choices = .anon_distribution_families(),

            argument = "family"
        )

        keep = vapply(

            registry,

            function(x) {

                identical(
                    x$family,
                    family
                )

            },

            logical(1)
        )

        registry = registry[keep]

    }

    names(registry)
}


#### 17. Distribution Registry Tables ####

.anon_distribution_registry_table = function() {

    registry = .anon_distribution_registry()

    rows = lapply(

        registry,

        function(x) {

            data.frame(

                distribution = x$name,

                family = x$family,

                support = x$support,

                mechanism = x$mechanism,

                parameters = paste(
                    x$parameters,
                    collapse = ", "
                ),

                supported_types = paste(
                    x$supported_types,
                    collapse = ", "
                ),

                minimum_observations =
                    x$minimum_observations,

                requires_bounds =
                    x$requires_bounds,

                estimation_available =
                    x$estimation_available,

                generation_available =
                    x$generation_available,

                differential_privacy_available =
                    x$differential_privacy_available,

                description = x$description,

                stringsAsFactors = FALSE
            )
        }
    )

    result = do.call(
        rbind,
        rows
    )

    rownames(result) = NULL

    result
}


#### 18. Distribution Availability ####

.anon_distribution_availability = function(
    distribution = NULL
) {

    if (is.null(distribution)) {

        result = .anon_distribution_registry_table()

        return(

            result[

                ,

                c(
                    "distribution",
                    "estimation_available",
                    "generation_available",
                    "differential_privacy_available"
                ),

                drop = FALSE
            ]
        )

    }

    definition = .anon_distribution_definition(
        distribution
    )

    list(

        distribution = definition$name,

        estimation_available =
            definition$estimation_available,

        generation_available =
            definition$generation_available,

        differential_privacy_available =
            definition$differential_privacy_available
    )
}


#### 19. Distribution Diagnostic Configuration ####

.anon_distribution_config = function(
    dispersion_tolerance = 0.20,
    zero_excess_tolerance = 0.05,
    minimum_observations = 10L
) {

    dispersion_tolerance = .anon_validate_numeric(

        value = dispersion_tolerance,

        argument = "dispersion_tolerance",

        minimum = 0,

        finite = TRUE
    )

    zero_excess_tolerance = .anon_validate_probability(

        value = zero_excess_tolerance,

        argument = "zero_excess_tolerance"
    )

    minimum_observations = .anon_validate_numeric(

        value = minimum_observations,

        argument = "minimum_observations",

        minimum = 1,

        maximum = .Machine$integer.max,

        integer = TRUE
    )

    list(

        dispersion_tolerance =
            dispersion_tolerance,

        zero_excess_tolerance =
            zero_excess_tolerance,

        minimum_observations =
            as.integer(minimum_observations)
    )
}


#### 20. Variable Profile Validation ####

.anon_validate_distribution_profile = function(
    profile
) {

    required = c(

        "variable",

        "type",

        "profiled_as",

        "characteristics",

        "profile",

        "local_only"
    )

    if (

        !inherits(
            profile,
            "anonymiser_variable_profile"
        ) ||

        !is.list(profile) ||

        !all(required %in% names(profile)) ||

        !is.list(profile$profile) ||

        !is.list(profile$characteristics)
    ) {

        .anon_error(

            message = "Invalid statistical profile for distribution diagnostics.",

            code = "ANON-M410"
        )

    }

    supported = .anon_supported_types(
        include_unknown = TRUE
    )

    if (

        length(profile$type) != 1L ||

        length(profile$profiled_as) != 1L ||

        !(profile$type %in% supported) ||

        !(profile$profiled_as %in% supported)
    ) {

        .anon_error(

            message = "Invalid statistical profile classification.",

            code = "ANON-M410"
        )

    }

    invisible(TRUE)
}


#### 21. Distribution Diagnostic Context ####

.anon_distribution_context = function(
    profile,
    config = .anon_distribution_config()
) {

    .anon_validate_distribution_profile(
        profile
    )

    characteristics = profile$characteristics

    details = profile$profile

    numerical = details$numeric

    categorical = details$categorical

    count = details$count

    proportion = details$proportion


    ###### 21.1. Available Observations ####

    n_available = if (!is.null(numerical)) {

        numerical$counts$n_finite

    } else {

        characteristics$n_observed

    }


    ###### 21.2. Numerical Support ####

    support = if (!is.null(numerical)) {

        numerical$support

    } else {

        NULL

    }


    ###### 21.3. Count Dispersion ####

    dispersion_ratio = if (!is.null(count)) {

        count$dispersion_ratio

    } else {

        NA_real_

    }

    dispersion = "undetermined"

    if (

        length(dispersion_ratio) == 1L &&

        is.finite(dispersion_ratio)
    ) {

        lower = 1 - config$dispersion_tolerance

        upper = 1 + config$dispersion_tolerance

        dispersion = if (dispersion_ratio < lower) {

            "underdispersed"

        } else if (dispersion_ratio > upper) {

            "overdispersed"

        } else {

            "approximately_equidispersed"

        }

    }


    ###### 21.4. Excess-Zero Diagnostics ####

    zero_excess = if (!is.null(count)) {

        count$zero_probability_difference

    } else {

        NA_real_

    }

    excess_zero_candidate = (

        length(zero_excess) == 1L &&

        is.finite(zero_excess) &&

        zero_excess > config$zero_excess_tolerance
    )


    ###### 21.5. Proportion Boundaries ####

    n_zero = if (!is.null(proportion)) {

        proportion$n_zero

    } else if (!is.null(support)) {

        support$n_zero

    } else {

        NA_integer_

    }

    n_one = if (!is.null(proportion)) {

        proportion$n_one

    } else {

        NA_integer_

    }

    n_interior = if (!is.null(proportion)) {

        proportion$n_interior

    } else {

        NA_integer_

    }


    ###### 21.6. Category Information ####

    n_categories = if (!is.null(categorical)) {

        categorical$categories$n_categories

    } else {

        NA_integer_

    }

    n_observed_categories = if (!is.null(categorical)) {

        categorical$categories$n_observed

    } else {

        NA_integer_

    }


    ###### 21.7. Construct Diagnostic Context ####

    list(

        variable = profile$variable,

        type = profile$type,

        profiled_as = profile$profiled_as,

        potential_identifier =
            isTRUE(profile$potential_identifier),

        n = characteristics$n,

        n_observed = characteristics$n_observed,

        n_available = n_available,

        n_missing = characteristics$n_missing,

        all_missing =
            isTRUE(characteristics$all_missing),

        constant =
            isTRUE(characteristics$constant),

        has_infinite =
            isTRUE(characteristics$has_infinite),

        small_sample = (
            n_available < config$minimum_observations
        ),

        numeric_available =
            !is.null(numerical),

        categorical_available =
            !is.null(categorical),

        support = support,

        shape = if (!is.null(numerical)) {

            numerical$shape

        } else {

            NULL

        },

        dispersion_ratio = dispersion_ratio,

        dispersion = dispersion,

        zero_excess = zero_excess,

        excess_zero_candidate =
            excess_zero_candidate,

        n_zero = n_zero,

        n_one = n_one,

        n_interior = n_interior,

        n_categories = n_categories,

        n_observed_categories =
            n_observed_categories,

        binary_mapping_available =
            isTRUE(
                details$binary$outcome_mapping_available
            ),

        discrete_frequencies_available =
            isTRUE(
                details$discrete$frequencies_available
            )
    )
}


#### 22. Compatibility Result Construction ####

.anon_compatibility_result = function(
    definition,
    status,
    reasons = character(0),
    requirements = character(0),
    notes = character(0)
) {

    status = .anon_validate_choice(

        value = status,

        choices = .anon_compatibility_statuses(),

        argument = "status"
    )

    list(

        distribution = definition$name,

        family = definition$family,

        support = definition$support,

        mechanism = definition$mechanism,

        status = status,

        candidate = status %in% c(
            "compatible",
            "conditional"
        ),

        reasons = unique(reasons),

        requirements = unique(requirements),

        notes = unique(notes),

        estimation_available =
            definition$estimation_available,

        generation_available =
            definition$generation_available,

        differential_privacy_available =
            definition$differential_privacy_available
    )
}


#### 23. Special-Case Distribution Compatibility ####

.anon_special_compatibility = function(
    definition,
    context
) {

    distribution = definition$name


    ###### 23.1. Entirely Missing Variables ####

    if (distribution == "all_missing") {

        if (context$all_missing) {

            return(

                .anon_compatibility_result(

                    definition = definition,

                    status = "compatible",

                    reasons = "all_observations_missing"
                )
            )

        }

        return(

            .anon_compatibility_result(

                definition = definition,

                status = "incompatible",

                reasons = "observed_values_present"
            )
        )

    }


    ###### 23.2. Entirely Missing Source ####

    if (context$all_missing) {

        return(

            .anon_compatibility_result(

                definition = definition,

                status = "insufficient_information",

                reasons = "no_observed_values"
            )
        )

    }


    ###### 23.3. Protected Identifiers ####

    if (context$profiled_as == "identifier") {

        if (distribution == "synthetic_id") {

            return(

                .anon_compatibility_result(

                    definition = definition,

                    status = "conditional",

                    reasons = "protected_identifier_profile",

                    requirements = c(

                        "identifier_role_review",

                        "synthetic_identifier_design"
                    )
                )
            )

        }

        return(

            .anon_compatibility_result(

                definition = definition,

                status = "incompatible",

                reasons = "protected_identifier_profile"
            )
        )

    }


    ###### 23.4. Synthetic Identifier Mechanism ####

    if (distribution == "synthetic_id") {

        return(

            .anon_compatibility_result(

                definition = definition,

                status = "incompatible",

                reasons = "variable_not_profiled_as_identifier"
            )
        )

    }


    ###### 23.5. Text Variables ####

    if (context$profiled_as == "text") {

        if (distribution == "synthetic_placeholder") {

            return(

                .anon_compatibility_result(

                    definition = definition,

                    status = "conditional",

                    reasons = "structural_text_profile_available",

                    requirements = "safe_placeholder_design"
                )
            )

        }

        return(

            .anon_compatibility_result(

                definition = definition,

                status = "incompatible",

                reasons = "raw_text_generation_not_supported"
            )
        )

    }


    ###### 23.6. Constant Variables ####

    if (distribution == "constant") {

        if (

            context$constant &&

            context$n_available > 0L &&

            !context$has_infinite &&

            context$profiled_as %in%
                definition$supported_types
        ) {

            return(

                .anon_compatibility_result(

                    definition = definition,

                    status = "conditional",

                    reasons = "constant_observed_values",

                    requirements = "constant_value_privacy_review"
                )
            )

        }

        return(

            .anon_compatibility_result(

                definition = definition,

                status = "incompatible",

                reasons = "nonconstant_or_unsupported_variable"
            )
        )

    }


    ###### 23.7. Degenerate Numerical Variables ####

    if (

        context$constant &&

        context$numeric_available &&

        context$profiled_as %in% c(

            "continuous",

            "discrete",

            "count",

            "proportion",

            "date",

            "datetime",

            "duration"
        )
    ) {

        return(

            .anon_compatibility_result(

                definition = definition,

                status = "conditional",

                reasons = "degenerate_observed_distribution",

                requirements = "degenerate_distribution_handling"
            )
        )

    }

    NULL
}


#### 24. General Support Compatibility ####

.anon_check_distribution_support = function(
    definition,
    context
) {

    support = definition$support

    observed = context$support


    ###### 24.1. Numerical Support Requirements ####

    numeric_supports = c(

        "real",

        "strictly_positive",

        "bounded",

        "open_unit_interval",

        "closed_unit_interval",

        "integer",

        "non_negative_integer",

        "bounded_integer",

        "temporal"
    )

    if (

        support %in% numeric_supports &&

        is.null(observed)
    ) {

        return(

            .anon_compatibility_result(

                definition = definition,

                status = "insufficient_information",

                reasons = "numerical_support_unavailable"
            )
        )

    }


    ###### 24.2. Strictly Positive Support ####

    if (

        support == "strictly_positive" &&

        !isTRUE(observed$positive)
    ) {

        return(

            .anon_compatibility_result(

                definition = definition,

                status = "incompatible",

                reasons = "nonpositive_observations_present"
            )
        )

    }


    ###### 24.3. Open Unit Interval ####

    if (support == "open_unit_interval") {

        if (

            !isTRUE(observed$bounded_01) ||

            !isTRUE(observed$minimum > 0) ||

            !isTRUE(observed$maximum < 1)
        ) {

            return(

                .anon_compatibility_result(

                    definition = definition,

                    status = "incompatible",

                    reasons = "observations_outside_open_unit_interval"
                )
            )

        }

    }


    ###### 24.4. Closed Unit Interval ####

    if (

        support == "closed_unit_interval" &&

        !isTRUE(observed$bounded_01)
    ) {

        return(

            .anon_compatibility_result(

                definition = definition,

                status = "incompatible",

                reasons = "observations_outside_closed_unit_interval"
            )
        )

    }


    ###### 24.5. Integer Support ####

    if (

        support %in% c(

            "integer",

            "non_negative_integer",

            "bounded_integer"
        ) &&

        !isTRUE(observed$integer_valued)
    ) {

        return(

            .anon_compatibility_result(

                definition = definition,

                status = "incompatible",

                reasons = "noninteger_observations_present"
            )
        )

    }


    ###### 24.6. Non-Negative Integer Support ####

    if (

        (
            support == "non_negative_integer" ||

            definition$name == "binomial"
        ) &&

        !isTRUE(observed$non_negative)
    ) {

        return(

            .anon_compatibility_result(

                definition = definition,

                status = "incompatible",

                reasons = "negative_observations_present"
            )
        )

    }

    NULL
}


#### 25. Distribution-Specific Compatibility ####

.anon_distribution_specific_checks = function(
    definition,
    context
) {

    distribution = definition$name

    requirements = character(0)

    notes = character(0)

    reasons = character(0)


    ###### 25.1. Unbounded Numerical Distributions ####

    if (

        definition$support == "real" &&

        isTRUE(context$support$non_negative)
    ) {

        requirements = c(

            requirements,

            "nonnegative_support_review"
        )

        notes = c(

            notes,

            "Unrestricted generation may produce negative values."
        )

    }


    ###### 25.2. Bounds and Trial Counts ####

    if (definition$requires_bounds) {

        requirements = c(

            requirements,

            "generation_bounds_review"
        )

        if (distribution == "transformed_beta") {

            requirements = c(

                requirements,

                "strict_interior_bounds"
            )

        }

        if (distribution == "binomial") {

            requirements = c(

                requirements,

                "known_binomial_trial_count"
            )

        }

    }


    ###### 25.3. Empirical Discrete Distribution ####

    if (

        distribution == "empirical_discrete" &&

        !context$discrete_frequencies_available
    ) {

        requirements = c(

            requirements,

            "discrete_frequency_table_required"
        )

    }

    if (distribution == "empirical_discrete") {

        requirements = c(

            requirements,

            "empirical_support_privacy_review"
        )

    }


    ###### 25.4. Count Dispersion ####

    if (

        distribution == "poisson" &&

        context$dispersion %in% c(

            "underdispersed",

            "overdispersed"
        )
    ) {

        notes = c(

            notes,

            paste0(

                "Observed dispersion: ",

                context$dispersion,

                "."
            )
        )

    }

    if (distribution == "negative_binomial") {

        if (context$dispersion == "overdispersed") {

            reasons = c(

                reasons,

                "observed_overdispersion"
            )

        } else {

            notes = c(

                notes,

                paste0(

                    "Observed dispersion does not provide ",

                    "clear preliminary support for a ",

                    "negative binomial model."
                )
            )

        }

    }


    ###### 25.5. Zero-Heavy Count Models ####

    if (definition$family == "zero_heavy_count") {

        if (

            is.na(context$n_zero) ||

            context$n_zero == 0L ||

            context$n_zero == context$n_available
        ) {

            return(

                .anon_compatibility_result(

                    definition = definition,

                    status = "incompatible",

                    reasons = "zero_and_positive_components_required"
                )
            )

        }

        requirements = c(

            requirements,

            "zero_component_identifiability_review"
        )

        if (context$excess_zero_candidate) {

            reasons = c(

                reasons,

                "observed_excess_zero_candidate"
            )

        } else {

            notes = c(

                notes,

                "No substantial excess-zero signal under the preliminary threshold."
            )

        }

    }


    ###### 25.6. Binary Outcome Mapping ####

    if (

        definition$family == "binary" &&

        !context$binary_mapping_available
    ) {

        requirements = c(

            requirements,

            "binary_outcome_mapping_required"
        )

    }


    ###### 25.7. Bayesian Model Configuration ####

    if (definition$mechanism == "bayesian") {

        requirements = c(

            requirements,

            "prior_specification"
        )

    }


    ###### 25.8. Ordinal Latent Models ####

    if (distribution == "latent_normal") {

        if (

            is.na(context$n_observed_categories) ||

            context$n_observed_categories < 2L
        ) {

            return(

                .anon_compatibility_result(

                    definition = definition,

                    status = "insufficient_information",

                    reasons = "insufficient_observed_ordinal_categories"
                )
            )

        }

        requirements = c(

            requirements,

            "latent_threshold_identification"
        )

    }


    ###### 25.9. Proportion Mixture Models ####

    if (definition$family == "proportion_mixture") {

        if (

            is.na(context$n_zero) ||

            is.na(context$n_one) ||

            is.na(context$n_interior)
        ) {

            return(

                .anon_compatibility_result(

                    definition = definition,

                    status = "insufficient_information",

                    reasons = "proportion_boundary_information_unavailable"
                )
            )

        }

        if (context$n_interior == 0L) {

            return(

                .anon_compatibility_result(

                    definition = definition,

                    status = "incompatible",

                    reasons = "no_interior_proportion_observations"
                )
            )

        }

        if (distribution == "zero_inflated_beta") {

            if (context$n_one > 0L) {

                return(

                    .anon_compatibility_result(

                        definition = definition,

                        status = "incompatible",

                        reasons = "unsupported_boundary_mass_at_one"
                    )
                )

            }

            if (context$n_zero == 0L) {

                return(

                    .anon_compatibility_result(

                        definition = definition,

                        status = "conditional",

                        reasons = "zero_component_not_observed",

                        requirements = "boundary_component_justification"
                    )
                )

            }

        }

        if (distribution == "one_inflated_beta") {

            if (context$n_zero > 0L) {

                return(

                    .anon_compatibility_result(

                        definition = definition,

                        status = "incompatible",

                        reasons = "unsupported_boundary_mass_at_zero"
                    )
                )

            }

            if (context$n_one == 0L) {

                return(

                    .anon_compatibility_result(

                        definition = definition,

                        status = "conditional",

                        reasons = "one_component_not_observed",

                        requirements = "boundary_component_justification"
                    )
                )

            }

        }

        if (distribution == "zero_one_inflated_beta") {

            if (

                context$n_zero == 0L ||

                context$n_one == 0L
            ) {

                requirements = c(

                    requirements,

                    "boundary_component_justification"
                )

            }

        }

        if (context$n_interior < 2L) {

            requirements = c(

                requirements,

                "additional_interior_information"
            )

        }

    }


    ###### 25.10. Temporal Generation ####

    if (definition$family == "temporal") {

        requirements = c(

            requirements,

            "temporal_precision_review",

            "temporal_support_review"
        )

    }


    ###### 25.11. Return Specific Diagnostics ####

    list(

        reasons = unique(reasons),

        requirements = unique(requirements),

        notes = unique(notes)
    )
}


#### 26. Main Distribution Compatibility Engine ####

.anon_distribution_compatibility = function(
    distribution,
    profile,
    config = .anon_distribution_config()
) {

    ###### 26.1. Retrieve Definition and Context ####

    definition = .anon_distribution_definition(
        distribution
    )

    context = .anon_distribution_context(

        profile = profile,

        config = config
    )


    ###### 26.2. Special-Case Compatibility ####

    special = .anon_special_compatibility(

        definition = definition,

        context = context
    )

    if (!is.null(special)) {

        return(special)

    }


    ###### 26.3. Statistical Type Compatibility ####

    if (

        !(context$profiled_as %in%
            definition$supported_types)
    ) {

        return(

            .anon_compatibility_result(

                definition = definition,

                status = "incompatible",

                reasons = "unsupported_statistical_type"
            )
        )

    }


    ###### 26.4. Available Observation Requirements ####

    if (

        context$n_available <
            definition$minimum_observations
    ) {

        return(

            .anon_compatibility_result(

                definition = definition,

                status = "insufficient_information",

                reasons = "minimum_observation_requirement_not_met"
            )
        )

    }


    ###### 26.5. Evaluate Support ####

    support_check = .anon_check_distribution_support(

        definition = definition,

        context = context
    )

    if (!is.null(support_check)) {

        return(support_check)

    }


    ###### 26.6. Distribution-Specific Checks ####

    specific = .anon_distribution_specific_checks(

        definition = definition,

        context = context
    )

    if (!is.null(specific$status)) {

        return(specific)

    }

    reasons = specific$reasons

    requirements = specific$requirements

    notes = specific$notes


    ###### 26.7. Infinite Observation Handling ####

    if (context$has_infinite) {

        requirements = c(

            requirements,

            "infinite_value_handling"
        )

    }


    ###### 26.8. Small-Sample Diagnostics ####

    if (context$small_sample) {

        notes = c(

            notes,

            "Limited sample size may reduce estimation reliability."
        )

    }


    ###### 26.9. Establish Compatibility Status ####

    if (length(requirements) > 0L) {

        status = "conditional"

    } else {

        status = "compatible"

    }

    if (length(reasons) == 0L) {

        reasons = "basic_type_and_support_requirements_met"

    }


    ###### 26.10. Construct Result ####

    .anon_compatibility_result(

        definition = definition,

        status = status,

        reasons = reasons,

        requirements = requirements,

        notes = notes
    )
}


#### 27. Distribution Compatibility Tables ####

.anon_compatibility_table = function(
    results
) {

    if (length(results) == 0L) {

        return(

            data.frame(

                distribution = character(0),

                family = character(0),

                support = character(0),

                mechanism = character(0),

                status = character(0),

                candidate = logical(0),

                reasons = character(0),

                requirements = character(0),

                notes = character(0),

                estimation_available = logical(0),

                generation_available = logical(0),

                differential_privacy_available = logical(0),

                stringsAsFactors = FALSE
            )
        )

    }

    rows = lapply(

        results,

        function(x) {

            data.frame(

                distribution = x$distribution,

                family = x$family,

                support = x$support,

                mechanism = x$mechanism,

                status = x$status,

                candidate = x$candidate,

                reasons = paste(

                    x$reasons,

                    collapse = "; "
                ),

                requirements = paste(

                    x$requirements,

                    collapse = "; "
                ),

                notes = paste(

                    x$notes,

                    collapse = "; "
                ),

                estimation_available =
                    x$estimation_available,

                generation_available =
                    x$generation_available,

                differential_privacy_available =
                    x$differential_privacy_available,

                stringsAsFactors = FALSE
            )
        }
    )

    result = do.call(
        rbind,
        rows
    )

    rownames(result) = NULL

    result
}


#### 28. Individual Variable Distribution Diagnostics ####

.anon_distribution_diagnostics = function(
    profile,
    distributions = NULL,
    config = .anon_distribution_config()
) {

    .anon_validate_distribution_profile(
        profile
    )


    ###### 28.1. Resolve Distribution Names ####

    if (is.null(distributions)) {

        distributions = .anon_supported_distributions()

    }

    if (

        !is.character(distributions) ||

        !is.null(dim(distributions)) ||

        anyNA(distributions)
    ) {

        .anon_error(

            message = "Invalid candidate distribution specification.",

            code = "ANON-M411"
        )

    }

    distributions = unique(
        unname(distributions)
    )

    for (distribution in distributions) {

        .anon_validate_distribution(
            distribution
        )

    }


    ###### 28.2. Evaluate Individual Distributions ####

    results = stats::setNames(

        lapply(

            distributions,

            function(distribution) {

                .anon_distribution_compatibility(

                    distribution = distribution,

                    profile = profile,

                    config = config
                )

            }
        ),

        distributions
    )


    ###### 28.3. Construct Compatibility Table ####

    table = .anon_compatibility_table(
        results
    )


    ###### 28.4. Extract Candidate Distributions ####

    candidates = table$distribution[
        table$candidate
    ]


    ###### 28.5. Construct Diagnostic Summary ####

    summary = list(

        total = nrow(table),

        compatible = sum(
            table$status == "compatible"
        ),

        conditional = sum(
            table$status == "conditional"
        ),

        incompatible = sum(
            table$status == "incompatible"
        ),

        insufficient_information = sum(
            table$status == "insufficient_information"
        ),

        candidates = length(candidates),

        estimation_available = sum(
            table$estimation_available &
                table$candidate
        ),

        generation_available = sum(
            table$generation_available &
                table$candidate
        )
    )


    ###### 28.6. Return Diagnostics ####

    structure(

        list(

            variable = profile$variable,

            type = profile$type,

            profiled_as = profile$profiled_as,

            candidates = candidates,

            table = table,

            details = results,

            summary = summary,

            configuration = config,

            metadata = list(

                status = "screened",

                local_only = TRUE,

                model_selected = FALSE,

                distribution_fitted = FALSE,

                differential_privacy = FALSE
            )
        ),

        class = c(

            "anonymiser_distribution_diagnostics",

            "list"
        )
    )
}


#### 29. Candidate Distribution Extraction ####

.anon_distribution_candidates = function(
    profile,
    include_conditional = TRUE,
    distributions = NULL,
    config = .anon_distribution_config()
) {

    include_conditional = .anon_validate_logical(

        value = include_conditional,

        argument = "include_conditional"
    )

    diagnostics = .anon_distribution_diagnostics(

        profile = profile,

        distributions = distributions,

        config = config
    )

    statuses = if (include_conditional) {

        c(

            "compatible",

            "conditional"
        )

    } else {

        "compatible"

    }

    diagnostics$table[

        diagnostics$table$status %in% statuses,

        ,

        drop = FALSE
    ]
}


#### 30. Dataset-Level Distribution Diagnostics ####

###### 30.1. Dataset Profile Validation ####

.anon_validate_distribution_dataset_profile = function(
    profile
) {

    if (

        !inherits(
            profile,
            "anonymiser_profile"
        ) ||

        !is.list(profile$profiles) ||

        length(profile$profiles) == 0L ||

        is.null(names(profile$profiles)) ||

        anyDuplicated(names(profile$profiles)) > 0L
    ) {

        .anon_error(

            message = "Invalid dataset profile for distribution diagnostics.",

            code = "ANON-M412"
        )

    }

    for (variable_profile in profile$profiles) {

        .anon_validate_distribution_profile(
            variable_profile
        )

    }

    invisible(TRUE)
}


###### 30.2. Dataset Diagnostic Table ####

.anon_distribution_dataset_table = function(
    diagnostics
) {

    rows = lapply(

        diagnostics,

        function(x) {

            data.frame(

                variable = x$variable,

                type = x$type,

                profiled_as = x$profiled_as,

                compatible =
                    x$summary$compatible,

                conditional =
                    x$summary$conditional,

                incompatible =
                    x$summary$incompatible,

                insufficient_information =
                    x$summary$insufficient_information,

                candidates =
                    x$summary$candidates,

                candidate_distributions = paste(

                    x$candidates,

                    collapse = ", "
                ),

                stringsAsFactors = FALSE
            )
        }
    )

    result = do.call(
        rbind,
        rows
    )

    rownames(result) = NULL

    result
}


###### 30.3. Complete Dataset Distribution Diagnostics ####

.anon_distribution_diagnostics_data = function(
    profile,
    config = .anon_distribution_config()
) {

    .anon_validate_distribution_dataset_profile(
        profile
    )

    diagnostics = lapply(

        profile$profiles,

        function(variable_profile) {

            .anon_distribution_diagnostics(

                profile = variable_profile,

                config = config
            )

        }
    )

    table = .anon_distribution_dataset_table(
        diagnostics
    )

    summary = list(

        total_variables = nrow(table),

        variables_with_candidates = sum(
            table$candidates > 0L
        ),

        variables_without_candidates = sum(
            table$candidates == 0L
        ),

        total_candidates = sum(
            table$candidates
        ),

        total_compatible = sum(
            table$compatible
        ),

        total_conditional = sum(
            table$conditional
        ),

        total_incompatible = sum(
            table$incompatible
        ),

        total_insufficient_information = sum(
            table$insufficient_information
        )
    )

    structure(

        list(

            diagnostics = diagnostics,

            table = table,

            summary = summary,

            configuration = config,

            metadata = list(

                status = "screened",

                local_only = TRUE,

                model_selection_performed = FALSE,

                distribution_fitting_performed = FALSE,

                generation_performed = FALSE,

                differential_privacy = FALSE,

                export_eligible = FALSE
            )
        ),

        class = c(

            "anonymiser_distribution_assessment",

            "list"
        )
    )
}