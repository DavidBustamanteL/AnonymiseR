#### 1. Public Utility Configuration ####

###### 1.1. Utility Configuration Validation ####

.anon_validate_public_utility = function(
    assess_utility = TRUE,
    variables = NULL,
    weights = NULL,
    allow_partial = TRUE
) {

    .anon_validate_logical(

        value = assess_utility,

        argument = "assess_utility"

    )

    .anon_validate_logical(

        value = allow_partial,

        argument = "utility_allow_partial"

    )

    if (!is.null(variables)) {

        if (
            !is.character(variables) ||
            length(variables) == 0L ||
            anyNA(variables) ||
            any(!nzchar(variables)) ||
            anyDuplicated(variables) > 0L
        ) {

            .anon_error(

                message = paste0(

                    "Utility variables must be supplied ",

                    "as unique non-empty variable names."

                ),

                code = "ANON-G013"

            )

        }

    }

    distribution_config =

        if (is.null(weights)) {

            .anon_utility_distribution_config(

                allow_partial_score = allow_partial

            )

        } else {

            .anon_utility_distribution_config(

                weights = weights,

                allow_partial_score = allow_partial

            )

        }

    list(

        requested = assess_utility,

        variables = variables,

        weights = distribution_config$weights,

        allow_partial = allow_partial,

        distribution_config = distribution_config

    )
}


###### 1.2. Utility Scope Validation ####

.anon_validate_public_utility_scope = function(
    configuration,
    selection
) {

    eligible = unique(

        c(

            selection$anonymise,

            selection$preserve

        )

    )

    requested = configuration$variables

    if (is.null(requested)) {

        requested = selection$anonymise

    }

    invalid = setdiff(

        requested,

        eligible

    )

    if (length(invalid) > 0L) {

        .anon_error(

            message = paste0(

                "Utility assessment variables must be ",

                "selected synthetic or preserved variables: ",

                paste(invalid, collapse = ", "),

                "."

            ),

            code = "ANON-G013"

        )

    }

    configuration$variables = requested

    configuration$scope = if (

        any(requested %in% selection$preserve)

    ) {

        "synthetic_and_preserved"

    } else {

        "synthetic"

    }

    configuration
}


#### 2. Public Utility Assessment Information ####

###### 2.1. Utility Score Availability ####

.anon_public_utility_score_available = function(
    overall
) {

    if (is.null(overall)) {

        return(FALSE)

    }

    score = overall$score

    is.numeric(score) &&

        length(score) == 1L &&

        is.finite(score) &&

        score >= 0 &&

        score <= 100
}


###### 2.2. Utility Assessment Diagnostics ####

.anon_public_utility_diagnostics = function(
    configuration,
    available = character(0),
    compared = character(0),
    unavailable_components = character(0),
    error_class = NULL,
    warning_count = 0L
) {

    requested = configuration$variables

    omitted = setdiff(

        requested,

        compared

    )

    coverage = if (length(requested) > 0L) {

        length(compared) /

            length(requested)

    } else {

        0

    }

    list(

        requested = requested,

        available = available,

        compared = compared,

        omitted = omitted,

        n_requested = length(requested),

        n_available = length(available),

        n_compared = length(compared),

        variable_coverage = coverage,

        scope = configuration$scope,

        unavailable_components = unavailable_components,

        error_class = error_class,

        warning_count = warning_count,

        local_only = TRUE,

        original_records_retained = FALSE,

        fitted_models_retained = FALSE,

        privacy_guaranteed = FALSE

    )
}


###### 2.3. Compared Utility Variables ####

.anon_public_utility_compared_variables = function(
    assessment,
    requested
) {

    variables = assessment$univariate$variables

    if (
        !is.data.frame(variables) ||
        !all(
            c("variable", "status") %in%
                names(variables)
        )
    ) {

        return(character(0))

    }

    compared = as.character(

        variables$variable[

            which(variables$status == "compared")

        ]

    )

    intersect(

        requested,

        compared

    )
}


###### 2.4. Unavailable Utility Components ####

.anon_public_utility_unavailable_components = function(
    overall
) {

    components = overall$components

    if (
        !is.data.frame(components) ||
        !all(
            c("component", "available") %in%
                names(components)
        )
    ) {

        return(

            c(

                "distributional",

                "dependence",

                "missingness",

                "missing_dependence"

            )

        )

    }

    unavailable =

        is.na(components$available) |

        !components$available

    as.character(

        components$component[unavailable]

    )
}


#### 3. Public Statistical Utility Execution ####

###### 3.1. Utility Assessment Execution ####

.anon_execute_public_statistical_utility = function(
    original,
    synthetic,
    configuration,
    types = NULL,
    seed = NULL
) {

    utility = .anon_create_utility()

    utility$requested = configuration$requested

    utility$configuration = configuration

    utility$diagnostics =

        .anon_public_utility_diagnostics(

            configuration = configuration

        )

    if (!configuration$requested) {

        utility$status = "disabled"

        return(utility)

    }

    if (
        !is.data.frame(synthetic) ||
        nrow(synthetic) == 0L
    ) {

        utility$status = "unavailable"

        return(utility)

    }

    available = intersect(

        configuration$variables,

        intersect(

            names(original),

            names(synthetic)

        )

    )

    utility$diagnostics =

        .anon_public_utility_diagnostics(

            configuration = configuration,

            available = available

        )

    if (length(available) == 0L) {

        utility$status = "unavailable"

        return(utility)

    }

    original_scope = original[

        ,

        available,

        drop = FALSE

    ]

    synthetic_scope = synthetic[

        ,

        available,

        drop = FALSE

    ]

    scoped_types = types

    if (!is.null(scoped_types)) {

        scoped_types = scoped_types[

            intersect(

                names(scoped_types),

                available

            )

        ]

        if (length(scoped_types) == 0L) {

            scoped_types = NULL

        }

    }

    warning_count = 0L

    assessment = tryCatch(

        .anon_with_public_generation_rng(

            seed = seed,

            fun = function() {

                withCallingHandlers(

                    .anon_assess_statistical_utility(

                        original = original_scope,

                        synthetic = synthetic_scope,

                        variables = available,

                        types = scoped_types,

                        distribution_config =

                            configuration$distribution_config

                    ),

                    warning = function(condition) {

                        warning_count <<-

                            warning_count + 1L

                        invokeRestart("muffleWarning")

                    }

                )

            }

        ),

        error = function(condition) {

            condition

        }

    )

    if (inherits(assessment, "error")) {

        utility$status = "failed"

        utility$diagnostics =

            .anon_public_utility_diagnostics(

                configuration = configuration,

                available = available,

                error_class = class(assessment),

                warning_count = warning_count

            )

        return(utility)

    }

    .anon_complete_public_statistical_utility(

        utility = utility,

        assessment = assessment,

        configuration = configuration,

        available = available,

        warning_count = warning_count

    )
}


###### 3.2. Utility Assessment Completion ####

.anon_complete_public_statistical_utility = function(
    utility,
    assessment,
    configuration,
    available,
    warning_count = 0L
) {

    compared = .anon_public_utility_compared_variables(

        assessment = assessment,

        requested = configuration$variables

    )

    overall = assessment$overall

    unavailable_components =

        .anon_public_utility_unavailable_components(

            overall

        )

    scope_complete =

        length(configuration$variables) > 0L &&

        setequal(

            configuration$variables,

            compared

        )

    utility$diagnostics =

        .anon_public_utility_diagnostics(

            configuration = configuration,

            available = available,

            compared = compared,

            unavailable_components =

                unavailable_components,

            warning_count = warning_count

        )

    utility$diagnostics$scope_complete = scope_complete

    utility$diagnostics$engine_score_status =

        overall$status

    if (
        !scope_complete &&
        !is.null(overall)
    ) {

        if (

            configuration$allow_partial &&

            .anon_public_utility_score_available(overall)

        ) {

            overall$status = "partial"

        } else {

            overall$status = "unavailable"

            overall$score = NA_real_

        }

    }

    utility$performed = TRUE

    utility$univariate = assessment$univariate

    utility$distributional = assessment$distributional

    utility$multivariate = assessment$multivariate

    utility$dependence = assessment$multivariate$pairwise

    utility$missingness = assessment$univariate$missingness

    utility$missing_dependence = assessment$missing_dependence

    utility$summary = assessment$summary

    utility$assessment = assessment$assessment

    utility$privacy = assessment$privacy

    utility$overall = overall

    utility$assessment_complete =

        scope_complete &&

        identical(overall$status, "complete") &&

        .anon_public_utility_score_available(overall)

    utility$assessment$overall_score_available =

        .anon_public_utility_score_available(overall)

    utility$status = if (utility$assessment_complete) {

        "assessed"

    } else if (

        length(compared) > 0L ||

        .anon_public_utility_score_available(overall)

    ) {

        "partially_assessed"

    } else {

        "unavailable"

    }

    utility
}


#### 4. Public Utility Metadata Integration ####

###### 4.1. Generation Utility Metadata ####

.anon_integrate_public_utility_generation = function(
    generation,
    utility
) {

    generation$utility$performed =

        isTRUE(utility$performed)

    generation$utility$status =

        utility$status

    generation$utility$univariate_assessed =

        isTRUE(

            utility$assessment$univariate_assessed

        )

    generation$utility$distributional_assessed =

        isTRUE(

            utility$assessment$distributional_assessed

        )

    generation$utility$multivariate_assessed =

        isTRUE(

            utility$assessment$multivariate_assessed

        )

    generation$utility$missingness_assessed =

        is.data.frame(utility$missingness) &&

        nrow(utility$missingness) > 0L

    generation$utility$missing_dependence_assessed =

        isTRUE(

            utility$assessment$missing_dependence_assessed

        )

    generation$utility$analytical_assessed = FALSE

    generation$utility$overall_score_available =

        .anon_public_utility_score_available(

            utility$overall

        )

    generation$utility$assessment_complete =

        isTRUE(utility$assessment_complete)

    generation$utility$diagnostics =

        utility$diagnostics

    generation$utility$local_only = TRUE

    generation
}


###### 4.2. Public Utility Processing Metadata ####

.anon_update_public_utility_metadata = function(
    metadata,
    utility
) {

    metadata$utility_assessment_complete =

        isTRUE(utility$assessment_complete)

    metadata$utility_assessment_performed =

        isTRUE(utility$performed)

    metadata$utility_status =

        utility$status

    metadata$utility_score_available =

        .anon_public_utility_score_available(

            utility$overall

        )

    metadata$utility_score = if (

        metadata$utility_score_available

    ) {

        utility$overall$score

    } else {

        NA_real_

    }

    metadata$utility_score_status = if (

        is.null(utility$overall)

    ) {

        "unavailable"

    } else {

        utility$overall$status

    }

    metadata$utility_variable_coverage =

        utility$diagnostics$variable_coverage

    metadata$utility_scope =

        utility$diagnostics$scope

    metadata
}


#### 5. Public Utility Integrity Validation ####

.anon_validate_public_utility_result = function(
    object
) {

    utility = object$utility

    metadata = object$metadata

    generation = object$generation$utility

    valid =

        is.list(utility) &&

        is.list(metadata) &&

        is.list(generation)

    if (!valid) {

        return(FALSE)

    }

    score_available =

        .anon_public_utility_score_available(

            utility$overall

        )

    valid =

        utility$status %in% c(

            "not_assessed",

            "disabled",

            "assessed",

            "partially_assessed",

            "unavailable",

            "failed"

        ) &&

        identical(

            utility$assessment_complete,

            metadata$utility_assessment_complete

        ) &&

        identical(

            utility$performed,

            generation$performed

        ) &&

        identical(

            utility$status,

            metadata$utility_status

        ) &&

        identical(

            utility$status,

            generation$status

        ) &&

        identical(

            score_available,

            metadata$utility_score_available

        ) &&

        identical(

            score_available,

            generation$overall_score_available

        )

    if (is.null(object$data)) {

        valid = valid &&

            !isTRUE(utility$performed) &&

            !isTRUE(utility$assessment_complete) &&

            !score_available

    }

    if (isTRUE(utility$assessment_complete)) {

        valid = valid &&

            isTRUE(utility$performed) &&

            identical(utility$status, "assessed") &&

            identical(utility$overall$status, "complete") &&

            isTRUE(utility$diagnostics$scope_complete) &&

            score_available

    }

    if (score_available) {

        valid = valid &&

            isTRUE(utility$performed) &&

            isTRUE(

                all.equal(

                    metadata$utility_score,

                    utility$overall$score

                )

            )

    }

    if (identical(utility$status, "disabled")) {

        valid = valid &&

            !isTRUE(utility$performed) &&

            !isTRUE(utility$assessment_complete) &&

            !score_available

    }

    isTRUE(valid)
}