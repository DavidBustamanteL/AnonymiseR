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


#### 6. Public Analytical Utility Configuration ####

###### 6.1. Analytical Model Validation ####

.anon_validate_public_analytical_models = function(
    models = NULL
) {

    if (
        is.null(models) ||
        identical(models, list())
    ) {

        return(list())

    }

    if (
        !is.list(models) ||
        is.null(names(models)) ||
        anyNA(names(models)) ||
        any(!nzchar(names(models))) ||
        anyDuplicated(names(models)) > 0L
    ) {

        .anon_error(

            message = paste0(

                "Utility models must be supplied ",

                "as a uniquely named list."

            ),

            code = "ANON-G013"

        )

    }

    supported = c(

        "lm",

        "logit",

        "probit"

    )

    validated = lapply(

        names(models),

        function(name) {

            specification = models[[name]]

            if (
                !is.list(specification) ||
                !all(
                    c("formula", "model") %in%
                        names(specification)
                ) ||
                any(
                    !names(specification) %in%
                        c("formula", "model")
                )
            ) {

                .anon_error(

                    message = paste0(

                        "Invalid analytical model specification: ",

                        name,

                        "."

                    ),

                    code = "ANON-G013"

                )

            }

            formula = specification$formula

            model = specification$model

            if (
                !inherits(formula, "formula") ||
                length(formula) != 3L
            ) {

                .anon_error(

                    message = paste0(

                        "Analytical model '",

                        name,

                        "' requires a two-sided formula."

                    ),

                    code = "ANON-G013"

                )

            }

            if (
                !is.character(model) ||
                length(model) != 1L ||
                is.na(model) ||
                !model %in% supported
            ) {

                .anon_error(

                    message = paste0(

                        "Unsupported analytical model: ",

                        name,

                        "."

                    ),

                    code = "ANON-G013"

                )

            }

            variables = all.vars(formula)

            if (
                length(variables) == 0L ||
                "." %in% variables
            ) {

                .anon_error(

                    message = paste0(

                        "Analytical model variables must ",

                        "be specified explicitly."

                    ),

                    code = "ANON-G013"

                )

            }

            environment(formula) = asNamespace("stats")

            list(

                formula = formula,

                model = model

            )

        }

    )

    names(validated) = names(models)

    validated
}


###### 6.2. Analytical Configuration Validation ####

.anon_validate_public_analytical_utility = function(
    models = NULL,
    config = list()
) {

    models = .anon_validate_public_analytical_models(

        models

    )

    if (!is.list(config)) {

        .anon_error(

            message = paste0(

                "Analytical utility configuration ",

                "must be supplied as a named list."

            ),

            code = "ANON-G013"

        )

    }

    if (length(config) > 0L) {

        supported = c(

            "conf_level",

            "min_complete",

            "assess_prediction"

        )

        if (
            is.null(names(config)) ||
            anyNA(names(config)) ||
            any(!nzchar(names(config))) ||
            anyDuplicated(names(config)) > 0L ||
            any(!names(config) %in% supported)
        ) {

            .anon_error(

                message = paste0(

                    "Invalid analytical utility ",

                    "configuration arguments."

                ),

                code = "ANON-G013"

            )

        }

    }

    analytical_config = do.call(

        .anon_utility_analytical_config,

        config

    )

    list(

        requested = length(models) > 0L,

        models = models,

        config = analytical_config

    )
}


###### 6.3. Analytical Utility Scope Validation ####

.anon_validate_public_analytical_scope = function(
    configuration,
    selection
) {

    eligible = unique(

        c(

            selection$anonymise,

            selection$preserve

        )

    )

    for (name in names(configuration$models)) {

        variables = all.vars(

            configuration$models[[name]]$formula

        )

        invalid = setdiff(

            variables,

            eligible

        )

        if (length(invalid) > 0L) {

            .anon_error(

                message = paste0(

                    "Analytical model '",

                    name,

                    "' contains ineligible variables: ",

                    paste(invalid, collapse = ", "),

                    "."

                ),

                code = "ANON-G013"

            )

        }

    }

    configuration
}


###### 6.4. Analytical Specification Metadata ####

.anon_public_analytical_specifications = function(
    models
) {

    lapply(

        models,

        function(specification) {

            list(

                formula = paste(

                    deparse(specification$formula),

                    collapse = " "

                ),

                model = specification$model

            )

        }

    )
}


#### 7. Public Analytical Utility Execution ####

###### 7.1. Analytical Model Result Information ####

.anon_public_analytical_model_result = function(
    name,
    specification,
    status = "unavailable",
    reason = NULL
) {

    list(

        name = name,

        model = specification$model,

        formula = paste(

            deparse(specification$formula),

            collapse = " "

        ),

        variables = all.vars(

            specification$formula

        ),

        status = status,

        engine_status = NULL,

        reason = reason,

        sample = NULL,

        coefficients = NULL,

        prediction = NULL,

        n_coefficients = 0L,

        n_compared = 0L,

        coefficient_coverage = 0,

        warning_count = 0L,

        error_class = NULL,

        original_model_retained = FALSE,

        synthetic_model_retained = FALSE,

        original_records_retained = FALSE

    )
}


###### 7.2. Individual Analytical Model Execution ####

.anon_execute_public_analytical_model = function(
    name,
    specification,
    original,
    synthetic,
    config,
    seed = NULL
) {

    result = .anon_public_analytical_model_result(

        name = name,

        specification = specification

    )

    available = intersect(

        names(original),

        names(synthetic)

    )

    if (!all(result$variables %in% available)) {

        result$reason = "required_variables_unavailable"

        return(result)

    }

    models = setNames(

        list(specification),

        name

    )

    original_scope = original[

        ,

        result$variables,

        drop = FALSE

    ]

    synthetic_scope = synthetic[

        ,

        result$variables,

        drop = FALSE

    ]

    warning_count = 0L

    assessment = tryCatch(

        .anon_with_public_generation_rng(

            seed = seed,

            fun = function() {

                withCallingHandlers(

                    .anon_assess_analytical_utility(

                        original = original_scope,

                        synthetic = synthetic_scope,

                        models = models,

                        config = config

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

    result$warning_count = warning_count

    if (inherits(assessment, "error")) {

        result$status = "failed"

        result$reason = "analytical_engine_failure"

        result$error_class = class(assessment)

        return(result)

    }

    model_result = assessment$models[[name]]

    if (is.null(model_result)) {

        result$status = "failed"

        result$reason = "analytical_model_result_unavailable"

        return(result)

    }

    .anon_complete_public_analytical_model(

        result = result,

        assessment = model_result

    )
}


###### 7.3. Individual Analytical Model Completion ####

.anon_complete_public_analytical_model = function(
    result,
    assessment
) {

    result$engine_status = assessment$status

    result$sample = assessment$sample

    result$coefficients = assessment$coefficients

    result$prediction = assessment$prediction

    coefficients = result$coefficients

    if (
        !is.data.frame(coefficients) ||
        nrow(coefficients) == 0L ||
        !all(
            c(
                "original_estimate",
                "synthetic_estimate"
            ) %in% names(coefficients)
        )
    ) {

        engine_status = result$engine_status

        unavailable =

            is.character(engine_status) &&

            length(engine_status) == 1L &&

            !is.na(engine_status) &&

            grepl(

                "unavailable|insufficient|missing|unsupported",

                engine_status

            )

        result$status = if (unavailable) {

            "unavailable"

        } else {

            "failed"

        }

        result$reason = "no_comparable_coefficients"

        return(result)

    }

    compared =

        is.finite(coefficients$original_estimate) &

        is.finite(coefficients$synthetic_estimate)

    result$n_coefficients = nrow(coefficients)

    result$n_compared = sum(compared)

    result$coefficient_coverage =

        result$n_compared /

        result$n_coefficients

    result$status = if (

        result$n_compared == 0L

    ) {

        "failed"

    } else if (

        result$n_compared == result$n_coefficients

    ) {

        "compared"

    } else {

        "partially_compared"

    }

    if (!identical(result$status, "compared")) {

        result$reason = "incomplete_coefficient_comparison"

    }

    result
}


###### 7.4. Analytical Utility Summary ####

.anon_summarise_public_analytical_utility = function(
    models
) {

    if (length(models) == 0L) {

        return(

            list(

                n_requested = 0L,

                n_compared = 0L,

                n_partially_compared = 0L,

                n_unavailable = 0L,

                n_failed = 0L,

                model_coverage = 0,

                models = data.frame()

            )

        )

    }

    rows = lapply(

        models,

        function(result) {

            data.frame(

                name = result$name,

                model = result$model,

                status = result$status,

                n_coefficients = result$n_coefficients,

                n_compared = result$n_compared,

                coefficient_coverage =

                    result$coefficient_coverage,

                stringsAsFactors = FALSE

            )

        }

    )

    summary = do.call(

        rbind,

        rows

    )

    rownames(summary) = NULL

    n_compared = sum(

        summary$status == "compared"

    )

    n_partially_compared = sum(

        summary$status == "partially_compared"

    )

    list(

        n_requested = nrow(summary),

        n_compared = n_compared,

        n_partially_compared = n_partially_compared,

        n_unavailable = sum(

            summary$status == "unavailable"

        ),

        n_failed = sum(

            summary$status == "failed"

        ),

        model_coverage = (

            n_compared + n_partially_compared

        ) / nrow(summary),

        models = summary

    )
}


###### 7.5. Complete Analytical Utility Execution ####

.anon_execute_public_analytical_utility = function(
    original,
    synthetic,
    configuration,
    seed = NULL,
    backend_available = .anon_utility_econr_available()
) {

    if (!configuration$requested) {

        return(NULL)

    }

    data_available =

        is.data.frame(synthetic) &&

        nrow(synthetic) > 0L

    models = lapply(

        names(configuration$models),

        function(name) {

            specification = configuration$models[[name]]

            if (!backend_available) {

                return(

                    .anon_public_analytical_model_result(

                        name = name,

                        specification = specification,

                        reason = "econr_unavailable"

                    )

                )

            }

            if (!data_available) {

                return(

                    .anon_public_analytical_model_result(

                        name = name,

                        specification = specification,

                        reason = "synthetic_data_unavailable"

                    )

                )

            }

            .anon_execute_public_analytical_model(

                name = name,

                specification = specification,

                original = original,

                synthetic = synthetic,

                config = configuration$config,

                seed = seed

            )

        }

    )

    names(models) = names(configuration$models)

    summary = .anon_summarise_public_analytical_utility(

        models

    )

    performed =

        summary$n_compared > 0L ||

        summary$n_partially_compared > 0L

    complete =

        summary$n_requested > 0L &&

        summary$n_compared == summary$n_requested

    status = if (complete) {

        "assessed"

    } else if (performed) {

        "partially_assessed"

    } else if (

        summary$n_failed > 0L

    ) {

        "failed"

    } else {

        "unavailable"

    }

    list(

        status = status,

        requested = TRUE,

        performed = performed,

        assessment_complete = complete,

        backend = "EconR",

        backend_available = backend_available,

        models = models,

        summary = summary,

        configuration = configuration$config,

        privacy = list(

            local_only = TRUE,

            original_models_retained = FALSE,

            synthetic_models_retained = FALSE,

            original_records_retained = FALSE,

            privacy_guaranteed = FALSE

        ),

        limitations = c(

            paste0(

                "Econometric utility compares analytical ",

                "properties of original and synthetic data."

            ),

            paste0(

                "Synthetic-data inference does not replace ",

                "inference using the original dataset."

            ),

            paste0(

                "Econometric utility does not establish ",

                "disclosure protection or export eligibility."

            )

        )

    )
}


#### 8. Public Analytical Utility Metadata ####

###### 8.1. Generation Analytical Utility Metadata ####

.anon_integrate_public_analytical_generation = function(
    generation,
    analytical
) {

    requested = !is.null(analytical)

    generation$utility$analytical_requested = requested

    generation$utility$analytical_assessed =

        requested &&

        isTRUE(analytical$performed)

    generation$utility$analytical_assessment_complete =

        requested &&

        isTRUE(analytical$assessment_complete)

    generation$utility$analytical_status = if (requested) {

        analytical$status

    } else {

        "not_requested"

    }

    generation$utility$analytical_diagnostics =

        analytical$summary

    generation
}


###### 8.2. Analytical Utility Processing Metadata ####

.anon_update_public_analytical_metadata = function(
    metadata,
    analytical
) {

    requested = !is.null(analytical)

    metadata$analytical_utility_requested = requested

    metadata$analytical_utility_performed =

        requested &&

        isTRUE(analytical$performed)

    metadata$analytical_utility_complete =

        requested &&

        isTRUE(analytical$assessment_complete)

    metadata$analytical_utility_status = if (requested) {

        analytical$status

    } else {

        "not_requested"

    }

    metadata$analytical_models_requested = if (requested) {

        analytical$summary$n_requested

    } else {

        0L

    }

    metadata$analytical_models_compared = if (requested) {

        analytical$summary$n_compared

    } else {

        0L

    }

    metadata$analytical_models_failed = if (requested) {

        analytical$summary$n_failed

    } else {

        0L

    }

    metadata$analytical_model_coverage = if (requested) {

        analytical$summary$model_coverage

    } else {

        0

    }

    metadata
}


#### 9. Public Analytical Utility Integrity Validation ####

.anon_validate_public_analytical_result = function(
    object
) {

    analytical = object$utility$analytical

    generation = object$generation$utility

    metadata = object$metadata

    requested = !is.null(analytical)

    valid =

        identical(

            requested,

            generation$analytical_requested

        ) &&

        identical(

            requested,

            metadata$analytical_utility_requested

        )

    if (!requested) {

        return(

            isTRUE(valid) &&

            !isTRUE(generation$analytical_assessed) &&

            !isTRUE(metadata$analytical_utility_performed) &&

            identical(

                metadata$analytical_utility_status,

                "not_requested"

            )

        )

    }

    valid = valid &&

        analytical$status %in% c(

            "assessed",

            "partially_assessed",

            "failed",

            "unavailable"

        ) &&

        identical(

            analytical$status,

            generation$analytical_status

        ) &&

        identical(

            analytical$status,

            metadata$analytical_utility_status

        ) &&

        identical(

            analytical$performed,

            generation$analytical_assessed

        ) &&

        identical(

            analytical$performed,

            metadata$analytical_utility_performed

        ) &&

        identical(

            analytical$assessment_complete,

            metadata$analytical_utility_complete

        ) &&

        !isTRUE(

            analytical$privacy$original_models_retained

        ) &&

        !isTRUE(

            analytical$privacy$original_records_retained

        ) &&

        !isTRUE(

            analytical$privacy$synthetic_models_retained

        )

    if (is.null(object$data)) {

        valid = valid &&

            !isTRUE(analytical$performed) &&

            !isTRUE(analytical$assessment_complete)

    }

    if (isTRUE(analytical$assessment_complete)) {

        valid = valid &&

            isTRUE(analytical$performed) &&

            identical(analytical$status, "assessed") &&

            analytical$summary$n_requested ==

                analytical$summary$n_compared

    }

    isTRUE(valid)
}