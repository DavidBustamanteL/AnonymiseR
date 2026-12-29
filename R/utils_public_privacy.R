#### 1. Public Privacy Configuration ####

###### 1.1. Privacy Variable Validation ####

.anon_validate_public_privacy_variables = function(
    variables,
    argument
) {

    if (is.null(variables)) {

        return(NULL)

    }

    if (
        !is.character(variables) ||
        length(variables) == 0L ||
        anyNA(variables) ||
        any(!nzchar(variables)) ||
        anyDuplicated(variables) > 0L
    ) {

        .anon_error(

            message = paste0(

                "'", argument,

                "' must contain unique non-empty ",

                "variable names."

            ),

            code = "ANON-G013"

        )

    }

    variables
}


###### 1.2. Privacy Configuration Validation ####

.anon_validate_public_privacy_config = function(
    configuration,
    engine,
    argument
) {

    if (!is.list(configuration)) {

        .anon_error(

            message = paste0(

                "'", argument,

                "' must be supplied as a named list."

            ),

            code = "ANON-G013"

        )

    }

    if (length(configuration) > 0L) {

        supported = names(formals(engine))

        if (
            is.null(names(configuration)) ||
            anyNA(names(configuration)) ||
            any(!nzchar(names(configuration))) ||
            anyDuplicated(names(configuration)) > 0L ||
            any(!names(configuration) %in% supported)
        ) {

            .anon_error(

                message = paste0(

                    "Invalid configuration arguments in '",

                    argument,

                    "'."

                ),

                code = "ANON-G013"

            )

        }

    }

    do.call(

        engine,

        configuration

    )
}


###### 1.3. Complete Public Privacy Configuration ####

.anon_validate_public_privacy = function(
    assess_privacy = TRUE,
    quasi_identifiers = NULL,
    sensitive = NULL,
    record_config = list(),
    identity_config = list(),
    config = list()
) {

    .anon_validate_logical(

        value = assess_privacy,

        argument = "assess_privacy"

    )

    quasi_identifiers =

        .anon_validate_public_privacy_variables(

            variables = quasi_identifiers,

            argument = "quasi_identifiers"

        )

    sensitive =

        .anon_validate_public_privacy_variables(

            variables = sensitive,

            argument = "sensitive"

        )

    overlap = intersect(

        quasi_identifiers,

        sensitive

    )

    if (length(overlap) > 0L) {

        .anon_error(

            message = paste0(

                "Quasi-identifiers and sensitive attributes ",

                "must have distinct assessment roles: ",

                paste(overlap, collapse = ", "),

                "."

            ),

            code = "ANON-G013"

        )

    }

    record_config =

        .anon_validate_public_privacy_config(

            configuration = record_config,

            engine = .anon_disclosure_config,

            argument = "privacy_record_config"

        )

    identity_config =

        .anon_validate_public_privacy_config(

            configuration = identity_config,

            engine = .anon_identity_config,

            argument = "privacy_identity_config"

        )

    config =

        .anon_validate_public_privacy_config(

            configuration = config,

            engine = .anon_integrated_privacy_config,

            argument = "privacy_config"

        )

    list(

        requested = assess_privacy,

        quasi_identifiers = quasi_identifiers,

        sensitive = sensitive,

        record_config = record_config,

        identity_config = identity_config,

        config = config

    )
}


###### 1.4. Public Privacy Selection Validation ####

.anon_validate_public_privacy_selection = function(
    configuration,
    selection
) {

    eligible = selection$output

    requested = unique(

        c(

            configuration$quasi_identifiers,

            configuration$sensitive

        )

    )

    invalid = setdiff(

        requested,

        eligible

    )

    if (length(invalid) > 0L) {

        .anon_error(

            message = paste0(

                "Privacy assessment roles contain variables ",

                "outside the requested output: ",

                paste(invalid, collapse = ", "),

                "."

            ),

            code = "ANON-G013"

        )

    }

    configuration$variables = eligible

    configuration
}


#### 2. Public Privacy Assessment Scope ####

###### 2.1. Privacy Scope Resolution ####

.anon_resolve_public_privacy_scope = function(
    original,
    synthetic,
    selection,
    configuration
) {

    requested = configuration$variables

    available = if (is.data.frame(synthetic)) {

        intersect(

            requested,

            intersect(

                names(original),

                names(synthetic)

            )

        )

    } else {

        character(0)

    }

    quasi_identifiers = intersect(

        configuration$quasi_identifiers,

        available

    )

    sensitive = intersect(

        configuration$sensitive,

        available

    )

    preserved = intersect(

        selection$preserve,

        available

    )

    transformed = intersect(

        selection$transform,

        available

    )

    omitted = setdiff(

        requested,

        available

    )

    omitted_quasi_identifiers = setdiff(

        configuration$quasi_identifiers,

        available

    )

    omitted_sensitive = setdiff(

        configuration$sensitive,

        available

    )

    variable_coverage = if (

        length(requested) > 0L

    ) {

        length(available) /

            length(requested)

    } else {

        0

    }

    list(

        requested = requested,

        available = available,

        omitted = omitted,

        quasi_identifiers_requested =

            configuration$quasi_identifiers,

        quasi_identifiers = quasi_identifiers,

        quasi_identifiers_omitted =

            omitted_quasi_identifiers,

        sensitive_requested =

            configuration$sensitive,

        sensitive = sensitive,

        sensitive_omitted = omitted_sensitive,

        preserved = preserved,

        transformed = transformed,

        excluded = selection$exclude,

        n_requested = length(requested),

        n_available = length(available),

        variable_coverage = variable_coverage,

        roles_specified =

            length(configuration$quasi_identifiers) > 0L &&

            length(configuration$sensitive) > 0L,

        roles_complete =

            length(configuration$quasi_identifiers) > 0L &&

            length(configuration$sensitive) > 0L &&

            length(omitted_quasi_identifiers) == 0L &&

            length(omitted_sensitive) == 0L,

        output_scope_complete =

            length(requested) > 0L &&

            length(omitted) == 0L

    )
}


###### 2.2. Public Privacy Assessment Diagnostics ####

.anon_public_privacy_diagnostics = function(
    scope,
    error_class = NULL,
    warning_count = 0L
) {

    list(

        scope = scope,

        variable_coverage = scope$variable_coverage,

        omitted_variables = scope$omitted,

        error_class = error_class,

        warning_count = warning_count,

        local_only = TRUE,

        original_records_retained = FALSE,

        fitted_models_retained = FALSE,

        individual_matches_retained = FALSE,

        release_authorised = FALSE,

        privacy_guaranteed = FALSE

    )
}


#### 3. Public Integrated Privacy Execution ####

###### 3.1. Public Privacy Assessment Initialisation ####

.anon_create_public_privacy_assessment = function(
    preliminary,
    configuration,
    scope
) {

    privacy = preliminary

    privacy$status = "not_assessed"

    privacy$requested = configuration$requested

    privacy$performed = FALSE

    privacy$assessment_complete = FALSE

    privacy["integrated"] = list(NULL)

    privacy$configuration = configuration

    privacy$diagnostics =

        .anon_public_privacy_diagnostics(

            scope = scope

        )

    privacy$release_authorised = FALSE

    privacy
}


###### 3.2. Integrated Privacy Assessment Execution ####

.anon_execute_public_privacy = function(
    original,
    synthetic,
    preliminary,
    selection,
    configuration,
    types = NULL,
    seed = NULL
) {

    scope = .anon_resolve_public_privacy_scope(

        original = original,

        synthetic = synthetic,

        selection = selection,

        configuration = configuration

    )

    privacy = .anon_create_public_privacy_assessment(

        preliminary = preliminary,

        configuration = configuration,

        scope = scope

    )

    if (!configuration$requested) {

        privacy$status = "disabled"

        return(privacy)

    }

    if (
        !is.data.frame(synthetic) ||
        nrow(synthetic) == 0L ||
        length(scope$available) == 0L
    ) {

        privacy$status = "unavailable"

        return(privacy)

    }

    quasi_identifiers = scope$quasi_identifiers

    sensitive = scope$sensitive

    if (length(quasi_identifiers) == 0L) {

        quasi_identifiers = NULL

    }

    if (length(sensitive) == 0L) {

        sensitive = NULL

    }

    warning_count = 0L

    assessment = tryCatch(

        .anon_with_public_generation_rng(

            seed = seed,

            fun = function() {

                withCallingHandlers(

                    .anon_assess_integrated_privacy(

                        original = original,

                        synthetic = synthetic,

                        variables = scope$available,

                        quasi_identifiers = quasi_identifiers,

                        sensitive = sensitive,

                        preserved = scope$preserved,

                        types = types,

                        preliminary_warnings =

                            preliminary$warnings,

                        assess_utility = FALSE,

                        record_config =

                            configuration$record_config,

                        identity_config =

                            configuration$identity_config,

                        config = configuration$config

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

        privacy$status = "failed"

        privacy$diagnostics =

            .anon_public_privacy_diagnostics(

                scope = scope,

                error_class = class(assessment),

                warning_count = warning_count

            )

        return(privacy)

    }

    .anon_complete_public_privacy_assessment(

        privacy = privacy,

        assessment = assessment,

        scope = scope,

        warning_count = warning_count

    )
}


###### 3.3. Integrated Privacy Assessment Completion ####

.anon_complete_public_privacy_assessment = function(
    privacy,
    assessment,
    scope,
    warning_count = 0L
) {

    privacy$integrated = assessment

    privacy$diagnostics =

        .anon_public_privacy_diagnostics(

            scope = scope,

            warning_count = warning_count

        )

    privacy$diagnostics$engine_status =

        assessment$status

    privacy$performed =

        isTRUE(

            assessment$status %in% c(

                "assessed",

                "partially_assessed"

            )

        )

    privacy$assessment_complete =

        privacy$performed &&

        identical(assessment$status, "assessed") &&

        isTRUE(scope$output_scope_complete) &&

        isTRUE(scope$roles_complete)

    privacy$status = if (privacy$assessment_complete) {

        "assessed"

    } else if (privacy$performed) {

        "partially_assessed"

    } else {

        "unavailable"

    }

    if (privacy$performed) {

        privacy$assessment = "integrated"

    }

    privacy$release_authorised = FALSE

    privacy
}


#### 4. Public Disclosure Metadata Integration ####

###### 4.1. Disclosure Component Assessment Status ####

.anon_public_disclosure_component_assessed = function(
    component
) {

    if (is.null(component)) {

        return(FALSE)

    }

    isTRUE(

        component$status %in% c(

            "assessed",

            "partially_assessed"

        )

    )
}


###### 4.2. Generation Disclosure Metadata ####

.anon_integrate_public_privacy_generation = function(
    generation,
    privacy
) {

    integrated = privacy$integrated

    generation$disclosure$requested =

        isTRUE(privacy$requested)

    generation$disclosure$performed =

        isTRUE(privacy$performed)

    generation$disclosure$status =

        privacy$status

    generation$disclosure$record_level_assessed =

        .anon_public_disclosure_component_assessed(

            integrated$record

        )

    generation$disclosure$identity_assessed =

        .anon_public_disclosure_component_assessed(

            integrated$identity

        ) &&

        length(

            privacy$diagnostics$scope$quasi_identifiers

        ) > 0L

    generation$disclosure$attribute_assessed =

        generation$disclosure$identity_assessed &&

        length(

            privacy$diagnostics$scope$sensitive

        ) > 0L &&

        length(integrated$identity$attributes) > 0L

    generation$disclosure$integrated_assessed =

        isTRUE(privacy$performed)

    generation$disclosure$assessment_complete =

        isTRUE(privacy$assessment_complete)

    generation$disclosure$diagnostics =

        privacy$diagnostics

    generation$disclosure$local_only = TRUE

    generation$disclosure$release_authorised = FALSE

    generation
}


###### 4.3. Public Privacy Processing Metadata ####

.anon_update_public_privacy_metadata = function(
    metadata,
    privacy
) {

    metadata$privacy_assessment_requested =

        isTRUE(privacy$requested)

    metadata$privacy_assessment_performed =

        isTRUE(privacy$performed)

    metadata$privacy_assessment_complete =

        isTRUE(privacy$assessment_complete)

    metadata$privacy_assessment_status =

        privacy$status

    metadata$privacy_variable_coverage =

        privacy$diagnostics$variable_coverage

    metadata$privacy_roles_complete =

        isTRUE(privacy$diagnostics$scope$roles_complete)

    metadata$privacy_output_scope_complete =

        isTRUE(

            privacy$diagnostics$scope$output_scope_complete

        )

    metadata$release_authorised = FALSE

    metadata$export_eligible = FALSE

    metadata
}


#### 5. Public Privacy Integrity Validation ####

.anon_validate_public_privacy_result = function(
    object
) {

    privacy = object$privacy

    metadata = object$metadata

    disclosure = object$generation$disclosure

    valid =

        is.list(privacy) &&

        is.list(metadata) &&

        is.list(disclosure)

    if (!valid) {

        return(FALSE)

    }

    valid =

        isTRUE(

            privacy$status %in% c(

                "not_assessed",

                "disabled",

                "assessed",

                "partially_assessed",

                "unavailable",

                "failed"

            )

        ) &&

        identical(

            privacy$performed,

            metadata$privacy_assessment_performed

        ) &&

        identical(

            privacy$performed,

            disclosure$performed

        ) &&

        identical(

            privacy$assessment_complete,

            metadata$privacy_assessment_complete

        ) &&

        identical(

            privacy$assessment_complete,

            disclosure$assessment_complete

        ) &&

        identical(

            privacy$status,

            metadata$privacy_assessment_status

        ) &&

        identical(

            privacy$status,

            disclosure$status

        ) &&

        identical(

            privacy$warnings,

            object$warnings

        ) &&

        identical(

            privacy$release_authorised,

            FALSE

        ) &&

        identical(

            disclosure$release_authorised,

            FALSE

        ) &&

        identical(

            metadata$release_authorised,

            FALSE

        ) &&

        identical(

            metadata$export_eligible,

            FALSE

        )

    if (is.null(object$data)) {

        valid = valid &&

            !isTRUE(privacy$performed) &&

            !isTRUE(privacy$assessment_complete) &&

            is.null(privacy$integrated)

    }

    if (isTRUE(privacy$assessment_complete)) {

        valid = valid &&

            isTRUE(privacy$performed) &&

            identical(privacy$status, "assessed") &&

            identical(privacy$assessment, "integrated") &&

            identical(

                privacy$integrated$status,

                "assessed"

            ) &&

            isTRUE(

                privacy$diagnostics$scope$roles_complete

            ) &&

            isTRUE(

                privacy$diagnostics$scope$output_scope_complete

            )

    }

    if (identical(privacy$status, "disabled")) {

        valid = valid &&

            !isTRUE(privacy$performed) &&

            !isTRUE(privacy$assessment_complete) &&

            is.null(privacy$integrated)

    }

    isTRUE(valid)
}