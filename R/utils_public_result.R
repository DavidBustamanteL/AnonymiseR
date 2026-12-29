#### 1. Public Result Architecture ####

###### 1.1. Result Components ####

.anon_public_result_components = function() {

    c(

        "data",

        "specification",

        "selection",

        "types",

        "generation",

        "utility",

        "privacy",

        "warnings",

        "metadata",

        "version"

    )
}


###### 1.2. Component Manifest ####

.anon_public_result_manifest = function(
    object
) {

    components = .anon_public_result_components()

    present = vapply(

        components,

        function(component) {

            !is.null(object[[component]])

        },

        logical(1)

    )

    roles = c(

        "output_dataset",

        "configuration",

        "variable_selection",

        "statistical_types",

        "generation_diagnostics",

        "utility_diagnostics",

        "privacy_diagnostics",

        "structured_warnings",

        "processing_metadata",

        "package_version"

    )

    data.frame(

        component = components,

        role = roles,

        present = unname(present),

        local_only = rep(
            TRUE,
            length(components)
        ),

        export_candidate =

            components == "data" &

            unname(present),

        export_authorised = rep(
            FALSE,
            length(components)
        ),

        stringsAsFactors = FALSE

    )
}


#### 2. Result Retention Protection ####

###### 2.1. Restricted Diagnostic Fields ####

.anon_public_result_restricted_fields = function() {

    list(

        records = c(

            "original_data",

            "original_dataset",

            "original_records",

            "source_data",

            "source_dataset",

            "source_records"

        ),

        individual = c(

            "original_indices",

            "original_row_indices",

            "source_indices",

            "source_row_indices",

            "matching_indices",

            "match_indices",

            "nearest_indices",

            "individual_distances",

            "raw_distances",

            "distance_matrix"

        ),

        models = c(

            "lm",

            "glm",

            "nls",

            "mlm",

            "econ_lm",

            "econ_logit",

            "econ_probit",

            "econ_binary",

            "econ_ordered",

            "econ_multinomial",

            "econ_fere"

        )

    )
}


###### 2.2. Inspect Result Retention ####

.anon_inspect_public_result_retention = function(
    object,
    original = NULL
) {

    restricted = .anon_public_result_restricted_fields()

    violations = character(0)

    source_copy_checked = is.data.frame(original)

    inspect = function(
        value,
        path,
        output_data = FALSE,
        diagnostic_field = NULL
    ) {

        if (is.null(value)) {

            return(character(0))

        }

        findings = character(0)

        if (
            is.environment(value) ||
            is.function(value) ||
            typeof(value) %in% c(
                "externalptr",
                "weakref"
            ) ||
            inherits(value, "formula") ||
            inherits(value, restricted$models)
        ) {

            return(path)

        }

        if (
            !output_data &&
            source_copy_checked &&
            is.data.frame(value) &&
            identical(value, original)
        ) {

            return(path)

        }

        if (
            !output_data &&
            !is.null(diagnostic_field)
        ) {

            if (
                diagnostic_field %in% restricted$records &&
                (
                    is.data.frame(value) ||
                    is.matrix(value)
                )
            ) {

                findings = c(
                    findings,
                    path
                )

            }

            if (
                diagnostic_field %in% restricted$individual &&
                is.numeric(value) &&
                length(value) > 0L
            ) {

                findings = c(
                    findings,
                    path
                )

            }

        }

        if (is.list(value)) {

            fields = names(value)

            for (i in seq_along(value)) {

                field = if (
                    !is.null(fields) &&
                    !is.na(fields[i]) &&
                    nzchar(fields[i])
                ) {

                    fields[i]

                } else {

                    as.character(i)

                }

                child_path = paste0(

                    path,

                    "$",

                    field

                )

                child_field = if (
                    !is.data.frame(value) &&
                    !output_data
                ) {

                    field

                } else {

                    NULL

                }

                findings = c(

                    findings,

                    inspect(

                        value = value[[i]],

                        path = child_path,

                        output_data = output_data,

                        diagnostic_field = child_field

                    )

                )

            }

        }

        additional_attributes = attributes(value)

        if (!is.null(additional_attributes)) {

            standard_attributes = c(

                "names",

                "class",

                "row.names",

                "levels",

                "dim",

                "dimnames",

                "tzone",

                "units"

            )

            additional_attributes =

                additional_attributes[

                    setdiff(

                        names(additional_attributes),

                        standard_attributes

                    )

                ]

            for (attribute in names(additional_attributes)) {

                findings = c(

                    findings,

                    inspect(

                        value = additional_attributes[[attribute]],

                        path = paste0(

                            path,

                            "@",

                            attribute

                        ),

                        output_data = FALSE,

                        diagnostic_field = attribute

                    )

                )

            }

        }

        unique(findings)

    }

    for (component in names(object)) {

        violations = c(

            violations,

            inspect(

                value = object[[component]],

                path = component,

                output_data = identical(
                    component,
                    "data"
                )

            )

        )

    }

    if (length(object$generation$models) > 0L) {

        violations = c(

            violations,

            "generation$models"

        )

    }

    violations = unique(violations)

    list(

        performed = TRUE,

        valid = length(violations) == 0L,

        source_copy_checked = source_copy_checked,

        violations = violations,

        n_violations = length(violations),

        diagnostic_retention_checked = TRUE,

        formal_privacy_guarantee = FALSE

    )
}


###### 2.3. Validate Result Retention ####

.anon_validate_public_result_retention = function(
    object,
    original = NULL
) {

    retention = .anon_inspect_public_result_retention(

        object = object,

        original = original

    )

    if (!isTRUE(retention$valid)) {

        .anon_error(

            message = paste0(

                "The AnonymiseR result contains ",

                "restricted diagnostic information: ",

                paste(
                    retention$violations,
                    collapse = ", "
                ),

                "."

            ),

            code = "ANON-G014"

        )

    }

    retention
}


#### 3. Result Architecture Metadata ####

###### 3.1. Construct Architecture Metadata ####

.anon_public_result_architecture = function(
    object,
    retention
) {

    data_available = is.data.frame(object$data)

    list(

        schema_version = "1.0.0",

        class = "anonymiser",

        components = .anon_public_result_manifest(
            object
        ),

        generation_status = object$generation$status,

        data_available = data_available,

        n_returned = if (data_available) {

            nrow(object$data)

        } else {

            0L

        },

        p_returned = if (data_available) {

            ncol(object$data)

        } else {

            0L

        },

        returned_variables = if (data_available) {

            names(object$data)

        } else {

            character(0)

        },

        generation_complete = isTRUE(

            object$metadata$generation_complete

        ),

        utility_assessment_complete = isTRUE(

            object$metadata$utility_assessment_complete

        ),

        analytical_utility_complete = isTRUE(

            object$metadata$analytical_utility_complete

        ),

        privacy_assessment_complete = isTRUE(

            object$metadata$privacy_assessment_complete

        ),

        release_status = if (
            is.null(object$metadata$release_status)
        ) {

            "not_assessed"

        } else {

            object$metadata$release_status

        },

        original_information_retained = isTRUE(

            object$metadata$original_information_retained

        ),

        reproducibility_available = !is.null(

            object$generation$diagnostics$reproducibility

        ),

        configuration_component = "specification",

        diagnostics_local_only = TRUE,

        data_export_candidate = data_available,

        complete_object_shareable = FALSE,

        export_authorised = FALSE,

        formal_privacy_guarantee = FALSE,

        retention = retention

    )
}


###### 3.2. Finalise Public Result Architecture ####

.anon_finalise_public_result_architecture = function(
    object,
    original = NULL
) {

    if (
        !inherits(object, "anonymiser") ||
        !identical(
            names(object),
            .anon_public_result_components()
        )
    ) {

        .anon_error(

            message = "Invalid public result architecture.",

            code = "ANON-G014"

        )

    }

    retention =

        .anon_validate_public_result_retention(

            object = object,

            original = original

        )

    object$metadata$result_architecture =

        .anon_public_result_architecture(

            object = object,

            retention = retention

        )

    object
}