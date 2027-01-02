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


#### 4. Public Result Accessors ####

###### 4.1. Returned Dataset Access ####

#' Retrieve the Returned AnonymiseR Dataset
#'
#' Extract the dataset returned by the public anonymise function
#' without performing additional statistical generation.
#'
#' @param object An object of class anonymiser.
#'
#' @return A data frame containing the returned dataset, or NULL
#'   when no dataset is available.
#'
#' @details
#' The returned dataset may contain synthetic, preserved,
#' transformed or replacement variables. Retrieving the dataset
#' does not establish anonymity or authorise external disclosure.
#'
#' @export

anonymised_data = function(
    object
) {

    .anon_validate_anonymiser(object)

    object$data
}


###### 4.2. Public Report Access ####

#' Retrieve AnonymiseR Processing Information
#'
#' Retrieve structured generation, variable handling, statistical
#' utility, analytical utility, privacy and structural constraint
#' assessment information.
#'
#' @param object An object of class anonymiser or summary.anonymiser.
#'
#' @return A list containing processing and assessment information.
#'   Previously constructed summary objects without integrated
#'   reporting information return NULL.
#'
#' @details
#' The returned information is intended for local diagnostic use.
#' It does not contain the returned dataset or authorise external
#' disclosure.
#'
#' @export

anonymiser_report = function(
    object
) {

    if (inherits(object, "summary.anonymiser")) {

        .anon_validate_summary(object)

        return(

            attr(
                object,
                "public_report",
                exact = TRUE
            )

        )

    }

    .anon_validate_anonymiser(object)

    .anon_construct_public_report(object)
}


#### 5. Public Result Reporting ####

###### 5.1. Report Status ####

.anon_public_report_status = function(
    value,
    default = "not_assessed"
) {

    if (
        !is.character(value) ||
        length(value) != 1L ||
        is.na(value) ||
        !nzchar(value)
    ) {

        return(default)

    }

    value
}


###### 5.2. Report Numerical Value ####

.anon_public_report_number = function(
    value,
    default = NA_real_
) {

    if (
        !is.numeric(value) ||
        length(value) != 1L ||
        !is.finite(value)
    ) {

        return(default)

    }

    value
}


###### 5.3. Generation Report ####

.anon_public_generation_report = function(
    object
) {

    metadata = object$metadata

    data_available = is.data.frame(
        object$data
    )

    list(

        status = .anon_public_report_status(

            object$generation$status,

            default = "not_requested"

        ),

        requested_method = .anon_public_report_status(

            metadata$requested_method,

            default = .anon_public_report_status(

                object$specification$method,

                default = "not_specified"

            )

        ),

        executed_method = .anon_public_report_status(

            metadata$executed_method,

            default = "not_executed"

        ),

        n_original = metadata$n_original,

        n_requested = metadata$n_requested,

        n_returned = if (data_available) {

            nrow(object$data)

        } else {

            0L

        },

        p_original = metadata$p_original,

        p_requested = metadata$p_requested,

        p_returned = if (data_available) {

            ncol(object$data)

        } else {

            0L

        },

        data_available = data_available,

        performed = isTRUE(
            metadata$generation_performed
        ),

        complete = isTRUE(
            metadata$generation_complete
        ),

        variable_coverage =

            .anon_public_report_number(

                metadata$variable_coverage

            ),

        synthetic_variable_coverage =

            .anon_public_report_number(

                metadata$synthetic_variable_coverage

            )

    )
}


###### 5.4. Variable Handling Report ####

.anon_public_variable_handling_report = function(
    object
) {

    selection = object$selection

    metadata = object$metadata

    list(

        synthetic_requested = length(
            selection$anonymise
        ),

        preserved_requested = length(
            selection$preserve
        ),

        transformed_requested = length(
            selection$transform
        ),

        excluded_requested = length(
            selection$exclude
        ),

        synthetic_returned =

            .anon_public_report_number(

                metadata$p_synthetic,

                default = if (is.null(object$data)) {

                    0L

                } else {

                    NA_real_

                }

            ),

        preserved_returned =

            .anon_public_report_number(

                metadata$p_preserved,

                default = if (is.null(object$data)) {

                    0L

                } else {

                    NA_real_

                }

            ),

        transformed_returned =

            .anon_public_report_number(

                metadata$p_transformed,

                default = if (is.null(object$data)) {

                    0L

                } else {

                    NA_real_

                }

            ),

        replacements_returned = length(

            object$generation$diagnostics$
                selection_integration$replaced

        ),

        omitted = length(
            metadata$omitted_output_variables
        ),

        fully_synthetic = isTRUE(

            metadata$fully_synthetic_generated

        ),

        partially_synthetic = isTRUE(

            metadata$partially_synthetic_generated

        ),

        original_values_retained = isTRUE(

            metadata$original_values_retained

        ),

        original_derived_values_retained = isTRUE(

            metadata$original_derived_values_retained

        ),

        original_information_retained = isTRUE(

            metadata$original_information_retained

        )

    )
}


###### 5.5. Statistical Utility Report ####

.anon_public_statistical_utility_report = function(
    object
) {

    metadata = object$metadata

    list(

        status = .anon_public_report_status(

            object$utility$status

        ),

        performed = isTRUE(

            metadata$utility_assessment_performed

        ),

        complete = isTRUE(

            metadata$utility_assessment_complete

        ),

        score_available = isTRUE(

            metadata$utility_score_available

        ),

        score = if (
            isTRUE(metadata$utility_score_available)
        ) {

            .anon_public_report_number(

                metadata$utility_score

            )

        } else {

            NA_real_

        },

        score_status = .anon_public_report_status(

            metadata$utility_score_status,

            default = "unavailable"

        ),

        variable_coverage =

            .anon_public_report_number(

                metadata$utility_variable_coverage

            ),

        local_only = TRUE,

        disclosure_protection_established = FALSE

    )
}


###### 5.6. Analytical Utility Report ####

.anon_public_analytical_utility_report = function(
    object
) {

    metadata = object$metadata

    list(

        status = .anon_public_report_status(

            metadata$analytical_utility_status,

            default = "not_requested"

        ),

        requested = isTRUE(

            metadata$analytical_utility_requested

        ),

        performed = isTRUE(

            metadata$analytical_utility_performed

        ),

        complete = isTRUE(

            metadata$analytical_utility_complete

        ),

        backend = .anon_public_report_status(

            object$utility$analytical$backend,

            default = "not_used"

        ),

        models_requested =

            .anon_public_report_number(

                metadata$analytical_models_requested,

                default = 0L

            ),

        models_compared =

            .anon_public_report_number(

                metadata$analytical_models_compared,

                default = 0L

            ),

        models_failed =

            .anon_public_report_number(

                metadata$analytical_models_failed,

                default = 0L

            ),

        model_coverage =

            .anon_public_report_number(

                metadata$analytical_model_coverage

            ),

        local_only = TRUE,

        disclosure_protection_established = FALSE

    )
}


###### 5.7. Structural Constraint Report ####

.anon_public_constraint_report = function(
    object
) {

    constraints = object$generation$constraints

    metadata = object$metadata

    list(

        status = .anon_public_report_status(

            constraints$status,

            default = "not_requested"

        ),

        performed = isTRUE(

            constraints$performed

        ),

        constraints_validated = isTRUE(

            constraints$constraints_validated

        ),

        violations_assessed = isTRUE(

            constraints$violations_assessed

        ),

        deterministic_repair_performed = isTRUE(

            constraints$deterministic_repair_performed

        ),

        final_structure_status =

            .anon_public_report_status(

                metadata$final_structure_status

            ),

        final_structure_validated = isTRUE(

            metadata$final_structure_validated

        ),

        final_structure_complete = isTRUE(

            metadata$final_structure_complete

        ),

        local_only = TRUE

    )
}


###### 5.8. Disclosure Warning Report ####

.anon_public_warning_report = function(
    object
) {

    warnings = object$warnings

    blocking = vapply(

        warnings,

        function(warning) {

            isTRUE(warning$blocking)

        },

        logical(1)

    )

    severities = vapply(

        warnings,

        function(warning) {

            .anon_public_report_status(

                warning$severity,

                default = "unknown"

            )

        },

        character(1)

    )

    list(

        total = length(warnings),

        blocking = sum(blocking),

        severity = table(severities),

        blocking_warnings_present = any(blocking),

        local_only = TRUE

    )
}


###### 5.9. Privacy Report ####

.anon_public_privacy_report = function(
    object
) {

    metadata = object$metadata

    list(

        status = .anon_public_report_status(

            object$privacy$status

        ),

        requested = isTRUE(

            metadata$privacy_assessment_requested

        ),

        performed = isTRUE(

            metadata$privacy_assessment_performed

        ),

        complete = isTRUE(

            metadata$privacy_assessment_complete

        ),

        risk_level = .anon_public_report_status(

            metadata$privacy_risk_level,

            default = "unknown"

        ),

        utility_tradeoff_status =

            .anon_public_report_status(

                metadata$privacy_tradeoff_status

            ),

        release_status = .anon_public_report_status(

            metadata$release_status

        ),

        release_blocking = isTRUE(

            metadata$release_blocking

        ),

        manual_review_required = isTRUE(

            metadata$manual_review_required

        ),

        original_information_retained = isTRUE(

            metadata$original_information_retained

        ),

        export_eligible = isTRUE(

            metadata$export_eligible

        ),

        export_authorised = FALSE,

        formal_privacy_guarantee = FALSE,

        local_only = TRUE

    )
}


###### 5.10. Construct Public Report ####

.anon_construct_public_report = function(
    object
) {

    list(

        generation =

            .anon_public_generation_report(
                object
            ),

        selection =

            .anon_public_variable_handling_report(
                object
            ),

        utility =

            .anon_public_statistical_utility_report(
                object
            ),

        analytical =

            .anon_public_analytical_utility_report(
                object
            ),

        constraints =

            .anon_public_constraint_report(
                object
            ),

        privacy =

            .anon_public_privacy_report(
                object
            ),

        warnings =

            .anon_public_warning_report(
                object
            ),

        local_only = TRUE,

        export_authorised = FALSE

    )
}


#### 6. Public Report Presentation ####

###### 6.1. Attach Public Summary Report ####

.anon_attach_public_summary_report = function(
    result,
    object
) {

    attr(
        result,
        "public_report"
    ) = .anon_construct_public_report(
        object
    )

    result
}


###### 6.2. Format Public Report Status ####

.anon_format_public_report_status = function(
    value
) {

    status = .anon_public_report_status(
        value
    )

    gsub(

        "_",

        " ",

        status,

        fixed = TRUE

    )
}


###### 6.3. Format Public Report Number ####

.anon_format_public_report_number = function(
    value
) {

    value = .anon_public_report_number(
        value
    )

    if (is.na(value)) {

        return("Unavailable")

    }

    format(

        signif(value, 4L),

        trim = TRUE,

        scientific = FALSE

    )
}


###### 6.4. Print Public Result Report ####

.anon_print_public_result_report = function(
    report,
    details = TRUE
) {

    if (is.null(report)) {

        return(invisible(NULL))

    }

    cat("\nIntegrated Assessment\n")

    cat(

        "  Generation:            ",

        .anon_format_public_report_status(
            report$generation$status
        ),

        "\n",

        sep = ""

    )

    cat(

        "  Statistical utility:   ",

        .anon_format_public_report_status(
            report$utility$status
        ),

        "\n",

        sep = ""

    )

    cat(

        "  Analytical utility:    ",

        .anon_format_public_report_status(
            report$analytical$status
        ),

        "\n",

        sep = ""

    )

    cat(

        "  Structural constraints: ",

        .anon_format_public_report_status(
            report$constraints$status
        ),

        "\n",

        sep = ""

    )

    cat(

        "  Privacy assessment:    ",

        .anon_format_public_report_status(
            report$privacy$status
        ),

        "\n",

        sep = ""

    )

    cat(

        "  Privacy risk:          ",

        .anon_format_public_report_status(
            report$privacy$risk_level
        ),

        "\n",

        sep = ""

    )

    cat(

        "  Release status:        ",

        .anon_format_public_report_status(
            report$privacy$release_status
        ),

        "\n",

        sep = ""

    )

    if (isTRUE(report$utility$score_available)) {

        cat(

            "  Utility score:         ",

            .anon_format_public_report_number(
                report$utility$score
            ),

            " (",

            .anon_format_public_report_status(
                report$utility$score_status
            ),

            ")\n",

            sep = ""

        )

    }

    if (isTRUE(details)) {

        cat("\nReturned Variables\n")

        cat(

            "  Synthetic:             ",

            .anon_format_public_report_number(
                report$selection$synthetic_returned
            ),

            "\n",

            sep = ""

        )

        cat(

            "  Preserved:             ",

            .anon_format_public_report_number(
                report$selection$preserved_returned
            ),

            "\n",

            sep = ""

        )

        cat(

            "  Transformed:           ",

            .anon_format_public_report_number(
                report$selection$transformed_returned
            ),

            "\n",

            sep = ""

        )

        cat(

            "  Replacements:          ",

            report$selection$replacements_returned,

            "\n",

            sep = ""

        )

        cat(

            "  Omitted:               ",

            report$selection$omitted,

            "\n",

            sep = ""

        )

        if (isTRUE(report$analytical$requested)) {

            cat(

                "\nAnalytical models compared: ",

                report$analytical$models_compared,

                " / ",

                report$analytical$models_requested,

                "\n",

                sep = ""

            )

        }

        cat(

            "Final structural validation: ",

            .anon_format_public_report_status(

                report$constraints$final_structure_status

            ),

            "\n",

            sep = ""

        )

        cat(

            "Disclosure warnings: ",

            report$warnings$total,

            " (",

            report$warnings$blocking,

            " blocking)\n",

            sep = ""

        )

    }

    if (
        isTRUE(
            report$selection$original_information_retained
        )
    ) {

        cat(

            "\nOriginal-derived information is retained in the output.\n"

        )

    }

    cat("\nDiagnostic information is intended for local use.\n")

    cat("External disclosure is not authorised.\n")

    invisible(report)
}