#### 1. Summary Overview ####

.anon_summary_overview = function(
    object
) {

    list(

        version = object$version,

        status = object$metadata$status,

        generation_performed =
            object$generation$performed,

        fully_synthetic_requested =
            object$metadata$fully_synthetic_requested,

        original_values_requested =
            object$metadata$original_values_requested,

        export_eligible =
            object$metadata$export_eligible
    )
}


#### 2. Dataset Dimension Summary ####

.anon_summary_dimensions = function(
    object
) {

    data.frame(

        dataset = c(
            "original",
            "requested",
            "generated"
        ),

        observations = c(

            object$metadata$n_original,

            object$metadata$n_requested,

            object$metadata$n_generated
        ),

        variables = c(

            object$metadata$p_original,

            object$metadata$p_requested,

            object$metadata$p_generated
        ),

        stringsAsFactors = FALSE
    )
}


#### 3. Variable Selection Summary ####

.anon_summary_selection = function(
    object
) {

    list(

        counts = object$selection$summary,

        table = object$selection$selection,

        anonymise = object$selection$anonymise,

        preserve = object$selection$preserve,

        exclude = object$selection$exclude,

        transform = object$selection$transform,

        implicit_preserve =
            object$selection$implicit_preserve
    )
}


#### 4. Statistical Type Summary ####

.anon_summary_types = function(
    object
) {

    type_table = object$types$types

    selected_columns = c(

        "variable",

        "type",

        "source",

        "storage_class",

        "ambiguous",

        "potential_identifier",

        "reason"
    )

    type_table = type_table[

        ,

        selected_columns,

        drop = FALSE
    ]

    counts = object$types$counts

    distribution = data.frame(

        type = names(counts),

        count = as.integer(counts),

        stringsAsFactors = FALSE
    )

    list(

        counts = distribution,

        summary = object$types$summary,

        table = type_table
    )
}


#### 5. Configuration Summary ####

.anon_summary_configuration = function(
    object
) {

    list(

        method = object$specification$method,

        structure = object$specification$structure,

        missing = object$specification$missing,

        privacy = object$specification$privacy,

        seed_specified =
            !is.null(object$specification$seed),

        constraints_specified = (
            !is.null(object$specification$constraints) &&
            length(object$specification$constraints) > 0L
        )
    )
}


#### 6. Generation Summary ####

.anon_summary_generation = function(
    object
) {

    list(

        status = object$generation$status,

        performed = object$generation$performed,

        method = object$generation$method,

        structure = object$generation$structure,

        n_requested = object$generation$n_requested,

        n_generated = object$generation$n_generated
    )
}


#### 7. Utility Assessment Summary ####

.anon_summary_utility = function(
    object
) {

    list(

        status = object$utility$status,

        assessment_complete =
            object$utility$assessment_complete
    )
}


#### 8. Privacy Assessment Summary ####

.anon_summary_privacy = function(
    object
) {

    list(

        assessment = object$privacy$assessment,

        assessment_complete =
            object$privacy$assessment_complete,

        summary = object$privacy$summary,

        export_status =
            object$privacy$export_status,

        export_eligible =
            object$metadata$export_eligible
    )
}


#### 9. Warning Summary ####

.anon_summary_warnings = function(
    object
) {

    .anon_warning_table(

        warnings = object$warnings,

        sort = TRUE
    )
}


#### 10. Summary Object Construction ####

###### 10.1. Construct Summary Object ####

.anon_new_summary = function(
    overview,
    dimensions,
    selection,
    types,
    configuration,
    generation,
    utility,
    privacy,
    warnings
) {

    result = structure(

        list(

            overview = overview,

            dimensions = dimensions,

            selection = selection,

            types = types,

            configuration = configuration,

            generation = generation,

            utility = utility,

            privacy = privacy,

            warnings = warnings
        ),

        class = "summary.anonymiser"
    )

    .anon_validate_summary(result)

    result
}


###### 10.2. Validate Summary Object ####

.anon_validate_summary = function(
    object
) {

    required = c(

        "overview",

        "dimensions",

        "selection",

        "types",

        "configuration",

        "generation",

        "utility",

        "privacy",

        "warnings"
    )

    if (

        !inherits(
            object,
            "summary.anonymiser"
        ) ||

        !is.list(object) ||

        is.null(names(object)) ||

        anyDuplicated(names(object)) > 0L ||

        !all(required %in% names(object))
    ) {

        .anon_error(

            message = "Invalid AnonymiseR summary object.",

            code = "ANON-G016"
        )

    }

    if (

        !is.data.frame(object$dimensions) ||

        !is.data.frame(object$warnings)
    ) {

        .anon_error(

            message = "Invalid AnonymiseR summary tables.",

            code = "ANON-G016"
        )

    }

    components = c(

        "overview",

        "selection",

        "types",

        "configuration",

        "generation",

        "utility",

        "privacy"
    )

    if (

        !all(

            vapply(

                object[components],

                is.list,

                logical(1)
            )
        )
    ) {

        .anon_error(

            message = "Invalid AnonymiseR summary components.",

            code = "ANON-G016"
        )

    }

    invisible(TRUE)
}


#### 11. Public Summary Method ####

#' Summarise an AnonymiseR Result
#'
#' Construct a structured summary containing dataset
#' dimensions, variable handling, statistical types,
#' generation status and privacy diagnostics.
#'
#' Original data records and arbitrary model arguments
#' are not included in the summary.
#'
#' @param object An object of class anonymiser.
#' @param ... Additional arguments, currently unused.
#'
#' @return An object of class summary.anonymiser.
#'
#' @export

summary.anonymiser = function(
    object,
    ...
) {

    result = .anon_summary_anonymiser_base(

        object,

        ...

    )

    result = .anon_attach_public_summary_report(

        result = result,

        object = object

    )

    result
}


.anon_summary_anonymiser_base = function(
    object,
    ...
) {

    ###### 11.1. Validate Original Result ####

    .anon_validate_anonymiser(
        object
    )


    ###### 11.2. Construct Summary Components ####

    overview = .anon_summary_overview(
        object
    )

    dimensions = .anon_summary_dimensions(
        object
    )

    selection = .anon_summary_selection(
        object
    )

    types = .anon_summary_types(
        object
    )

    configuration = .anon_summary_configuration(
        object
    )

    generation = .anon_summary_generation(
        object
    )

    utility = .anon_summary_utility(
        object
    )

    privacy = .anon_summary_privacy(
        object
    )

    warnings = .anon_summary_warnings(
        object
    )


    ###### 11.3. Construct Summary Object ####

    .anon_new_summary(

        overview = overview,

        dimensions = dimensions,

        selection = selection,

        types = types,

        configuration = configuration,

        generation = generation,

        utility = utility,

        privacy = privacy,

        warnings = warnings
    )
}


#### 12. Summary Dimension Output ####

.anon_print_summary_dimensions = function(
    dimensions
) {

    .anon_print_heading(
        "Dataset dimensions"
    )

    for (index in seq_len(nrow(dimensions))) {

        dataset = dimensions$dataset[index]

        label = paste0(

            toupper(substr(dataset, 1L, 1L)),

            substring(dataset, 2L)
        )

        .anon_print_field(

            label = label,

            value = .anon_format_dimensions(

                n = dimensions$observations[index],

                p = dimensions$variables[index]
            )
        )

    }

    invisible(NULL)
}


#### 13. Summary Selection Output ####

.anon_print_summary_selection = function(
    selection,
    details = TRUE
) {

    .anon_print_selection_counts(
        selection$counts
    )

    .anon_print_field(

        label = "Explicit selections",

        value = selection$counts$explicit
    )

    .anon_print_field(

        label = "Implicit selections",

        value = selection$counts$implicit
    )

    .anon_print_field(

        label = "Implicitly preserved",

        value = selection$counts$implicit_preserve
    )

    if (details) {

        .anon_print_heading(
            "Variable selection table"
        )

        print(

            selection$table,

            row.names = FALSE
        )

    }

    invisible(NULL)
}


#### 14. Summary Statistical Type Output ####

.anon_print_summary_types = function(
    types,
    details = TRUE
) {

    .anon_print_heading(
        "Statistical classification"
    )

    .anon_print_field(

        label = "Automatically classified",

        value = types$summary$automatic
    )

    .anon_print_field(

        label = "Manually classified",

        value = types$summary$manual
    )

    .anon_print_field(

        label = "Ambiguous classifications",

        value = types$summary$ambiguous
    )

    .anon_print_field(

        label = "Potential identifiers",

        value = types$summary$potential_identifiers
    )

    .anon_print_field(

        label = "Unknown classifications",

        value = types$summary$unknown
    )

    distribution = types$counts[

        types$counts$count > 0L,

        ,

        drop = FALSE
    ]

    .anon_print_heading(
        "Statistical type distribution"
    )

    print(

        distribution,

        row.names = FALSE
    )

    if (details) {

        .anon_print_heading(
            "Statistical variable types"
        )

        display_columns = c(

            "variable",

            "type",

            "source",

            "ambiguous",

            "potential_identifier"
        )

        print(

            types$table[

                ,

                display_columns,

                drop = FALSE
            ],

            row.names = FALSE
        )

    }

    invisible(NULL)
}


#### 15. Summary Generation Output ####

.anon_print_summary_generation = function(
    generation
) {

    .anon_print_heading(
        "Synthetic generation"
    )

    .anon_print_field(

        label = "Status",

        value = .anon_format_status(
            generation$status
        )
    )

    .anon_print_field(

        label = "Generation performed",

        value = .anon_format_logical(
            generation$performed
        )
    )

    .anon_print_field(

        label = "Requested observations",

        value = .anon_format_count(
            generation$n_requested
        )
    )

    .anon_print_field(

        label = "Generated observations",

        value = .anon_format_count(
            generation$n_generated
        )
    )

    invisible(NULL)
}


#### 16. Summary Utility Output ####

.anon_print_summary_utility = function(
    utility
) {

    .anon_print_heading(
        "Statistical utility"
    )

    .anon_print_field(

        label = "Status",

        value = .anon_format_status(
            utility$status
        )
    )

    .anon_print_field(

        label = "Assessment complete",

        value = .anon_format_logical(
            utility$assessment_complete
        )
    )

    invisible(NULL)
}


#### 17. Summary Privacy Output ####

.anon_print_summary_privacy = function(
    privacy
) {

    .anon_print_heading(
        "Privacy assessment"
    )

    .anon_print_field(

        label = "Assessment",

        value = .anon_format_status(
            privacy$assessment
        )
    )

    .anon_print_field(

        label = "Assessment complete",

        value = .anon_format_logical(
            privacy$assessment_complete
        )
    )

    .anon_print_heading(
        "Privacy diagnostic summary"
    )

    .anon_print_warning_counts(
        privacy$summary
    )

    .anon_print_field(

        label = "Highest severity",

        value = .anon_format_severity(
            privacy$summary$maximum_severity
        )
    )

    .anon_print_heading(
        "Export restrictions"
    )

    .anon_print_field(

        label = "Export status",

        value = .anon_format_status(
            privacy$export_status
        )
    )

    .anon_print_field(

        label = "Export eligible",

        value = .anon_format_logical(
            privacy$export_eligible
        )
    )

    invisible(NULL)
}


#### 18. Detailed Warning Output ####

.anon_print_summary_warnings = function(
    warnings,
    max_warnings = 20L
) {

    .anon_print_heading(
        "Detailed privacy diagnostics"
    )

    if (nrow(warnings) == 0L) {

        cat(
            "No privacy warnings were detected.\n"
        )

        return(invisible(NULL))

    }

    n_display = min(

        nrow(warnings),

        max_warnings
    )

    for (index in seq_len(n_display)) {

        warning = warnings[

            index,

            ,

            drop = FALSE
        ]

        cat(

            "\n[",

            warning$severity,

            "] ",

            warning$code,

            "\n",

            sep = ""
        )

        cat(

            warning$message,

            "\n",

            sep = ""
        )

        if (nzchar(warning$variables)) {

            .anon_print_field(

                label = "Variables",

                value = warning$variables
            )

        }

        if (!is.na(warning$recommendation)) {

            .anon_print_field(

                label = "Recommendation",

                value = warning$recommendation
            )

        }

        .anon_print_field(

            label = "Blocking",

            value = .anon_format_logical(
                warning$blocking
            )
        )

    }

    remaining = nrow(warnings) - n_display

    if (remaining > 0L) {

        cat(

            "\n",

            remaining,

            " additional diagnostic(s) not displayed.\n",

            "Inspect the warnings component for the complete table.\n",

            sep = ""
        )

    }

    invisible(NULL)
}


#### 19. Public Summary Print Method ####

#' Print an AnonymiseR Summary
#'
#' Display a formatted summary of an anonymisation result.
#'
#' @param x An object of class summary.anonymiser.
#' @param details Logical indicating whether detailed
#'   variable tables and privacy diagnostics are displayed.
#' @param max_warnings Maximum number of individual privacy
#'   diagnostics to display. Use Inf to display all warnings.
#' @param ... Additional arguments, currently unused.
#'
#' @return The original summary object, invisibly.
#'
#' @export

print.summary.anonymiser = function(
    x,
    details = TRUE,
    max_warnings = 20L,
    ...
) {

    .anon_print_summary_anonymiser_base(

        x,

        details = details,

        max_warnings = max_warnings,

        ...

    )

    .anon_print_public_result_report(

        report = anonymiser_report(x),

        details = details

    )

    invisible(x)
}


.anon_print_summary_anonymiser_base = function(
    x,
    details = TRUE,
    max_warnings = 20L,
    ...
) {

    ###### 19.1. Validate Summary and Arguments ####

    .anon_validate_summary(x)

    details = .anon_validate_logical(

        value = details,

        argument = "details"
    )

    max_warnings = .anon_validate_numeric(

        value = max_warnings,

        argument = "max_warnings",

        minimum = 0,

        finite = FALSE
    )

    if (

        is.finite(max_warnings) &&

        max_warnings != floor(max_warnings)
    ) {

        .anon_error(

            message = paste0(
                "Argument 'max_warnings' must be ",
                "a non-negative whole number or Inf."
            ),

            code = "ANON-S314"
        )

    }


    ###### 19.2. Summary Header ####

    .anon_print_header(

        version = x$overview$version,

        title = "Anonymisation Summary"
    )

    cat("\n")

    .anon_print_field(

        label = "Status",

        value = .anon_format_status(
            x$overview$status
        )
    )


    ###### 19.3. Dataset Dimensions ####

    .anon_print_summary_dimensions(
        x$dimensions
    )


    ###### 19.4. Variable Handling ####

    .anon_print_summary_selection(

        selection = x$selection,

        details = details
    )


    ###### 19.5. Statistical Classification ####

    .anon_print_summary_types(

        types = x$types,

        details = details
    )


    ###### 19.6. Configuration ####

    .anon_print_configuration(
        x$configuration
    )


    ###### 19.7. Generation ####

    .anon_print_summary_generation(
        x$generation
    )


    ###### 19.8. Utility Assessment ####

    .anon_print_summary_utility(
        x$utility
    )


    ###### 19.9. Privacy Assessment ####

    .anon_print_summary_privacy(
        x$privacy
    )


    ###### 19.10. Detailed Privacy Diagnostics ####

    if (details) {

        .anon_print_summary_warnings(

            warnings = x$warnings,

            max_warnings = max_warnings
        )

    }


    ###### 19.11. Generation and Privacy Notices ####

    .anon_print_generation_notice(
        x$generation
    )

    cat(
        "\nThe absence of warnings does not establish anonymity.\n"
    )

    if (!isTRUE(x$privacy$assessment_complete)) {

        cat(
            "A comprehensive privacy assessment has not been completed.\n"
        )

    }


    ###### 19.12. Footer ####

    .anon_print_separator()

    invisible(x)
}