#### 1. Console Formatting Utilities ####

###### 1.1. Horizontal Separator ####

.anon_print_separator = function(
    width = 64L,
    character = "-"
) {

    cat(
        strrep(
            character,
            width
        ),
        "\n",
        sep = ""
    )

    invisible(NULL)
}


###### 1.2. Section Heading ####

.anon_print_heading = function(
    heading
) {

    cat(
        "\n",
        heading,
        "\n",
        sep = ""
    )

    invisible(NULL)
}


###### 1.3. Label and Value ####

.anon_print_field = function(
    label,
    value,
    width = 29L,
    indent = 2L
) {

    if (
        is.null(value) ||
        length(value) == 0L
    ) {

        value = "Not available"

    }

    value = paste(
        value,
        collapse = ", "
    )

    cat(

        strrep(" ", indent),

        sprintf(
            paste0("%-", width, "s"),
            paste0(label, ":")
        ),

        value,

        "\n",

        sep = ""
    )

    invisible(NULL)
}


###### 1.4. Logical Formatting ####

.anon_format_logical = function(
    value
) {

    if (isTRUE(value)) {

        return("Yes")

    }

    if (identical(value, FALSE)) {

        return("No")

    }

    "Not available"
}


###### 1.5. Numerical Formatting ####

.anon_format_count = function(
    value
) {

    if (
        is.null(value) ||
        length(value) != 1L ||
        is.na(value)
    ) {

        return("Not available")

    }

    format(

        value,

        big.mark = ",",

        scientific = FALSE,

        trim = TRUE
    )
}


###### 1.6. Dataset Dimension Formatting ####

.anon_format_dimensions = function(
    n,
    p
) {

    paste0(

        .anon_format_count(n),

        if (
            !is.null(n) &&
            length(n) == 1L &&
            !is.na(n) &&
            n == 1
        ) {

            " observation"

        } else {

            " observations"

        },

        " x ",

        .anon_format_count(p),

        if (
            !is.null(p) &&
            length(p) == 1L &&
            !is.na(p) &&
            p == 1
        ) {

            " variable"

        } else {

            " variables"

        }
    )
}


###### 1.7. Status Formatting ####

.anon_format_status = function(
    status
) {

    if (
        is.null(status) ||
        length(status) != 1L ||
        is.na(status)
    ) {

        return("Not available")

    }

    gsub(
        "_",
        " ",
        toupper(status),
        fixed = TRUE
    )
}


###### 1.8. Severity Formatting ####

.anon_format_severity = function(
    severity
) {

    if (
        is.null(severity) ||
        length(severity) != 1L ||
        is.na(severity)
    ) {

        return("None detected")

    }

    severity
}


#### 2. AnonymiseR Result Header ####

.anon_print_header = function(
    version,
    title
) {

    cat(

        "\nAnonymiseR ",

        version,

        "\n",

        sep = ""
    )

    .anon_print_separator()

    cat(
        title,
        "\n"
    )

    invisible(NULL)
}


#### 3. Dataset Dimension Output ####

.anon_print_dimensions = function(
    metadata
) {

    .anon_print_heading(
        "Dataset dimensions"
    )

    .anon_print_field(

        label = "Original",

        value = .anon_format_dimensions(

            n = metadata$n_original,

            p = metadata$p_original
        )
    )

    .anon_print_field(

        label = "Requested",

        value = .anon_format_dimensions(

            n = metadata$n_requested,

            p = metadata$p_requested
        )
    )

    .anon_print_field(

        label = "Generated",

        value = .anon_format_dimensions(

            n = metadata$n_generated,

            p = metadata$p_generated
        )
    )

    invisible(NULL)
}


#### 4. Variable Selection Output ####

.anon_print_selection_counts = function(
    selection
) {

    .anon_print_heading(
        "Variable handling"
    )

    .anon_print_field(

        label = "Anonymise",

        value = .anon_format_count(
            selection$anonymise
        )
    )

    .anon_print_field(

        label = "Preserve",

        value = .anon_format_count(
            selection$preserve
        )
    )

    .anon_print_field(

        label = "Transform",

        value = .anon_format_count(
            selection$transform
        )
    )

    .anon_print_field(

        label = "Exclude",

        value = .anon_format_count(
            selection$exclude
        )
    )

    invisible(NULL)
}


#### 5. Configuration Output ####

.anon_print_configuration = function(
    specification
) {

    .anon_print_heading(
        "Configuration"
    )

    .anon_print_field(

        label = "Generation strategy",

        value = specification$method
    )

    .anon_print_field(

        label = "Dataset structure",

        value = specification$structure
    )

    .anon_print_field(

        label = "Missingness strategy",

        value = specification$missing
    )

    .anon_print_field(

        label = "Privacy framework",

        value = specification$privacy
    )

    invisible(NULL)
}


#### 6. Assessment Status Output ####

.anon_print_assessment_status = function(
    utility,
    privacy,
    metadata
) {

    .anon_print_heading(
        "Assessment"
    )

    .anon_print_field(

        label = "Statistical utility",

        value = .anon_format_status(
            utility$status
        )
    )

    .anon_print_field(

        label = "Privacy assessment",

        value = .anon_format_status(
            privacy$assessment
        )
    )

    .anon_print_field(

        label = "Highest severity",

        value = .anon_format_severity(
            privacy$summary$maximum_severity
        )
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
            metadata$export_eligible
        )
    )

    invisible(NULL)
}


#### 7. Generation Status Notice ####

.anon_print_generation_notice = function(
    generation
) {

    if (
        identical(
            generation$status,
            "not_implemented"
        )
    ) {

        cat(
            "\nSynthetic data generation has not yet been implemented.\n"
        )

    } else if (
        !isTRUE(generation$performed)
    ) {

        cat(
            "\nSynthetic data generation has not been performed.\n"
        )

    }

    invisible(NULL)
}


#### 8. Main AnonymiseR Print Method ####

#' Print an AnonymiseR Result
#'
#' Display a concise overview of an anonymisation result
#' without automatically displaying data records.
#'
#' @param x An object of class anonymiser.
#' @param ... Additional arguments, currently unused.
#'
#' @return The original object, invisibly.
#'
#' @export

print.anonymiser = function(
    x,
    ...
) {

    .anon_print_anonymiser_base(
        x,
        ...
    )

    .anon_print_public_result_report(

        report = anonymiser_report(x),

        details = FALSE

    )

    invisible(x)
}


.anon_print_anonymiser_base = function(
    x,
    ...
) {

    ###### 8.1. Validate Result Object ####

    .anon_validate_anonymiser(x)


    ###### 8.2. Print Header ####

    .anon_print_header(

        version = x$version,

        title = "Anonymisation Result"
    )


    ###### 8.3. Processing Status ####

    cat("\n")

    .anon_print_field(

        label = "Status",

        value = .anon_format_status(
            x$metadata$status
        )
    )

    .anon_print_field(

        label = "Generation performed",

        value = .anon_format_logical(
            x$generation$performed
        )
    )


    ###### 8.4. Dataset Dimensions ####

    .anon_print_dimensions(
        x$metadata
    )


    ###### 8.5. Variable Handling ####

    .anon_print_selection_counts(
        x$selection$summary
    )


    ###### 8.6. Configuration ####

    .anon_print_configuration(
        x$specification
    )


    ###### 8.7. Assessment Status ####

    .anon_print_assessment_status(

        utility = x$utility,

        privacy = x$privacy,

        metadata = x$metadata
    )


    ###### 8.8. Generation Notice ####

    .anon_print_generation_notice(
        x$generation
    )


    ###### 8.9. Footer ####

    cat(
        "\nUse summary() for detailed diagnostics.\n"
    )

    .anon_print_separator()


    ###### 8.10. Invisible Return ####

    invisible(x)
}


#### 9. Individual Privacy Warning Print Method ####

#' Print an AnonymiseR Privacy Warning
#'
#' Display the severity, code and recommendation
#' associated with a structured privacy warning.
#'
#' @param x An object of class anonymiser_privacy_warning.
#' @param ... Additional arguments, currently unused.
#'
#' @return The original object, invisibly.
#'
#' @export

print.anonymiser_privacy_warning = function(
    x,
    ...
) {

    .anon_validate_warning(x)

    cat(

        "[",

        x$severity,

        "] ",

        x$code,

        "\n",

        sep = ""
    )

    cat(

        x$message,

        "\n",

        sep = ""
    )

    if (length(x$variables) > 0L) {

        .anon_print_field(

            label = "Variables",

            value = x$variables
        )

    }

    if (!is.null(x$recommendation)) {

        .anon_print_field(

            label = "Recommendation",

            value = x$recommendation
        )

    }

    .anon_print_field(

        label = "Blocking",

        value = .anon_format_logical(
            x$blocking
        )
    )

    invisible(x)
}


#### 10. Privacy Warning Counts ####

.anon_print_warning_counts = function(
    summary
) {

    .anon_print_field(

        label = "Critical",

        value = .anon_format_count(
            summary$critical
        )
    )

    .anon_print_field(

        label = "High",

        value = .anon_format_count(
            summary$high
        )
    )

    .anon_print_field(

        label = "Medium",

        value = .anon_format_count(
            summary$medium
        )
    )

    .anon_print_field(

        label = "Low",

        value = .anon_format_count(
            summary$low
        )
    )

    .anon_print_field(

        label = "Information",

        value = .anon_format_count(
            summary$info
        )
    )

    .anon_print_field(

        label = "Total",

        value = .anon_format_count(
            summary$total
        )
    )

    .anon_print_field(

        label = "Blocking",

        value = .anon_format_count(
            summary$blocking
        )
    )

    invisible(NULL)
}


#### 11. Privacy Assessment Print Method ####

#' Print an AnonymiseR Privacy Assessment
#'
#' Display a structured overview of privacy diagnostics
#' and preliminary export restrictions.
#'
#' @param x An object of class anonymiser_privacy_assessment.
#' @param ... Additional arguments, currently unused.
#'
#' @return The original object, invisibly.
#'
#' @export

print.anonymiser_privacy_assessment = function(
    x,
    ...
) {

    ###### 11.1. Validate Warning Collection ####

    .anon_validate_warning_collection(
        x$warnings
    )


    ###### 11.2. Assessment Header ####

    cat(
        "\nAnonymiseR - Privacy Assessment\n"
    )

    .anon_print_separator()

    .anon_print_field(

        label = "Assessment",

        value = .anon_format_status(
            x$assessment
        )
    )

    .anon_print_field(

        label = "Assessment complete",

        value = .anon_format_logical(
            x$assessment_complete
        )
    )


    ###### 11.3. Warning Summary ####

    .anon_print_heading(
        "Privacy diagnostics"
    )

    .anon_print_warning_counts(
        x$summary
    )


    ###### 11.4. Export Status ####

    .anon_print_heading(
        "Export status"
    )

    .anon_print_field(

        label = "Highest severity",

        value = .anon_format_severity(
            x$summary$maximum_severity
        )
    )

    .anon_print_field(

        label = "External export",

        value = .anon_format_status(
            x$export_status
        )
    )


    ###### 11.5. Individual Diagnostics ####

    if (length(x$warnings) > 0L) {

        .anon_print_heading(
            "Detailed diagnostics"
        )

        warnings = .anon_sort_warnings(
            x$warnings
        )

        for (warning in warnings) {

            cat("\n")

            print(warning)

        }

    } else {

        cat(
            "\nNo privacy warnings were detected.\n"
        )

    }


    ###### 11.6. Privacy Notice ####

    cat(

        "\nThe absence of warnings does not establish anonymity.\n",

        sep = ""
    )

    if (!isTRUE(x$assessment_complete)) {

        cat(
            "A comprehensive privacy assessment has not been completed.\n"
        )

    }

    .anon_print_separator()

    invisible(x)
}