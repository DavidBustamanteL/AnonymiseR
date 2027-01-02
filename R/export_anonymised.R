#### 1. Public Export Function ####

#' Export an AnonymiseR Dataset
#'
#' Prepare a generated dataset for deliberate local export
#' through generation-result validation and destination
#' configuration.
#'
#' @param object A completed object of class anonymiser.
#'
#' @param file Character string specifying the requested
#'   local export destination.
#'
#' @param format Optional character string specifying the
#'   export format. Supported formats are \code{"csv"},
#'   \code{"rds"} and \code{"dta"}. If NULL, the format is
#'   inferred from the destination file extension.
#'   Stata DTA export requires the optional haven package.
#'
#' @param overwrite Logical indicating whether overwriting
#'   a previously verified AnonymiseR export is requested.
#'   Defaults to FALSE. Only exports verified through the
#'   current R session's export receipt registry can be
#'   overwritten. Modified and unverified existing files
#'   remain protected.
#'
#' @param acknowledge Logical indicating whether explicit
#'   user acknowledgement is supplied. Defaults to FALSE.
#'   Acknowledgement does not establish anonymity or override
#'   disclosure restrictions.
#'
#' @param dry_run Logical indicating whether export preparation
#'   should be performed without creating a file. Defaults
#'   to FALSE.
#'
#' @details
#' Export validates completed generation results, local
#' destinations, dataset integrity, disclosure-risk findings,
#' structural constraints and release recommendations.
#'
#' Explicit user acknowledgement is required. Acknowledgement
#' cannot override blocking privacy findings or incomplete
#' assessments.
#'
#' When dry_run is TRUE, an export plan is returned without
#' creating a file, including when privacy validation blocks
#' the requested export.
#'
#' Successful export writes the returned dataset only.
#' The complete anonymiser object and local diagnostic
#' information are not included in the exported file.
#'
#' CSV export uses UTF-8 encoding and a reserved missing-value
#' representation, \code{"__ANONYMISER_NA__"}. Numerical
#' values are formatted using up to 17 significant digits.
#' CSV does not intrinsically preserve R storage classes,
#' factor ordering or time-zone information. NA and NaN
#' values share the CSV missing-value representation.
#'
#' RDS export preserves supported R column classes and
#' statistical attributes. Arbitrary attributes and original
#' row names are not included in exported datasets.
#'
#' Stata DTA export requires haven and uses Stata format
#' version 14. Stata storage classes, labelled variables
#' and missing-value representations may differ from
#' their R equivalents.
#'
#' Existing files cannot be overwritten unless they are
#' verified previous AnonymiseR exports registered in the
#' current R session.
#'
#' Export decision information is returned locally and is
#' not automatically written alongside the exported dataset.
#'
#' Successful local file creation does not establish a formal
#' privacy guarantee or independently authorise external
#' disclosure. No information is automatically transmitted.
#'
#' @return An object of class anonymiser_export_plan when
#'   dry_run is TRUE. Successful file creation returns an
#'   object of class anonymiser_export_result containing
#'   configuration, validation and file creation metadata.
#'
#'
#' @seealso
#' \code{\link{anonymise}},
#' \code{\link{anonymised_data}},
#' \code{\link{anonymiser_report}}
#'
#' @export

export_anonymised = function(
    object,
    file,
    format = NULL,
    overwrite = FALSE,
    acknowledge = FALSE,
    dry_run = FALSE
) {

    configuration = tryCatch(

        .anon_public_export_configuration(

            object = object,

            file = file,

            format = format,

            overwrite = overwrite,

            acknowledge = acknowledge,

            dry_run = dry_run

        ),

        anonymiser_error = function(condition) {

            .anon_stop_export_configuration_error(

                condition

            )

        }

    )

    decision = tryCatch(

        .anon_validate_public_export_privacy(

            object = object,

            acknowledge = acknowledge

        ),

        anonymiser_error = function(condition) {

            .anon_stop_export_validation_error(

                condition = condition,

                configuration = configuration

            )

        }

    )

    plan = .anon_create_export_plan(

        configuration = configuration,

        decision = decision

    )

    if (dry_run) {

        return(plan)

    }

    if (isTRUE(decision$blocking)) {

        .anon_stop_export_error(

            message = paste0(

                "Export blocked: ",

                paste(

                    decision$blocking_reasons,

                    collapse = ", "

                ),

                "."

            ),

            code = "ANON-G014",

            metadata = plan$metadata

        )

    }

    if (!decision$acknowledged) {

        .anon_stop_export_error(

            message = paste0(

                "Explicit user acknowledgement is required ",

                "before export."

            ),

            code = "ANON-G014",

            metadata = plan$metadata

        )

    }

    .anon_execute_export_write(

        object = object,

        configuration = configuration,

        plan = plan

    )
}