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
#'   export format. Supported formats are \code{"csv"} and
#'   \code{"rds"}. If NULL, the format is inferred from the
#'   destination file extension.
#'
#' @param overwrite Logical indicating whether overwriting
#'   a previously verified AnonymiseR export is requested.
#'   Defaults to FALSE. Unverified existing files cannot
#'   be overwritten.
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
#' In the current development stage, the function validates
#' generation results, export formats and local destinations.
#' Actual file writing and final privacy-aware export
#' validation are not yet available.
#'
#' Export preparation does not authorise external disclosure.
#' The complete anonymiser object and its local diagnostics
#' are not intended to be exported.
#'
#' Existing files are protected against accidental replacement.
#' The original source file path cannot generally be inferred
#' from an input data frame. Consequently, unverified existing
#' files are protected even when overwrite is requested.
#'
#' No information is automatically uploaded or transmitted.
#' Users remain responsible for the storage location, including
#' whether their operating system synchronises local files.
#'
#' @return An object of class anonymiser_export_plan when
#'   dry_run is TRUE.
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

    configuration = .anon_public_export_configuration(

        object = object,

        file = file,

        format = format,

        overwrite = overwrite,

        acknowledge = acknowledge,

        dry_run = dry_run

    )

    plan = .anon_create_export_plan(

        configuration

    )

    if (dry_run) {

        return(plan)

    }

    .anon_error(

        message = paste0(

            "File writing is not yet available. ",

            "Use dry_run = TRUE to validate the export destination."

        ),

        code = "ANON-G014"

    )
}