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
#' Export preparation validates completed generation results,
#' local destinations and supported export formats.
#'
#' Privacy-aware export validation considers completed privacy
#' assessments, disclosure-risk findings, blocking warnings,
#' preserved identifiers, structural validity and release
#' recommendations.
#'
#' Integrity fingerprints are used to detect changes to the
#' returned dataset and recorded assessment information.
#' Modified or unverifiable results require reassessment.
#'
#' Explicit user acknowledgement is required for export
#' eligibility. Acknowledgement cannot override blocking
#' disclosure findings or incomplete assessments.
#'
#' When dry_run is TRUE, an export plan is returned without
#' creating a file, including when privacy validation blocks
#' the requested export.
#'
#' Actual file writing is not yet available in the current
#' development stage.
#'
#' Export eligibility does not establish a formal privacy
#' guarantee or independently authorise external disclosure.
#' Export operations do not automatically transmit information.
#'
#' @return An object of class anonymiser_export_plan when
#'   dry_run is TRUE, containing destination configuration,
#'   integrity validation, privacy validation, blocking
#'   conditions and export eligibility.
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

    configuration = .anon_public_export_configuration(

        object = object,

        file = file,

        format = format,

        overwrite = overwrite,

        acknowledge = acknowledge,

        dry_run = dry_run

    )

    decision = .anon_validate_public_export_privacy(

        object = object,

        acknowledge = acknowledge

    )

    plan = .anon_create_export_plan(

        configuration = configuration,

        decision = decision

    )

    if (dry_run) {

        return(plan)

    }

    if (isTRUE(decision$blocking)) {

        .anon_error(

            message = paste0(

                "Export blocked: ",

                paste(

                    decision$blocking_reasons,

                    collapse = ", "

                ),

                "."

            ),

            code = "ANON-G014"

        )

    }

    if (!decision$acknowledged) {

        .anon_error(

            message = paste0(

                "Explicit user acknowledgement is required ",

                "before export."

            ),

            code = "ANON-G014"

        )

    }

    .anon_error(

        message = paste0(

            "File writing is not yet available. ",

            "Use dry_run = TRUE to inspect export eligibility."

        ),

        code = "ANON-G014"

    )
}