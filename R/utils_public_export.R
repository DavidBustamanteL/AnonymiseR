#### 1. Export Argument Validation ####

###### 1.1. Export Logical Argument Validation ####

.anon_validate_export_logical = function(
    value,
    argument
) {

    if (
        !is.logical(value) ||
        length(value) != 1L ||
        is.na(value)
    ) {

        .anon_error(

            message = paste0(

                "'",

                argument,

                "' must be a single non-missing logical value."

            ),

            code = "ANON-G013"

        )

    }

    invisible(TRUE)
}


###### 1.2. Export Result Validation ####

.anon_validate_export_result = function(
    object
) {

    .anon_validate_anonymiser(object)

    expected = .anon_public_result_components()

    if (!identical(names(object), expected)) {

        .anon_error(

            message = "Invalid anonymiser result architecture.",

            code = "ANON-G014"

        )

    }

    if (
        !is.data.frame(object$data) ||
        nrow(object$data) < 1L ||
        ncol(object$data) < 1L
    ) {

        .anon_error(

            message = paste0(

                "Export requires a completed generation ",

                "result containing an available dataset."

            ),

            code = "ANON-G014"

        )

    }

    if (
        !identical(
            object$generation$status,
            "generated"
        ) ||
        !isTRUE(
            object$metadata$generation_complete
        )
    ) {

        .anon_error(

            message = "Incomplete generation results cannot be exported.",

            code = "ANON-G014"

        )

    }

    if (
        is.null(names(object$data)) ||
        anyNA(names(object$data)) ||
        any(!nzchar(names(object$data))) ||
        anyDuplicated(names(object$data)) > 0L
    ) {

        .anon_error(

            message = "The returned dataset contains invalid variable names.",

            code = "ANON-G014"

        )

    }

    architecture = object$metadata$result_architecture

    if (
        !is.list(architecture) ||
        !isTRUE(architecture$data_available) ||
        !isTRUE(architecture$generation_complete) ||
        !isTRUE(architecture$retention$valid)
    ) {

        .anon_error(

            message = "The result architecture does not support export validation.",

            code = "ANON-G014"

        )

    }

    if (
        !isTRUE(

            architecture$n_returned ==
                nrow(object$data)

        ) ||
        !isTRUE(

            architecture$p_returned ==
                ncol(object$data)

        ) ||
        !identical(

            architecture$returned_variables,

            names(object$data)

        )
    ) {

        .anon_error(

            message = paste0(

                "The returned dataset is inconsistent ",

                "with its recorded result architecture."

            ),

            code = "ANON-G014"

        )

    }

    .anon_validate_public_result_retention(

        object = object

    )

    invisible(TRUE)
}


#### 2. Export Format Configuration ####

###### 2.1. Supported Export Formats ####

.anon_supported_export_formats = function() {

    c(

        "csv",

        "rds",

        "dta"

    )
}


###### 2.2. Export File Extension ####

.anon_export_file_extension = function(
    file
) {

    filename = basename(file)

    if (!grepl("\\.[^.]+$", filename)) {

        .anon_error(

            message = "The export destination must contain a supported file extension.",

            code = "ANON-G013"

        )

    }

    tolower(

        sub(

            "^.*\\.",

            "",

            filename

        )

    )
}


###### 2.3. Export Format Resolution ####

.anon_resolve_export_format = function(
    file,
    format = NULL
) {

    extension = .anon_export_file_extension(file)

    supported = .anon_supported_export_formats()

    if (is.null(format)) {

        format = extension

    }

    if (
        !is.character(format) ||
        length(format) != 1L ||
        is.na(format) ||
        !nzchar(format)
    ) {

        .anon_error(

            message = "The export format must be a single character string.",

            code = "ANON-G013"

        )

    }

    format = tolower(format)

    if (!format %in% supported) {

        .anon_error(

            message = paste0(

                "Unsupported export format. Supported formats are: ",

                paste(supported, collapse = ", "),

                "."

            ),

            code = "ANON-G013"

        )

    }

    if (!identical(extension, format)) {

        .anon_error(

            message = paste0(

                "The requested export format does not match ",

                "the destination file extension."

            ),

            code = "ANON-G013"

        )

    }

    format
}


#### 3. Export Destination Validation ####

###### 3.1. Export Path Validation ####

.anon_validate_export_path = function(
    file
) {

    if (
        !is.character(file) ||
        length(file) != 1L ||
        is.na(file) ||
        !nzchar(trimws(file))
    ) {

        .anon_error(

            message = "The export destination must be a single non-empty file path.",

            code = "ANON-G013"

        )

    }

    if (grepl("[[:cntrl:]]", file)) {

        .anon_error(

            message = "The export destination contains invalid control characters.",

            code = "ANON-G013"

        )

    }

    if (
        grepl(

            "^[[:alpha:]][[:alnum:]+.-]*://",

            file

        ) ||
        startsWith(file, "//") ||
        startsWith(file, "\\\\")
    ) {

        .anon_error(

            message = "Remote export destinations are not supported.",

            code = "ANON-G013"

        )

    }

    if (
        endsWith(file, "/") ||
        endsWith(file, "\\")
    ) {

        .anon_error(

            message = "The export destination must identify a file, not a directory.",

            code = "ANON-G013"

        )

    }

    invisible(TRUE)
}


###### 3.2. Export Filename Validation ####

.anon_validate_export_filename = function(
    filename
) {

    if (
        !nzchar(filename) ||
        !identical(
            filename,
            trimws(filename)
        ) ||
        grepl(
            '[:*?"<>|]',
            filename
        ) ||
        endsWith(filename, ".")
    ) {

        .anon_error(

            message = "The export destination contains an invalid filename.",

            code = "ANON-G013"

        )

    }

    stem = toupper(

        sub(

            "\\..*$",

            "",

            filename

        )

    )

    if (

        grepl(

            "^(CON|PRN|AUX|NUL|COM[1-9]|LPT[1-9])$",

            stem

        )

    ) {

        .anon_error(

            message = "The export destination uses a reserved filename.",

            code = "ANON-G013"

        )

    }

    invisible(TRUE)
}


###### 3.3. Export Destination Resolution ####

.anon_resolve_export_destination = function(
    file
) {

    .anon_validate_export_path(file)

    expanded = path.expand(file)

    filename = basename(expanded)

    .anon_validate_export_filename(filename)

    parent = dirname(expanded)

    if (!dir.exists(parent)) {

        .anon_error(

            message = "The export destination directory does not exist.",

            code = "ANON-G013"

        )

    }

    parent = normalizePath(

        parent,

        winslash = "/",

        mustWork = TRUE

    )

    destination = file.path(

        parent,

        filename

    )

    .anon_validate_export_path(destination)

    if (dir.exists(destination)) {

        .anon_error(

            message = "The export destination identifies an existing directory.",

            code = "ANON-G013"

        )

    }

    link = Sys.readlink(destination)

    if (
        length(link) == 1L &&
        !is.na(link) &&
        nzchar(link)
    ) {

        .anon_error(

            message = "Symbolic links are not supported as export destinations.",

            code = "ANON-G013"

        )

    }

    if (file.access(parent, mode = 2L) != 0L) {

        .anon_error(

            message = "The export destination directory is not writable.",

            code = "ANON-G013"

        )

    }

    destination
}


###### 3.4. Existing Destination Protection ####

.anon_validate_export_overwrite = function(
    file,
    overwrite = FALSE
) {

    .anon_validate_export_logical(

        value = overwrite,

        argument = "overwrite"

    )

    if (!file.exists(file)) {

        return(invisible(TRUE))

    }

    if (!overwrite) {

        .anon_error(

            message = paste0(

                "The export destination already exists. ",

                "Overwriting was not requested."

            ),

            code = "ANON-G013"

        )

    }

    if (!.anon_verify_export_receipt(file)) {

        .anon_error(

            message = paste0(

                "An existing file cannot be overwritten without ",

                "verification that it is a previous AnonymiseR export."

            ),

            code = "ANON-G013"

        )

    }

    invisible(TRUE)
}


#### 4. Export Configuration ####

###### 4.1. Resolve Public Export Configuration ####

.anon_public_export_configuration = function(
    object,
    file,
    format,
    overwrite,
    acknowledge,
    dry_run
) {

    .anon_validate_export_logical(

        value = overwrite,

        argument = "overwrite"

    )

    .anon_validate_export_logical(

        value = acknowledge,

        argument = "acknowledge"

    )

    .anon_validate_export_logical(

        value = dry_run,

        argument = "dry_run"

    )

    .anon_validate_export_result(object)

    destination = .anon_resolve_export_destination(

        file

    )

    format = .anon_resolve_export_format(

        file = destination,

        format = format

    )

    .anon_validate_export_overwrite(

        file = destination,

        overwrite = overwrite

    )

    list(

        file = destination,

        format = format,

        overwrite = overwrite,

        acknowledge = acknowledge,

        dry_run = dry_run,

        n = nrow(object$data),

        p = ncol(object$data),

        local_only = TRUE

    )
}


###### 4.2. Privacy-Aware Export Plan ####

.anon_create_export_plan = function(
    configuration,
    decision
) {

    execution_status = .anon_export_execution_status(

        configuration = configuration,

        decision = decision

    )

    metadata = .anon_create_export_decision_metadata(

        configuration = configuration,

        decision = decision,

        execution_status = execution_status

    )

    structure(

        list(

            status = decision$status,

            file = configuration$file,

            format = configuration$format,

            overwrite_requested = configuration$overwrite,

            acknowledgement_requested =

                configuration$acknowledge,

            dry_run = configuration$dry_run,

            n = configuration$n,

            p = configuration$p,

            generation_validated = TRUE,

            destination_validated = TRUE,

            privacy_validation_performed =

                decision$performed,

            validation = decision,

            export_eligible = decision$export_eligible,

            export_authorised = FALSE,

            file_created = FALSE,

            local_only = TRUE,

            metadata = metadata

        ),

        class = "anonymiser_export_plan"

    )
}


#### 5. Export Integrity Protection ####

###### 5.1. Export Fingerprint Calculation ####

.anon_export_fingerprint = function(
    object
) {

    digest::digest(

        serialize(

            object,

            connection = NULL,

            ascii = FALSE,

            xdr = TRUE,

            version = 2L

        ),

        algo = "sha256",

        serialize = FALSE

    )
}


###### 5.2. Export Assessment Payload ####

.anon_export_assessment_payload = function(
    object
) {

    payload = object[

        names(object) != "data"

    ]

    payload$metadata$export_integrity = NULL

    payload
}


###### 5.3. Construct Export Integrity Record ####

.anon_create_export_integrity = function(
    object
) {

    available =

        is.data.frame(object$data) &&

        nrow(object$data) > 0L &&

        ncol(object$data) > 0L

    list(

        version = 1L,

        algorithm = "sha256",

        performed = available,

        status = if (available) {

            "recorded"

        } else {

            "unavailable"

        },

        data_fingerprint = if (available) {

            .anon_export_fingerprint(

                object$data

            )

        } else {

            NULL

        },

        assessment_fingerprint = if (available) {

            .anon_export_fingerprint(

                .anon_export_assessment_payload(

                    object

                )

            )

        } else {

            NULL

        },

        local_only = TRUE,

        authenticated = FALSE

    )
}


###### 5.4. Validate Recorded Fingerprint ####

.anon_validate_recorded_fingerprint = function(
    fingerprint
) {

    is.character(fingerprint) &&

        length(fingerprint) == 1L &&

        !is.na(fingerprint) &&

        grepl(

            "^[0-9a-f]{64}$",

            fingerprint

        )
}


###### 5.5. Assess Export Integrity ####

.anon_assess_export_integrity = function(
    object
) {

    recorded = object$metadata$export_integrity

    available =

        is.list(recorded) &&

        identical(recorded$version, 1L) &&

        identical(recorded$algorithm, "sha256") &&

        isTRUE(recorded$performed) &&

        .anon_validate_recorded_fingerprint(

            recorded$data_fingerprint

        ) &&

        .anon_validate_recorded_fingerprint(

            recorded$assessment_fingerprint

        ) &&

        is.data.frame(object$data)

    if (!available) {

        return(

            list(

                available = FALSE,

                performed = FALSE,

                valid = FALSE,

                status = "unavailable",

                data_matches = FALSE,

                assessment_matches = FALSE,

                reassessment_required = TRUE,

                local_only = TRUE

            )

        )

    }

    data_matches = identical(

        recorded$data_fingerprint,

        .anon_export_fingerprint(

            object$data

        )

    )

    assessment_matches = identical(

        recorded$assessment_fingerprint,

        .anon_export_fingerprint(

            .anon_export_assessment_payload(

                object

            )

        )

    )

    valid =

        data_matches &&

        assessment_matches

    list(

        available = TRUE,

        performed = TRUE,

        valid = valid,

        status = if (valid) {

            "verified"

        } else {

            "modified"

        },

        data_matches = data_matches,

        assessment_matches = assessment_matches,

        reassessment_required = !valid,

        local_only = TRUE

    )
}


#### 6. Privacy-Aware Export Validation ####

###### 6.1. Preserved Identifier Assessment ####

.anon_export_preserved_identifier_assessment = function(
    object
) {

    preserved = intersect(

        object$selection$preserve,

        names(object$data)

    )

    if (length(preserved) == 0L) {

        return(

            list(

                available = TRUE,

                detected = FALSE,

                count = 0L

            )

        )

    }

    classification = object$types$types

    required = c(

        "variable",

        "type",

        "potential_identifier"

    )

    if (
        !is.data.frame(classification) ||
        !all(required %in% names(classification))
    ) {

        return(

            list(

                available = FALSE,

                detected = FALSE,

                count = 0L

            )

        )

    }

    positions = match(

        preserved,

        classification$variable

    )

    if (

        anyNA(positions) ||

        anyNA(

            classification$type[positions]

        ) ||

        anyNA(

            classification$potential_identifier[positions]

        )

    ) {

        return(

            list(

                available = FALSE,

                detected = FALSE,

                count = 0L

            )

        )

    }

    identifiers =

        classification$type[positions] == "identifier" |

        classification$potential_identifier[positions]

    list(

        available = TRUE,

        detected = any(identifiers),

        count = sum(identifiers)

    )
}


###### 6.2. Export Warning Assessment ####

.anon_export_warning_assessment = function(
    object
) {

    warnings = object$warnings

    severity = vapply(

        warnings,

        function(warning) {

            .anon_public_report_status(

                warning$severity,

                default = "unknown"

            )

        },

        character(1)

    )

    blocking = vapply(

        warnings,

        function(warning) {

            isTRUE(warning$blocking)

        },

        logical(1)

    )

    list(

        total = length(warnings),

        blocking = sum(blocking),

        critical = sum(severity == "critical"),

        high = sum(severity == "high"),

        unknown = sum(severity == "unknown")

    )
}


###### 6.3. Export Structural Assessment ####

.anon_export_structural_assessment = function(
    object
) {

    metadata = object$metadata

    constraints = object$generation$constraints

    requested =

        length(object$specification$constraints) > 0L ||

        length(object$specification$constraint_rules) > 0L ||

        isTRUE(constraints$requested)

    constraints_complete = if (requested) {

        isTRUE(constraints$performed) &&

            isTRUE(constraints$constraints_validated) &&

            isTRUE(constraints$violations_assessed)

    } else {

        TRUE

    }

    final_structure_complete =

        isTRUE(metadata$final_structure_validated) &&

        isTRUE(metadata$final_structure_complete)

    list(

        constraints_requested = requested,

        constraints_complete = constraints_complete,

        final_structure_validated =

            isTRUE(metadata$final_structure_validated),

        final_structure_complete = final_structure_complete,

        complete =

            constraints_complete &&

            final_structure_complete

    )
}


###### 6.4. Collect Export Privacy Evidence ####

.anon_collect_export_privacy_evidence = function(
    object
) {

    metadata = object$metadata

    privacy = object$privacy

    list(

        assessment_requested =

            isTRUE(metadata$privacy_assessment_requested) &&

            isTRUE(privacy$requested),

        assessment_performed =

            isTRUE(metadata$privacy_assessment_performed) &&

            isTRUE(privacy$performed),

        assessment_complete =

            isTRUE(metadata$privacy_assessment_complete) &&

            isTRUE(privacy$assessment_complete),

        assessment_status =

            .anon_public_report_status(

                privacy$status

            ),

        variable_roles_complete = isTRUE(

            metadata$privacy_roles_complete

        ),

        output_scope_complete = isTRUE(

            metadata$privacy_output_scope_complete

        ),

        risk_level = .anon_public_report_status(

            metadata$privacy_risk_level,

            default = "unknown"

        ),

        release_status = .anon_public_report_status(

            metadata$release_status,

            default = "not_assessed"

        ),

        release_nonblocking = identical(

            metadata$release_blocking,

            FALSE

        ),

        release_assessment_complete = identical(

            metadata$release_assessment_incomplete,

            FALSE

        ),

        manual_review_required = isTRUE(

            metadata$manual_review_required

        ),

        warnings = .anon_export_warning_assessment(

            object

        ),

        identifiers =

            .anon_export_preserved_identifier_assessment(

                object

            ),

        structure =

            .anon_export_structural_assessment(

                object

            )

    )
}


###### 6.5. Evaluate Export Blocking Conditions ####

.anon_export_blocking_conditions = function(
    evidence,
    integrity
) {

    blocking = character(0)

    if (!isTRUE(integrity$valid)) {

        if (!isTRUE(integrity$available)) {

            blocking = c(

                blocking,

                "missing_integrity_record"

            )

        } else {

            if (!isTRUE(integrity$data_matches)) {

                blocking = c(

                    blocking,

                    "modified_dataset"

                )

            }

            if (!isTRUE(integrity$assessment_matches)) {

                blocking = c(

                    blocking,

                    "modified_assessment"

                )

            }

        }

    }

    if (!isTRUE(evidence$assessment_requested)) {

        blocking = c(

            blocking,

            "privacy_assessment_disabled"

        )

    }

    if (!isTRUE(evidence$assessment_performed)) {

        blocking = c(

            blocking,

            "privacy_assessment_not_performed"

        )

    }

    if (!isTRUE(evidence$assessment_complete)) {

        blocking = c(

            blocking,

            "privacy_assessment_incomplete"

        )

    }

    if (

        !evidence$assessment_status %in%

            c("assessed", "complete", "completed")

    ) {

        blocking = c(

            blocking,

            "privacy_assessment_status_unavailable"

        )

    }

    if (!isTRUE(evidence$variable_roles_complete)) {

        blocking = c(

            blocking,

            "privacy_roles_incomplete"

        )

    }

    if (!isTRUE(evidence$output_scope_complete)) {

        blocking = c(

            blocking,

            "privacy_output_scope_incomplete"

        )

    }

    if (identical(evidence$risk_level, "critical")) {

        blocking = c(

            blocking,

            "critical_disclosure_risk"

        )

    } else if (identical(evidence$risk_level, "high")) {

        blocking = c(

            blocking,

            "high_disclosure_risk"

        )

    } else if (

        !evidence$risk_level %in%

            c("low", "moderate", "medium")

    ) {

        blocking = c(

            blocking,

            "disclosure_risk_unavailable"

        )

    }

    if (!isTRUE(evidence$release_nonblocking)) {

        blocking = c(

            blocking,

            "release_recommendation_blocking"

        )

    }

    if (!isTRUE(evidence$release_assessment_complete)) {

        blocking = c(

            blocking,

            "release_assessment_incomplete"

        )

    }

    if (

        evidence$release_status %in% c(

            "not_assessed",

            "not_requested",

            "disabled",

            "unknown",

            "unavailable",

            "failed",

            "incomplete",

            "blocked",

            "not_eligible"

        )

    ) {

        blocking = c(

            blocking,

            "release_status_unfavourable"

        )

    }

    if (evidence$warnings$blocking > 0L) {

        blocking = c(

            blocking,

            "blocking_privacy_warnings"

        )

    }

    if (evidence$warnings$critical > 0L) {

        blocking = c(

            blocking,

            "critical_privacy_warnings"

        )

    }

    if (evidence$warnings$high > 0L) {

        blocking = c(

            blocking,

            "high_privacy_warnings"

        )

    }

    if (evidence$warnings$unknown > 0L) {

        blocking = c(

            blocking,

            "unknown_warning_severity"

        )

    }

    if (!isTRUE(evidence$identifiers$available)) {

        blocking = c(

            blocking,

            "preserved_identifier_assessment_unavailable"

        )

    }

    if (isTRUE(evidence$identifiers$detected)) {

        blocking = c(

            blocking,

            "preserved_identifier_detected"

        )

    }

    if (!isTRUE(evidence$structure$complete)) {

        blocking = c(

            blocking,

            "structural_validation_incomplete"

        )

    }

    unique(blocking)
}


###### 6.6. Construct Export Privacy Decision ####

.anon_construct_export_privacy_decision = function(
    evidence,
    integrity,
    acknowledge = FALSE
) {

    blocking = .anon_export_blocking_conditions(

        evidence = evidence,

        integrity = integrity

    )

    privacy_eligible = length(blocking) == 0L

    acknowledged = isTRUE(acknowledge)

    export_eligible =

        privacy_eligible &&

        acknowledged

    status = if (!privacy_eligible) {

        "blocked"

    } else if (!acknowledged) {

        "review_required"

    } else {

        "eligible"

    }

    list(

        status = status,

        performed = TRUE,

        assessment_status = evidence$assessment_status,

        assessment_complete = evidence$assessment_complete,

        risk_level = evidence$risk_level,

        release_status = evidence$release_status,

        warning_count = evidence$warnings$total,

        preserved_identifier_count = evidence$identifiers$count,

        structural_validation_complete =

            evidence$structure$complete,

        integrity = integrity,

        blocking_reasons = blocking,

        n_blocking_reasons = length(blocking),

        blocking = !privacy_eligible,

        user_review_required = TRUE,

        acknowledged = acknowledged,

        privacy_eligible = privacy_eligible,

        export_eligible = export_eligible,

        export_authorised = FALSE,

        formal_privacy_guarantee = FALSE,

        local_only = TRUE

    )
}


###### 6.7. Validate Public Export Privacy ####

.anon_validate_public_export_privacy = function(
    object,
    acknowledge = FALSE
) {

    .anon_validate_export_logical(

        value = acknowledge,

        argument = "acknowledge"

    )

    integrity = .anon_assess_export_integrity(

        object

    )

    evidence = .anon_collect_export_privacy_evidence(

        object

    )

    .anon_construct_export_privacy_decision(

        evidence = evidence,

        integrity = integrity,

        acknowledge = acknowledge

    )
}


#### 7. Export Decision Metadata ####

###### 7.1. Export Execution Status ####

.anon_export_execution_status = function(
    configuration,
    decision
) {

    if (isTRUE(configuration$dry_run)) {

        return("dry_run")

    }

    if (isTRUE(decision$blocking)) {

        return("blocked")

    }

    if (!isTRUE(decision$acknowledged)) {

        return("review_required")

    }

    "ready_to_write"
}


###### 7.2. Export Decision Timestamp ####

.anon_export_decision_timestamp = function() {

    format(

        Sys.time(),

        format = "%Y-%m-%dT%H:%M:%OS3Z",

        tz = "UTC"

    )
}


###### 7.3. Export Failure Code ####

.anon_export_failure_code = function(
    code
) {

    if (
        !is.character(code) ||
        length(code) != 1L ||
        is.na(code) ||
        !grepl(
            "^ANON-[A-Z][0-9]+$",
            code
        )
    ) {

        return(NA_character_)

    }

    code
}


###### 7.4. Construct Export Decision Metadata ####

.anon_create_export_decision_metadata = function(
    configuration = NULL,
    decision = NULL,
    execution_status,
    failure_code = NULL
) {

    configuration_available = is.list(

        configuration

    )

    decision_available = is.list(

        decision

    )

    blocking_reasons = if (

        decision_available &&

        is.character(decision$blocking_reasons)

    ) {

        decision$blocking_reasons

    } else {

        character(0)

    }

    list(

        schema_version = "1.0.0",

        package_version = as.character(

            utils::packageVersion(

                "AnonymiseR"

            )

        ),

        recorded_at =

            .anon_export_decision_timestamp(),

        configuration_validated =

            configuration_available,

        destination_validated =

            configuration_available,

        generation_validated =

            configuration_available,

        privacy_validation_performed =

            decision_available &&

            isTRUE(decision$performed),

        decision_status =

            .anon_public_report_status(

                decision$status,

                default = "not_validated"

            ),

        execution_status = execution_status,

        assessment_status =

            .anon_public_report_status(

                decision$assessment_status,

                default = "not_assessed"

            ),

        assessment_complete = isTRUE(

            decision$assessment_complete

        ),

        risk_level = .anon_public_report_status(

            decision$risk_level,

            default = "unknown"

        ),

        release_status = .anon_public_report_status(

            decision$release_status,

            default = "not_assessed"

        ),

        integrity_status =

            .anon_public_report_status(

                decision$integrity$status,

                default = "not_validated"

            ),

        integrity_verified = isTRUE(

            decision$integrity$valid

        ),

        reassessment_required = isTRUE(

            decision$integrity$reassessment_required

        ),

        structural_validation_complete = isTRUE(

            decision$structural_validation_complete

        ),

        blocking = isTRUE(

            decision$blocking

        ),

        blocking_reasons = blocking_reasons,

        n_blocking_reasons = length(

            blocking_reasons

        ),

        acknowledgement_requested = if (

            configuration_available

        ) {

            isTRUE(configuration$acknowledge)

        } else {

            NA

        },

        acknowledged = isTRUE(

            decision$acknowledged

        ),

        privacy_eligible = isTRUE(

            decision$privacy_eligible

        ),

        export_eligible = isTRUE(

            decision$export_eligible

        ),

        export_authorised = FALSE,

        file = if (configuration_available) {

            configuration$file

        } else {

            NULL

        },

        format = if (configuration_available) {

            configuration$format

        } else {

            NULL

        },

        overwrite_requested = if (

            configuration_available

        ) {

            isTRUE(configuration$overwrite)

        } else {

            NA

        },

        dry_run = if (configuration_available) {

            isTRUE(configuration$dry_run)

        } else {

            NA

        },

        n = if (configuration_available) {

            configuration$n

        } else {

            NA_integer_

        },

        p = if (configuration_available) {

            configuration$p

        } else {

            NA_integer_

        },

        file_creation_status = "not_attempted",

        file_creation_attempted = FALSE,

        file_created = FALSE,

        file_verified = FALSE,

        failure_code = .anon_export_failure_code(

            failure_code

        ),

        local_only = TRUE,

        original_records_retained = FALSE,

        dataset_fingerprints_retained = FALSE,

        individual_diagnostics_retained = FALSE,

        formal_privacy_guarantee = FALSE

    )
}


###### 7.5. Attach Export Error Metadata ####

.anon_stop_export_condition = function(
    condition,
    metadata
) {

    metadata$failure_code =

        .anon_export_failure_code(

            condition[["code", exact = TRUE]]

        )

    condition[["export_metadata"]] = metadata

    stop(condition)
}


###### 7.6. Structured Export Error ####

.anon_stop_export_error = function(
    message,
    code,
    metadata
) {

    tryCatch(

        .anon_error(

            message = message,

            code = code

        ),

        anonymiser_error = function(condition) {

            .anon_stop_export_condition(

                condition = condition,

                metadata = metadata

            )

        }

    )
}


###### 7.7. Export Configuration Error Handling ####

.anon_stop_export_configuration_error = function(
    condition
) {

    metadata = .anon_create_export_decision_metadata(

        execution_status = "configuration_failed",

        failure_code = condition[["code", exact = TRUE]]

    )

    .anon_stop_export_condition(

        condition = condition,

        metadata = metadata

    )
}


###### 7.8. Export Privacy Validation Error Handling ####

.anon_stop_export_validation_error = function(
    condition,
    configuration
) {

    metadata = .anon_create_export_decision_metadata(

        configuration = configuration,

        execution_status = "validation_failed",

        failure_code = condition[["code", exact = TRUE]]

    )

    .anon_stop_export_condition(

        condition = condition,

        metadata = metadata

    )
}


#### 8. Verified Export Receipts ####

###### 8.1. Local Export Receipt Registry ####

.anon_export_receipts = new.env(

    parent = emptyenv()

)


###### 8.2. Exported File Fingerprint ####

.anon_export_file_fingerprint = function(
    file
) {

    digest::digest(

        object = file,

        algo = "sha256",

        serialize = FALSE,

        file = TRUE

    )
}


###### 8.3. Register Verified Export ####

.anon_register_export_receipt = function(
    file,
    format,
    fingerprint
) {

    receipt = list(

        file = file,

        format = format,

        fingerprint = fingerprint,

        recorded_at =

            .anon_export_decision_timestamp(),

        local_only = TRUE

    )

    assign(

        x = file,

        value = receipt,

        envir = .anon_export_receipts

    )

    invisible(TRUE)
}


###### 8.4. Verify Previous Export ####

.anon_verify_export_receipt = function(
    file
) {

    if (

        !file.exists(file) ||

        !exists(

            file,

            envir = .anon_export_receipts,

            inherits = FALSE

        )

    ) {

        return(FALSE)

    }

    receipt = get(

        file,

        envir = .anon_export_receipts,

        inherits = FALSE

    )

    fingerprint = tryCatch(

        .anon_export_file_fingerprint(file),

        error = function(condition) {

            NULL

        }

    )

    !is.null(fingerprint) &&

        identical(

            fingerprint,

            receipt$fingerprint

        )
}


#### 9. Export Dataset and Format Writers ####

###### 9.1. Prepare Export Dataset ####

.anon_prepare_export_dataset = function(
    data
) {

    if (
        !is.data.frame(data) ||
        nrow(data) < 1L ||
        ncol(data) < 1L
    ) {

        .anon_error(

            message = "A non-empty dataset is required for export.",

            code = "ANON-G014"

        )

    }

    supported_classes = c(

        "numeric",

        "integer",

        "logical",

        "character",

        "factor",

        "ordered",

        "Date",

        "POSIXct",

        "POSIXt",

        "difftime"

    )

    supported_attributes = c(

        "class",

        "levels",

        "tzone",

        "units"

    )

    columns = lapply(

        data,

        function(column) {

            if (
                !is.atomic(column) ||
                !is.null(dim(column)) ||
                !all(class(column) %in% supported_classes)
            ) {

                .anon_error(

                    message = paste0(

                        "The dataset contains a column class ",

                        "that is not supported for export."

                    ),

                    code = "ANON-G013"

                )

            }

            column_attributes = attributes(column)

            attributes(column) =

                column_attributes[

                    intersect(

                        names(column_attributes),

                        supported_attributes

                    )

                ]

            column

        }

    )

    structure(

        columns,

        names = names(data),

        row.names = seq_len(nrow(data)),

        class = "data.frame"

    )
}


###### 9.2. CSV Missing-Value Representation ####

.anon_export_csv_missing_marker = function() {

    "__ANONYMISER_NA__"
}


###### 9.3. Prepare CSV Column ####

.anon_prepare_export_csv_column = function(
    column
) {

    missing = is.na(column)

    values = if (

        inherits(column, "Date")

    ) {

        format(

            column,

            format = "%Y-%m-%d"

        )

    } else if (

        inherits(column, "POSIXct")

    ) {

        format(

            column,

            format = "%Y-%m-%dT%H:%M:%OS6Z",

            tz = "UTC"

        )

    } else if (

        inherits(column, "difftime")

    ) {

        trimws(

            formatC(

                as.numeric(column),

                digits = 17L,

                format = "g",

                decimal.mark = "."

            )

        )

    } else if (is.numeric(column)) {

        trimws(

            formatC(

                column,

                digits = 17L,

                format = "g",

                decimal.mark = "."

            )

        )

    } else {

        as.character(column)

    }

    values[missing] = NA_character_

    values
}


###### 9.4. Prepare CSV Dataset ####

.anon_prepare_export_csv = function(
    data
) {

    prepared = lapply(

        data,

        .anon_prepare_export_csv_column

    )

    collision = vapply(

        prepared,

        function(column) {

            any(

                !is.na(column) &

                column == .anon_export_csv_missing_marker()

            )

        },

        logical(1)

    )

    if (any(collision)) {

        .anon_error(

            message = paste0(

                "A dataset value conflicts with the reserved CSV ",

                "missing-value representation. Use RDS export instead."

            ),

            code = "ANON-G013"

        )

    }

    structure(

        prepared,

        names = names(data),

        row.names = seq_len(nrow(data)),

        class = "data.frame"

    )
}

###### 9.5. CSV Export Writer ####

.anon_write_export_csv = function(
    data,
    file
) {

    prepared = .anon_prepare_export_csv(data)

    missing_marker = .anon_export_csv_missing_marker()

    quote_value = function(value) {

        paste0(

            '"',

            gsub(

                '"',

                '""',

                value,

                fixed = TRUE

            ),

            '"'

        )

    }

    columns = lapply(

        seq_along(prepared),

        function(i) {

            values = prepared[[i]]

            missing = is.na(values)

            original = data[[i]]

            quoted =

                is.character(original) ||

                is.factor(original) ||

                inherits(original, "Date") ||

                inherits(original, "POSIXct")

            if (quoted) {

                values = quote_value(values)

            }

            values[missing] = missing_marker

            values

        }

    )

    header = paste(

        quote_value(names(data)),

        collapse = ","

    )

    connection = base::file(

        description = file,

        open = "wt",

        encoding = "UTF-8"

    )

    on.exit(

        close(connection),

        add = TRUE

    )

    writeLines(

        header,

        con = connection,

        sep = "\n"

    )

    if (nrow(data) > 0L) {

        batch_size = 10000L

        starts = seq.int(

            from = 1L,

            to = nrow(data),

            by = batch_size

        )

        for (start in starts) {

            positions = seq.int(

                from = start,

                to = min(

                    start + batch_size - 1L,

                    nrow(data)

                )

            )

            rows = do.call(

                paste,

                c(

                    lapply(

                        columns,

                        function(column) {

                            column[positions]

                        }

                    ),

                    list(sep = ",")

                )

            )

            writeLines(

                rows,

                con = connection,

                sep = "\n"

            )

        }

    }

    invisible(TRUE)
}


###### 9.6. RDS Export Writer ####

.anon_write_export_rds = function(
    data,
    file
) {

    saveRDS(

        object = data,

        file = file,

        compress = TRUE,

        version = 3L

    )

    invisible(TRUE)
}


###### 9.7. Stata Export Writer ####

.anon_write_export_dta = function(
    data,
    file
) {

    if (!requireNamespace("haven", quietly = TRUE)) {

        .anon_error(

            message = paste0(

                "Stata export requires the optional haven package."

            ),

            code = "ANON-G013"

        )

    }

    haven::write_dta(

        data = data,

        path = file,

        version = 14L,

        adjust_tz = FALSE

    )

    invisible(TRUE)
}


###### 9.8. Execute Format-Specific Writer ####

.anon_write_export_payload = function(
    data,
    file,
    format
) {

    if (identical(format, "csv")) {

        .anon_write_export_csv(

            data = data,

            file = file

        )

    } else if (identical(format, "rds")) {

        .anon_write_export_rds(

            data = data,

            file = file

        )

    } else if (identical(format, "dta")) {

        .anon_write_export_dta(

            data = data,

            file = file

        )

    } else {

        .anon_error(

            message = "Unsupported export writer.",

            code = "ANON-G013"

        )

    }

    invisible(TRUE)
}


#### 10. Export File Execution ####

###### 10.1. Update Export File Metadata ####

.anon_update_export_file_metadata = function(
    metadata,
    execution_status,
    file_creation_status,
    attempted = FALSE,
    created = FALSE,
    verified = FALSE,
    receipt_registered = FALSE
) {

    metadata$execution_status = execution_status

    metadata$file_creation_status =

        file_creation_status

    metadata$file_creation_attempted = attempted

    metadata$file_created = created

    metadata$file_verified = verified

    metadata$receipt_registered = receipt_registered

    metadata$export_authorised = FALSE

    metadata
}


###### 10.2. Commit Prepared Export File ####

.anon_commit_export_file = function(
    staging,
    destination,
    overwrite
) {

    resolved = .anon_resolve_export_destination(

        destination

    )

    if (!identical(resolved, destination)) {

        .anon_error(

            message = "The export destination changed during file preparation.",

            code = "ANON-G014"

        )

    }

    destination_exists = file.exists(destination)

    .anon_validate_export_overwrite(

        file = destination,

        overwrite = overwrite

    )

    committed = if (destination_exists) {

        if (!.anon_verify_export_receipt(destination)) {

            .anon_error(

                message = "The existing export could not be verified.",

                code = "ANON-G014"

            )

        }

        suppressWarnings(

            file.rename(

                from = staging,

                to = destination

            )

        )

    } else {

        suppressWarnings(

            file.copy(

                from = staging,

                to = destination,

                overwrite = FALSE

            )

        )

    }

    if (!isTRUE(committed)) {

        .anon_error(

            message = paste0(

                "The prepared export file could not be placed ",

                "at the requested destination."

            ),

            code = "ANON-G014"

        )

    }

    invisible(TRUE)
}


###### 10.3. Execute Public Export Writing ####

.anon_execute_export_write = function(
    object,
    configuration,
    plan
) {

    if (
        !isTRUE(plan$export_eligible) ||
        !isTRUE(plan$validation$integrity$valid) ||
        !isTRUE(plan$validation$acknowledged)
    ) {

        .anon_stop_export_error(

            message = "Export blocked: valid export eligibility is required.",

            code = "ANON-G014",

            metadata = plan$metadata

        )

    }

    staging = tempfile(

        pattern = ".anonymiser_",

        tmpdir = dirname(configuration$file),

        fileext = paste0(

            ".",

            configuration$format

        )

    )

    on.exit(

        unlink(staging),

        add = TRUE

    )

    attempted = FALSE

    created = FALSE

    verified = FALSE

    registered = FALSE

    tryCatch({

        data = .anon_prepare_export_dataset(

            object$data

        )

        attempted = TRUE

        withCallingHandlers(

            .anon_write_export_payload(

                data = data,

                file = staging,

                format = configuration$format

            ),

            warning = function(condition) {

                .anon_error(

                    message = "The export writer reported a warning.",

                    code = "ANON-G014"

                )

            }

        )

        if (

            !file.exists(staging) ||

            is.na(file.info(staging)$size) ||

            file.info(staging)$size <= 0

        ) {

            .anon_error(

                message = "The export writer did not produce a valid file.",

                code = "ANON-G014"

            )

        }

        fingerprint = .anon_export_file_fingerprint(

            staging

        )

        .anon_commit_export_file(

            staging = staging,

            destination = configuration$file,

            overwrite = configuration$overwrite

        )

        created = TRUE

        verified = identical(

            fingerprint,

            .anon_export_file_fingerprint(

                configuration$file

            )

        )

        if (!verified) {

            .anon_error(

                message = "The exported file failed integrity verification.",

                code = "ANON-G014"

            )

        }

        registered = .anon_register_export_receipt(

            file = configuration$file,

            format = configuration$format,

            fingerprint = fingerprint

        )

        plan$status = "exported"

        plan$file_created = TRUE

        plan$metadata =

            .anon_update_export_file_metadata(

                metadata = plan$metadata,

                execution_status = "completed",

                file_creation_status = "created",

                attempted = attempted,

                created = created,

                verified = verified,

                receipt_registered = registered

            )

        class(plan) = "anonymiser_export_result"

        plan

    },

    error = function(condition) {

        metadata = .anon_update_export_file_metadata(

            metadata = plan$metadata,

            execution_status = "failed",

            file_creation_status = if (created) {

                "created_but_failed"

            } else if (attempted) {

                "failed"

            } else {

                "not_attempted"

            },

            attempted = attempted,

            created = created,

            verified = verified,

            receipt_registered = registered

        )

        if (inherits(condition, "anonymiser_error")) {

            .anon_stop_export_condition(

                condition = condition,

                metadata = metadata

            )

        }

        .anon_stop_export_error(

            message = paste0(

                "Export file writing failed: ",

                conditionMessage(condition)

            ),

            code = "ANON-G014",

            metadata = metadata

        )

    })
}