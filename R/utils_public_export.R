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

        "rds"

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

    .anon_error(

        message = paste0(

            "An existing file cannot be overwritten without ",

            "verification that it is a previous AnonymiseR export."

        ),

        code = "ANON-G013"

    )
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


###### 4.2. Preliminary Export Plan ####

.anon_create_export_plan = function(
    configuration
) {

    structure(

        list(

            status = "destination_validated",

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

            privacy_validation_performed = FALSE,

            export_eligible = FALSE,

            export_authorised = FALSE,

            file_created = FALSE,

            local_only = TRUE

        ),

        class = "anonymiser_export_plan"

    )
}