#### 1. Export Test Data ####

###### 1.1. Export Dataset ####

public_export_test_data = function() {

    data.frame(

        age = rep(

            25:44,

            3L

        ),

        income = seq(

            1500.5,

            4500.5,

            length.out = 60L

        )

    )
}


###### 1.2. Completed Export Result ####

public_export_test_result = function() {

    anonymise(

        data = public_export_test_data(),

        method = "independent",

        generate = TRUE,

        n = 100L,

        seed = 123,

        assess_utility = FALSE,

        assess_privacy = FALSE,

        warn = FALSE

    )
}


#### 2. Public Export Interface ####

###### 2.1. Export Arguments ####

test_that("The public export function defines the expected arguments", {

    expect_identical(

        names(formals(export_anonymised)),

        c(

            "object",

            "file",

            "format",

            "overwrite",

            "acknowledge",

            "dry_run"

        )

    )

    expect_null(

        formals(export_anonymised)$format

    )

    expect_false(

        formals(export_anonymised)$overwrite

    )

    expect_false(

        formals(export_anonymised)$acknowledge

    )

    expect_false(

        formals(export_anonymised)$dry_run

    )

})


###### 2.2. Public Export Namespace ####

test_that("The public export function is exported", {

    exports = getNamespaceExports(

        "AnonymiseR"

    )

    expect_true(

        "export_anonymised" %in% exports

    )

    expect_false(

        ".anon_public_export_configuration" %in%

            exports

    )

})


###### 2.3. Export Logical Arguments ####

test_that("Export requires valid logical configuration arguments", {

    result = public_export_test_result()

    destination = tempfile(

        fileext = ".csv"

    )

    expect_error(

        export_anonymised(

            result,

            file = destination,

            overwrite = NA,

            dry_run = TRUE

        ),

        regexp = "'overwrite' must be"

    )

    expect_error(

        export_anonymised(

            result,

            file = destination,

            acknowledge = "yes",

            dry_run = TRUE

        ),

        regexp = "'acknowledge' must be"

    )

    expect_error(

        export_anonymised(

            result,

            file = destination,

            dry_run = c(TRUE, FALSE)

        ),

        regexp = "'dry_run' must be"

    )

    expect_false(file.exists(destination))

})


#### 3. Export Result Validation ####

###### 3.1. Completed Generation Result ####

test_that("Export preparation accepts completed generation results", {

    result = public_export_test_result()

    destination = tempfile(

        fileext = ".csv"

    )

    plan = export_anonymised(

        object = result,

        file = destination,

        dry_run = TRUE

    )

    expect_s3_class(

        plan,

        "anonymiser_export_plan"

    )

    expect_true(plan$generation_validated)

    expect_true(plan$destination_validated)

    expect_equal(plan$n, 100L)

    expect_equal(plan$p, 2L)

    expect_false(file.exists(destination))

})


###### 3.2. Planning Result Rejection ####

test_that("Export preparation rejects planning results", {

    result = anonymise(

        data = public_export_test_data(),

        generate = FALSE,

        warn = FALSE

    )

    destination = tempfile(

        fileext = ".csv"

    )

    expect_error(

        export_anonymised(

            result,

            file = destination,

            dry_run = TRUE

        ),

        regexp = "completed generation result"

    )

    expect_false(file.exists(destination))

})


###### 3.3. Invalid Result Object ####

test_that("Export preparation rejects objects without the anonymiser class", {

    expect_error(

        export_anonymised(

            data.frame(),

            file = tempfile(

                fileext = ".csv"

            ),

            dry_run = TRUE

        )

    )

})


###### 3.4. Incomplete Generation Result ####

test_that("Export preparation rejects incomplete generation results", {

    result = public_export_test_result()

    result$generation$status = "partially_generated"

    result$metadata$generation_complete = FALSE

    expect_error(

        export_anonymised(

            result,

            file = tempfile(

                fileext = ".csv"

            ),

            dry_run = TRUE

        ),

        regexp = "Incomplete generation results"

    )

})


###### 3.5. Inconsistent Result Dimensions ####

test_that("Export preparation rejects datasets inconsistent with recorded result dimensions", {

    result = public_export_test_result()

    result$data = result$data[

        -1L,

        ,

        drop = FALSE

    ]

    expect_error(

        export_anonymised(

            result,

            file = tempfile(

                fileext = ".csv"

            ),

            dry_run = TRUE

        ),

        regexp = "inconsistent"

    )

})


###### 3.6. Inconsistent Result Variable Names ####

test_that("Export preparation rejects inconsistent returned variable names", {

    result = public_export_test_result()

    names(result$data)[1L] = "modified_age"

    expect_error(

        export_anonymised(

            result,

            file = tempfile(

                fileext = ".csv"

            ),

            dry_run = TRUE

        ),

        regexp = "inconsistent"

    )

})


###### 3.7. Invalid Result Architecture ####

test_that("Export preparation requires valid result architecture metadata", {

    result = public_export_test_result()

    result$metadata$result_architecture = NULL

    expect_error(

        export_anonymised(

            result,

            file = tempfile(

                fileext = ".csv"

            ),

            dry_run = TRUE

        ),

        regexp = "result architecture"

    )

})


#### 4. Export Format Configuration ####

###### 4.1. Supported Formats ####

test_that("CSV, RDS and Stata DTA are the supported export formats", {

    expect_identical(

        AnonymiseR:::.anon_supported_export_formats(),

        c("csv", "rds", "dta")

    )

})


###### 4.2. Automatic CSV Format Resolution ####

test_that("CSV format is inferred from the export file extension", {

    result = public_export_test_result()

    plan = export_anonymised(

        result,

        file = tempfile(

            fileext = ".csv"

        ),

        dry_run = TRUE

    )

    expect_identical(plan$format, "csv")

})


###### 4.3. Automatic RDS Format Resolution ####

test_that("RDS format is inferred from the export file extension", {

    result = public_export_test_result()

    plan = export_anonymised(

        result,

        file = tempfile(

            fileext = ".rds"

        ),

        dry_run = TRUE

    )

    expect_identical(plan$format, "rds")

})


###### 4.4. Explicit Export Format ####

test_that("Explicit export formats are supported and normalised", {

    result = public_export_test_result()

    plan = export_anonymised(

        result,

        file = tempfile(

            fileext = ".CSV"

        ),

        format = "CSV",

        dry_run = TRUE

    )

    expect_identical(plan$format, "csv")

})


###### 4.5. Unsupported Export Format ####

test_that("Unsupported export formats are rejected", {

    result = public_export_test_result()

    expect_error(

        export_anonymised(

            result,

            file = tempfile(

                fileext = ".xlsx"

            ),

            dry_run = TRUE

        ),

        regexp = "Unsupported export format"

    )

})


###### 4.6. Export Format Mismatch ####

test_that("Explicit export formats must match destination extensions", {

    result = public_export_test_result()

    expect_error(

        export_anonymised(

            result,

            file = tempfile(

                fileext = ".csv"

            ),

            format = "rds",

            dry_run = TRUE

        ),

        regexp = "does not match"

    )

})


###### 4.7. Missing File Extension ####

test_that("Export destinations require a supported file extension", {

    result = public_export_test_result()

    expect_error(

        export_anonymised(

            result,

            file = tempfile(),

            dry_run = TRUE

        ),

        regexp = "file extension"

    )

})


#### 5. Export Destination Validation ####

###### 5.1. Invalid Export Path ####

test_that("Empty and missing export paths are rejected", {

    result = public_export_test_result()

    expect_error(

        export_anonymised(

            result,

            file = "",

            dry_run = TRUE

        ),

        regexp = "non-empty file path"

    )

    expect_error(

        export_anonymised(

            result,

            file = NA_character_,

            dry_run = TRUE

        ),

        regexp = "non-empty file path"

    )

})


###### 5.2. Remote Destination Rejection ####

test_that("Remote export destinations are rejected", {

    result = public_export_test_result()

    expect_error(

        export_anonymised(

            result,

            file = "https://example.com/synthetic.csv",

            dry_run = TRUE

        ),

        regexp = "Remote export destinations"

    )

    expect_error(

        export_anonymised(

            result,

            file = "//server/shared/synthetic.csv",

            dry_run = TRUE

        ),

        regexp = "Remote export destinations"

    )

})


###### 5.3. Nonexistent Destination Directory ####

test_that("Export does not automatically create destination directories", {

    result = public_export_test_result()

    directory = tempfile()

    destination = file.path(

        directory,

        "synthetic.csv"

    )

    expect_error(

        export_anonymised(

            result,

            file = destination,

            dry_run = TRUE

        ),

        regexp = "directory does not exist"

    )

    expect_false(dir.exists(directory))

    expect_false(file.exists(destination))

})


###### 5.4. Reserved Export Filename ####

test_that("Reserved filenames cannot be used as export destinations", {

    result = public_export_test_result()

    expect_error(

        export_anonymised(

            result,

            file = file.path(

                tempdir(),

                "NUL.csv"

            ),

            dry_run = TRUE

        ),

        regexp = "reserved filename"

    )

})


###### 5.5. Existing Destination Protection ####

test_that("Existing files are protected against accidental overwrite", {

    result = public_export_test_result()

    destination = tempfile(

        fileext = ".csv"

    )

    writeLines(

        "Original data must remain unchanged.",

        destination

    )

    original = readLines(destination)

    expect_error(

        export_anonymised(

            result,

            file = destination,

            dry_run = TRUE

        ),

        regexp = "already exists"

    )

    expect_identical(

        readLines(destination),

        original

    )

    unlink(destination)

})


###### 5.6. Unverified Overwrite Protection ####

test_that("Explicit overwrite does not permit replacing unverified existing files", {

    result = public_export_test_result()

    destination = tempfile(

        fileext = ".csv"

    )

    writeLines(

        "Original dataset.",

        destination

    )

    original = readLines(destination)

    expect_error(

        export_anonymised(

            result,

            file = destination,

            overwrite = TRUE,

            dry_run = TRUE

        ),

        regexp = "previous AnonymiseR export"

    )

    expect_identical(

        readLines(destination),

        original

    )

    unlink(destination)

})


#### 6. Preliminary Export Planning ####

###### 6.1. Export Plan Architecture ####

test_that("Export plans contain destination and privacy validation metadata", {

    result = public_export_test_result()

    destination = tempfile(

        fileext = ".csv"

    )

    plan = export_anonymised(

        result,

        file = destination,

        dry_run = TRUE

    )

    expect_identical(

        plan$status,

        "blocked"

    )

    expect_true(plan$generation_validated)

    expect_true(plan$destination_validated)

    expect_true(plan$dry_run)

    expect_true(plan$local_only)

    expect_false(plan$file_created)

    expect_true(plan$privacy_validation_performed)

    expect_false(plan$export_eligible)

    expect_false(plan$export_authorised)

    expect_null(plan[["data", exact = TRUE]])

    expect_null(plan[["privacy", exact = TRUE]])

    expect_null(plan[["utility", exact = TRUE]])

    expect_true(plan$validation$integrity$valid)

    expect_true(

        "privacy_assessment_disabled" %in%

            plan$validation$blocking_reasons

    )

})


###### 6.2. User Acknowledgement Configuration ####

test_that("Acknowledgement requests do not independently authorise export", {

    result = public_export_test_result()

    plan = export_anonymised(

        result,

        file = tempfile(

            fileext = ".csv"

        ),

        acknowledge = TRUE,

        dry_run = TRUE

    )

    expect_true(

        plan$acknowledgement_requested

    )

    expect_true(plan$privacy_validation_performed)

    expect_true(plan$validation$acknowledged)

    expect_true(plan$validation$blocking)

    expect_false(plan$export_eligible)

    expect_false(plan$export_authorised)

    expect_false(plan$file_created)

})


###### 6.3. Export Execution Protection ####

test_that("Blocked privacy assessments prevent file creation", {

    result = public_export_test_result()

    destination = tempfile(

        fileext = ".csv"

    )

    expect_error(

        export_anonymised(

            result,

            file = destination,

            acknowledge = TRUE

        ),

        regexp = "Export blocked"

    )

    expect_false(file.exists(destination))

})


###### 6.4. Export Result Preservation ####

test_that("Export preparation does not modify the original anonymiser result", {

    result = public_export_test_result()

    original = serialize(

        result,

        connection = NULL

    )

    export_anonymised(

        result,

        file = tempfile(

            fileext = ".rds"

        ),

        dry_run = TRUE

    )

    expect_identical(

        serialize(

            result,

            connection = NULL

        ),

        original

    )

})


#### 7. Public Privacy-Aware Export Validation ####

###### 7.1. Modified Synthetic Dataset ####

test_that("The public export interface detects modified synthetic observations", {

    result = public_export_test_result()

    result$data$income[1L] =

        result$data$income[1L] + 100

    destination = tempfile(

        fileext = ".csv"

    )

    plan = export_anonymised(

        result,

        file = destination,

        acknowledge = TRUE,

        dry_run = TRUE

    )

    expect_identical(plan$status, "blocked")

    expect_false(plan$validation$integrity$valid)

    expect_false(plan$validation$integrity$data_matches)

    expect_true(

        plan$validation$integrity$reassessment_required

    )

    expect_true(

        "modified_dataset" %in%

            plan$validation$blocking_reasons

    )

    expect_false(plan$export_eligible)

    expect_false(file.exists(destination))

})


###### 7.2. Modified Assessment Information ####

test_that("The public export interface detects modified assessment metadata", {

    result = public_export_test_result()

    result$metadata$privacy_assessment_complete = TRUE

    plan = export_anonymised(

        result,

        file = tempfile(

            fileext = ".rds"

        ),

        acknowledge = TRUE,

        dry_run = TRUE

    )

    expect_identical(plan$status, "blocked")

    expect_false(plan$validation$integrity$valid)

    expect_false(

        plan$validation$integrity$assessment_matches

    )

    expect_true(

        "modified_assessment" %in%

            plan$validation$blocking_reasons

    )

    expect_false(plan$export_eligible)

})


###### 7.3. Missing Integrity Record ####

test_that("Public export validation blocks unverifiable earlier results", {

    result = public_export_test_result()

    result$metadata$export_integrity = NULL

    plan = export_anonymised(

        result,

        file = tempfile(

            fileext = ".csv"

        ),

        dry_run = TRUE

    )

    expect_identical(plan$status, "blocked")

    expect_false(plan$validation$integrity$available)

    expect_true(

        "missing_integrity_record" %in%

            plan$validation$blocking_reasons

    )

    expect_false(plan$export_eligible)

})


###### 7.4. Integrated Privacy Assessment ####

test_that("Export plans reflect the recorded automatic privacy assessment", {

    result = anonymise(

        data = public_export_test_data(),

        method = "independent",

        generate = TRUE,

        n = 100L,

        assess_utility = TRUE,

        assess_privacy = TRUE,

        quasi_identifiers = "age",

        sensitive = "income",

        seed = 123,

        warn = FALSE

    )

    plan = export_anonymised(

        result,

        file = tempfile(

            fileext = ".rds"

        ),

        dry_run = TRUE

    )

    expect_true(plan$privacy_validation_performed)

    expect_true(plan$validation$integrity$valid)

    expect_identical(

        plan$validation$assessment_status,

        result$privacy$status

    )

    expect_identical(

        plan$validation$risk_level,

        result$metadata$privacy_risk_level

    )

    expect_identical(

        plan$validation$release_status,

        result$metadata$release_status

    )

    expect_false(plan$export_eligible)

    expect_false(plan$export_authorised)

    expect_false(plan$file_created)

})


#### 8. Public Export Decision Metadata ####

###### 8.1. Public Export Metadata ####

test_that("Public export plans contain structured decision metadata", {

    result = public_export_test_result()

    plan = export_anonymised(

        object = result,

        file = tempfile(

            fileext = ".csv"

        ),

        dry_run = TRUE

    )

    metadata = plan$metadata

    expect_type(metadata, "list")

    expect_identical(

        metadata$decision_status,

        plan$status

    )

    expect_identical(

        metadata$execution_status,

        "dry_run"

    )

    expect_identical(

        metadata$file,

        plan$file

    )

    expect_identical(

        metadata$format,

        plan$format

    )

    expect_identical(

        metadata$export_eligible,

        plan$export_eligible

    )

    expect_identical(

        metadata$blocking_reasons,

        plan$validation$blocking_reasons

    )

    expect_true(metadata$privacy_validation_performed)

    expect_true(metadata$integrity_verified)

    expect_false(metadata$file_created)

    expect_false(metadata$export_authorised)

})


###### 8.2. Blocked Export Error Metadata ####

test_that("Blocked public export attempts retain structured decision metadata", {

    result = public_export_test_result()

    destination = tempfile(

        fileext = ".csv"

    )

    condition = tryCatch(

        export_anonymised(

            result,

            file = destination,

            acknowledge = TRUE

        ),

        anonymiser_error = function(condition) {

            condition

        }

    )

    expect_s3_class(

        condition,

        "anonymiser_error"

    )

    metadata = condition$export_metadata

    expect_type(metadata, "list")

    expect_identical(

        metadata$decision_status,

        "blocked"

    )

    expect_identical(

        metadata$execution_status,

        "blocked"

    )

    expect_true(metadata$acknowledged)

    expect_true(metadata$blocking)

    expect_true(

        "privacy_assessment_disabled" %in%

            metadata$blocking_reasons

    )

    expect_identical(

        metadata$failure_code,

        "ANON-G014"

    )

    expect_false(metadata$export_eligible)

    expect_false(metadata$file_created)

    expect_false(file.exists(destination))

})


###### 8.3. Configuration Error Metadata ####

test_that("Invalid export configurations retain structured failure metadata", {

    result = public_export_test_result()

    condition = tryCatch(

        export_anonymised(

            result,

            file = "",

            dry_run = TRUE

        ),

        anonymiser_error = function(condition) {

            condition

        }

    )

    expect_s3_class(

        condition,

        "anonymiser_error"

    )

    metadata = condition$export_metadata

    expect_type(metadata, "list")

    expect_identical(

        metadata$execution_status,

        "configuration_failed"

    )

    expect_false(metadata$configuration_validated)

    expect_false(metadata$privacy_validation_performed)

    expect_false(metadata$export_eligible)

    expect_false(metadata$file_created)

    expect_identical(

        metadata$failure_code,

        "ANON-G013"

    )

})


###### 8.4. Modified Dataset Export Metadata ####

test_that("Export decision metadata records reassessment requirements", {

    result = public_export_test_result()

    result$data$income[1L] =

        result$data$income[1L] + 100

    plan = export_anonymised(

        result,

        file = tempfile(

            fileext = ".rds"

        ),

        dry_run = TRUE

    )

    metadata = plan$metadata

    expect_identical(

        metadata$integrity_status,

        "modified"

    )

    expect_false(metadata$integrity_verified)

    expect_true(metadata$reassessment_required)

    expect_true(

        "modified_dataset" %in%

            metadata$blocking_reasons

    )

    expect_false(metadata$export_eligible)

    expect_false(metadata$file_created)

})


###### 8.5. Export Metadata Local Boundaries ####

test_that("Public export decision metadata does not retain source or synthetic datasets", {

    result = public_export_test_result()

    plan = export_anonymised(

        result,

        file = tempfile(

            fileext = ".csv"

        ),

        dry_run = TRUE

    )

    metadata = plan$metadata

    expect_null(

        metadata[["data", exact = TRUE]]

    )

    expect_null(

        metadata[["original_data", exact = TRUE]]

    )

    expect_null(

        metadata[["data_fingerprint", exact = TRUE]]

    )

    expect_null(

        metadata[["assessment_fingerprint", exact = TRUE]]

    )

    expect_true(metadata$local_only)

    expect_false(metadata$original_records_retained)

    expect_false(metadata$dataset_fingerprints_retained)

    expect_false(metadata$individual_diagnostics_retained)

})


#### 9. Public Export Format Execution ####

###### 9.1. Automatic Stata Format Resolution ####

test_that("Stata DTA format is inferred from the export file extension", {

    result = public_export_test_result()

    plan = export_anonymised(

        result,

        file = tempfile(

            fileext = ".dta"

        ),

        dry_run = TRUE

    )

    expect_identical(plan$format, "dta")

    expect_false(plan$file_created)

})


###### 9.2. Actual Export Privacy Protection ####

test_that("File writing remains blocked for disabled privacy assessments", {

    result = public_export_test_result()

    for (format in c("csv", "rds", "dta")) {

        destination = tempfile(

            fileext = paste0(".", format)

        )

        expect_error(

            export_anonymised(

                result,

                file = destination,

                acknowledge = TRUE

            ),

            regexp = "Export blocked"

        )

        expect_false(file.exists(destination))

    }

})


###### 9.3. Reviewed Public Export Workflow ####

test_that("The actual public export workflow respects the recorded privacy decision", {

    result = anonymise(

        data = public_export_test_data(),

        method = "independent",

        generate = TRUE,

        n = 100L,

        assess_utility = TRUE,

        assess_privacy = TRUE,

        quasi_identifiers = "age",

        sensitive = "income",

        seed = 123,

        warn = FALSE

    )

    destination = tempfile(

        fileext = ".rds"

    )

    plan = export_anonymised(

        result,

        file = destination,

        acknowledge = TRUE,

        dry_run = TRUE

    )

    expect_true(plan$privacy_validation_performed)

    expect_true(plan$validation$integrity$valid)

    expect_false(file.exists(destination))

    if (isTRUE(plan$export_eligible)) {

        exported = export_anonymised(

            result,

            file = destination,

            acknowledge = TRUE

        )

        expect_s3_class(

            exported,

            "anonymiser_export_result"

        )

        expect_true(file.exists(destination))

        expect_identical(

            readRDS(destination),

            anonymised_data(result)

        )

        expect_true(

            exported$metadata$file_verified

        )

        unlink(destination)

    } else {

        expect_identical(plan$status, "blocked")

        expect_true(

            length(plan$validation$blocking_reasons) > 0L

        )

        expect_error(

            export_anonymised(

                result,

                file = destination,

                acknowledge = TRUE

            ),

            regexp = "Export blocked"

        )

        expect_false(file.exists(destination))

    }

})