#### 1. Export Validation Test Fixtures ####

###### 1.1. Export Result Fixture ####

public_export_integrity_test_result = function() {

    data = data.frame(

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

    anonymise(

        data = data,

        method = "independent",

        generate = TRUE,

        n = 100L,

        seed = 123,

        assess_utility = FALSE,

        assess_privacy = FALSE,

        warn = FALSE

    )
}


###### 1.2. Nonblocking Privacy Evidence Fixture ####

public_export_test_evidence = function() {

    list(

        assessment_requested = TRUE,

        assessment_performed = TRUE,

        assessment_complete = TRUE,

        assessment_status = "assessed",

        variable_roles_complete = TRUE,

        output_scope_complete = TRUE,

        risk_level = "low",

        release_status = "manual_review_required",

        release_nonblocking = TRUE,

        release_assessment_complete = TRUE,

        manual_review_required = TRUE,

        warnings = list(

            total = 0L,

            blocking = 0L,

            critical = 0L,

            high = 0L,

            unknown = 0L

        ),

        identifiers = list(

            available = TRUE,

            detected = FALSE,

            count = 0L

        ),

        structure = list(

            complete = TRUE

        )

    )
}


###### 1.3. Valid Integrity Assessment Fixture ####

public_export_test_integrity = function() {

    list(

        available = TRUE,

        performed = TRUE,

        valid = TRUE,

        status = "verified",

        data_matches = TRUE,

        assessment_matches = TRUE,

        reassessment_required = FALSE,

        local_only = TRUE

    )
}


#### 2. Export Integrity Protection ####

###### 2.1. Fingerprint Reproducibility ####

test_that("Identical objects produce identical SHA-256 fingerprints", {

    data = data.frame(

        x = c(1, 2, 3)

    )

    first = AnonymiseR:::.anon_export_fingerprint(

        data

    )

    second = AnonymiseR:::.anon_export_fingerprint(

        data

    )

    expect_identical(first, second)

    expect_equal(nchar(first), 64L)

    expect_true(

        grepl("^[0-9a-f]{64}$", first)

    )

})


###### 2.2. Fingerprint Value Sensitivity ####

test_that("Modified dataset values produce different fingerprints", {

    data = data.frame(

        x = c(1, 2, 3)

    )

    original = AnonymiseR:::.anon_export_fingerprint(

        data

    )

    data$x[1L] = 100

    modified = AnonymiseR:::.anon_export_fingerprint(

        data

    )

    expect_false(

        identical(original, modified)

    )

})


###### 2.3. Fingerprint Structural Sensitivity ####

test_that("Fingerprints detect changes to dataset structure and classes", {

    data = data.frame(

        x = c(1, 2, 3),

        y = c(4, 5, 6)

    )

    original = AnonymiseR:::.anon_export_fingerprint(

        data

    )

    reordered = AnonymiseR:::.anon_export_fingerprint(

        data[c("y", "x")]

    )

    data$x = as.integer(data$x)

    reclassified = AnonymiseR:::.anon_export_fingerprint(

        data

    )

    expect_false(

        identical(original, reordered)

    )

    expect_false(

        identical(original, reclassified)

    )

})


###### 2.4. Automatic Integrity Recording ####

test_that("Public generation records export integrity information", {

    result = public_export_integrity_test_result()

    integrity = result$metadata$export_integrity

    expect_true(integrity$performed)

    expect_identical(integrity$algorithm, "sha256")

    expect_identical(integrity$status, "recorded")

    expect_equal(

        nchar(integrity$data_fingerprint),

        64L

    )

    expect_equal(

        nchar(integrity$assessment_fingerprint),

        64L

    )

    expect_true(integrity$local_only)

    expect_false(integrity$authenticated)

})


###### 2.5. Unmodified Result Integrity ####

test_that("Unmodified generated results pass integrity validation", {

    result = public_export_integrity_test_result()

    integrity = AnonymiseR:::.anon_assess_export_integrity(

        result

    )

    expect_true(integrity$available)

    expect_true(integrity$performed)

    expect_true(integrity$valid)

    expect_true(integrity$data_matches)

    expect_true(integrity$assessment_matches)

    expect_identical(integrity$status, "verified")

    expect_false(integrity$reassessment_required)

})


###### 2.6. Modified Dataset Integrity ####

test_that("Modified synthetic observations require reassessment", {

    result = public_export_integrity_test_result()

    result$data$income[1L] =

        result$data$income[1L] + 1

    integrity = AnonymiseR:::.anon_assess_export_integrity(

        result

    )

    expect_false(integrity$valid)

    expect_false(integrity$data_matches)

    expect_true(integrity$assessment_matches)

    expect_identical(integrity$status, "modified")

    expect_true(integrity$reassessment_required)

})


###### 2.7. Modified Assessment Integrity ####

test_that("Modified privacy assessment metadata requires reassessment", {

    result = public_export_integrity_test_result()

    result$metadata$privacy_assessment_complete = TRUE

    integrity = AnonymiseR:::.anon_assess_export_integrity(

        result

    )

    expect_false(integrity$valid)

    expect_true(integrity$data_matches)

    expect_false(integrity$assessment_matches)

    expect_true(integrity$reassessment_required)

})


###### 2.8. Missing Integrity Information ####

test_that("Results without recorded fingerprints cannot be verified", {

    result = public_export_integrity_test_result()

    result$metadata$export_integrity = NULL

    integrity = AnonymiseR:::.anon_assess_export_integrity(

        result

    )

    expect_false(integrity$available)

    expect_false(integrity$valid)

    expect_identical(integrity$status, "unavailable")

    expect_true(integrity$reassessment_required)

})


###### 2.9. Serialisation Compatibility ####

test_that("Export integrity remains verifiable after normal serialisation", {

    result = public_export_integrity_test_result()

    restored = unserialize(

        serialize(

            result,

            connection = NULL

        )

    )

    integrity = AnonymiseR:::.anon_assess_export_integrity(

        restored

    )

    expect_true(integrity$valid)

    expect_true(integrity$data_matches)

    expect_true(integrity$assessment_matches)

})


#### 3. Export Blocking Conditions ####

###### 3.1. Nonblocking Assessment ####

test_that("Complete nonblocking privacy evidence produces no blocking conditions", {

    blocking = AnonymiseR:::.anon_export_blocking_conditions(

        evidence = public_export_test_evidence(),

        integrity = public_export_test_integrity()

    )

    expect_length(blocking, 0L)

})


###### 3.2. Disabled Privacy Assessment ####

test_that("Disabled privacy assessments block export", {

    evidence = public_export_test_evidence()

    evidence$assessment_requested = FALSE

    evidence$assessment_performed = FALSE

    evidence$assessment_complete = FALSE

    blocking = AnonymiseR:::.anon_export_blocking_conditions(

        evidence = evidence,

        integrity = public_export_test_integrity()

    )

    expect_true(

        "privacy_assessment_disabled" %in% blocking

    )

    expect_true(

        "privacy_assessment_not_performed" %in% blocking

    )

    expect_true(

        "privacy_assessment_incomplete" %in% blocking

    )

})


###### 3.3. High Disclosure Risk ####

test_that("High disclosure risk blocks export", {

    evidence = public_export_test_evidence()

    evidence$risk_level = "high"

    blocking = AnonymiseR:::.anon_export_blocking_conditions(

        evidence = evidence,

        integrity = public_export_test_integrity()

    )

    expect_true(

        "high_disclosure_risk" %in% blocking

    )

})


###### 3.4. Critical Disclosure Risk ####

test_that("Critical disclosure risk blocks export", {

    evidence = public_export_test_evidence()

    evidence$risk_level = "critical"

    blocking = AnonymiseR:::.anon_export_blocking_conditions(

        evidence = evidence,

        integrity = public_export_test_integrity()

    )

    expect_true(

        "critical_disclosure_risk" %in% blocking

    )

})


###### 3.5. Unknown Disclosure Risk ####

test_that("Unavailable disclosure risk cannot produce favourable export validation", {

    evidence = public_export_test_evidence()

    evidence$risk_level = "unknown"

    blocking = AnonymiseR:::.anon_export_blocking_conditions(

        evidence = evidence,

        integrity = public_export_test_integrity()

    )

    expect_true(

        "disclosure_risk_unavailable" %in% blocking

    )

})


###### 3.6. Blocking Warnings ####

test_that("Blocking and severe privacy warnings prevent export", {

    evidence = public_export_test_evidence()

    evidence$warnings$total = 3L

    evidence$warnings$blocking = 2L

    evidence$warnings$critical = 1L

    evidence$warnings$high = 1L

    blocking = AnonymiseR:::.anon_export_blocking_conditions(

        evidence = evidence,

        integrity = public_export_test_integrity()

    )

    expect_true(

        "blocking_privacy_warnings" %in% blocking

    )

    expect_true(

        "critical_privacy_warnings" %in% blocking

    )

    expect_true(

        "high_privacy_warnings" %in% blocking

    )

})


###### 3.7. Preserved Identifiers ####

test_that("Preserved potential identifiers block export", {

    evidence = public_export_test_evidence()

    evidence$identifiers$detected = TRUE

    evidence$identifiers$count = 1L

    blocking = AnonymiseR:::.anon_export_blocking_conditions(

        evidence = evidence,

        integrity = public_export_test_integrity()

    )

    expect_true(

        "preserved_identifier_detected" %in% blocking

    )

})


###### 3.8. Incomplete Structural Validation ####

test_that("Incomplete structural validation blocks export", {

    evidence = public_export_test_evidence()

    evidence$structure$complete = FALSE

    blocking = AnonymiseR:::.anon_export_blocking_conditions(

        evidence = evidence,

        integrity = public_export_test_integrity()

    )

    expect_true(

        "structural_validation_incomplete" %in% blocking

    )

})


###### 3.9. Blocking Release Recommendation ####

test_that("Blocking release recommendations prevent export", {

    evidence = public_export_test_evidence()

    evidence$release_nonblocking = FALSE

    evidence$release_assessment_complete = FALSE

    blocking = AnonymiseR:::.anon_export_blocking_conditions(

        evidence = evidence,

        integrity = public_export_test_integrity()

    )

    expect_true(

        "release_recommendation_blocking" %in% blocking

    )

    expect_true(

        "release_assessment_incomplete" %in% blocking

    )

})


###### 3.10. Incomplete Privacy Assessment Scope ####

test_that("Incomplete privacy roles and output scope block export", {

    evidence = public_export_test_evidence()

    evidence$variable_roles_complete = FALSE

    evidence$output_scope_complete = FALSE

    blocking = AnonymiseR:::.anon_export_blocking_conditions(

        evidence = evidence,

        integrity = public_export_test_integrity()

    )

    expect_true(

        "privacy_roles_incomplete" %in% blocking

    )

    expect_true(

        "privacy_output_scope_incomplete" %in% blocking

    )

})


#### 4. Export Privacy Decisions ####

###### 4.1. Explicit User Review ####

test_that("Nonblocking assessments require explicit acknowledgement", {

    decision =

        AnonymiseR:::.anon_construct_export_privacy_decision(

            evidence = public_export_test_evidence(),

            integrity = public_export_test_integrity(),

            acknowledge = FALSE

        )

    expect_identical(decision$status, "review_required")

    expect_true(decision$privacy_eligible)

    expect_false(decision$blocking)

    expect_true(decision$user_review_required)

    expect_false(decision$acknowledged)

    expect_false(decision$export_eligible)

})


###### 4.2. Reviewed Export Eligibility ####

test_that("Reviewed nonblocking assessments establish local export eligibility", {

    decision =

        AnonymiseR:::.anon_construct_export_privacy_decision(

            evidence = public_export_test_evidence(),

            integrity = public_export_test_integrity(),

            acknowledge = TRUE

        )

    expect_identical(decision$status, "eligible")

    expect_true(decision$privacy_eligible)

    expect_true(decision$acknowledged)

    expect_true(decision$export_eligible)

    expect_false(decision$export_authorised)

    expect_false(decision$formal_privacy_guarantee)

})


###### 4.3. Acknowledgement Cannot Override Risk ####

test_that("Explicit acknowledgement cannot override critical disclosure risk", {

    evidence = public_export_test_evidence()

    evidence$risk_level = "critical"

    decision =

        AnonymiseR:::.anon_construct_export_privacy_decision(

            evidence = evidence,

            integrity = public_export_test_integrity(),

            acknowledge = TRUE

        )

    expect_identical(decision$status, "blocked")

    expect_true(decision$acknowledged)

    expect_true(decision$blocking)

    expect_false(decision$privacy_eligible)

    expect_false(decision$export_eligible)

    expect_false(decision$export_authorised)

})


###### 4.4. Modified Dataset Blocking ####

test_that("Modified datasets remain blocked despite explicit acknowledgement", {

    integrity = public_export_test_integrity()

    integrity$valid = FALSE

    integrity$data_matches = FALSE

    integrity$reassessment_required = TRUE

    decision =

        AnonymiseR:::.anon_construct_export_privacy_decision(

            evidence = public_export_test_evidence(),

            integrity = integrity,

            acknowledge = TRUE

        )

    expect_identical(decision$status, "blocked")

    expect_true(

        "modified_dataset" %in%

            decision$blocking_reasons

    )

    expect_false(decision$export_eligible)

})


#### 5. Export Decision Metadata ####

###### 5.1. Export Metadata Configuration Fixture ####

public_export_metadata_test_configuration = function(
    dry_run = TRUE,
    acknowledge = FALSE
) {

    list(

        file = file.path(

            tempdir(),

            "synthetic.csv"

        ),

        format = "csv",

        overwrite = FALSE,

        acknowledge = acknowledge,

        dry_run = dry_run,

        n = 100L,

        p = 2L,

        local_only = TRUE

    )
}


###### 5.2. Export Decision Metadata Construction ####

test_that("Export decision metadata records validated configuration and assessment information", {

    configuration =

        public_export_metadata_test_configuration()

    decision =

        AnonymiseR:::.anon_construct_export_privacy_decision(

            evidence = public_export_test_evidence(),

            integrity = public_export_test_integrity(),

            acknowledge = FALSE

        )

    metadata =

        AnonymiseR:::.anon_create_export_decision_metadata(

            configuration = configuration,

            decision = decision,

            execution_status = "dry_run"

        )

    expect_identical(

        metadata$schema_version,

        "1.0.0"

    )

    expect_identical(

        metadata$package_version,

        as.character(

            utils::packageVersion("AnonymiseR")

        )

    )

    expect_true(metadata$configuration_validated)

    expect_true(metadata$destination_validated)

    expect_true(metadata$generation_validated)

    expect_true(metadata$privacy_validation_performed)

    expect_identical(

        metadata$decision_status,

        "review_required"

    )

    expect_identical(

        metadata$execution_status,

        "dry_run"

    )

    expect_identical(

        metadata$risk_level,

        "low"

    )

    expect_true(metadata$integrity_verified)

    expect_equal(metadata$n, 100L)

    expect_equal(metadata$p, 2L)

    expect_identical(metadata$format, "csv")

    expect_identical(

        metadata$file,

        configuration$file

    )

})


###### 5.3. Export Decision Timestamp ####

test_that("Export decisions record a UTC timestamp", {

    timestamp =

        AnonymiseR:::.anon_export_decision_timestamp()

    expect_type(timestamp, "character")

    expect_length(timestamp, 1L)

    expect_true(

        grepl(

            "^[0-9]{4}-[0-9]{2}-[0-9]{2}T",

            timestamp

        )

    )

    expect_true(

        endsWith(timestamp, "Z")

    )

})


###### 5.4. Dry-Run Execution Status ####

test_that("Dry-run export plans do not attempt file creation", {

    configuration =

        public_export_metadata_test_configuration(

            dry_run = TRUE

        )

    decision =

        AnonymiseR:::.anon_construct_export_privacy_decision(

            evidence = public_export_test_evidence(),

            integrity = public_export_test_integrity(),

            acknowledge = FALSE

        )

    status = AnonymiseR:::.anon_export_execution_status(

        configuration = configuration,

        decision = decision

    )

    metadata =

        AnonymiseR:::.anon_create_export_decision_metadata(

            configuration = configuration,

            decision = decision,

            execution_status = status

        )

    expect_identical(status, "dry_run")

    expect_identical(

        metadata$file_creation_status,

        "not_attempted"

    )

    expect_false(metadata$file_creation_attempted)

    expect_false(metadata$file_created)

    expect_false(metadata$file_verified)

})


###### 5.5. Blocked Export Decision Metadata ####

test_that("Blocked export metadata records the relevant blocking conditions", {

    evidence = public_export_test_evidence()

    evidence$risk_level = "critical"

    decision =

        AnonymiseR:::.anon_construct_export_privacy_decision(

            evidence = evidence,

            integrity = public_export_test_integrity(),

            acknowledge = TRUE

        )

    configuration =

        public_export_metadata_test_configuration(

            dry_run = FALSE,

            acknowledge = TRUE

        )

    status = AnonymiseR:::.anon_export_execution_status(

        configuration = configuration,

        decision = decision

    )

    metadata =

        AnonymiseR:::.anon_create_export_decision_metadata(

            configuration = configuration,

            decision = decision,

            execution_status = status

        )

    expect_identical(metadata$decision_status, "blocked")

    expect_identical(metadata$execution_status, "blocked")

    expect_true(metadata$blocking)

    expect_true(metadata$acknowledged)

    expect_true(

        "critical_disclosure_risk" %in%

            metadata$blocking_reasons

    )

    expect_equal(

        metadata$n_blocking_reasons,

        length(metadata$blocking_reasons)

    )

    expect_false(metadata$export_eligible)

    expect_false(metadata$export_authorised)

    expect_false(metadata$file_created)

})


###### 5.6. Eligible Export Decision Metadata ####

test_that("Eligible export decisions remain distinct from actual file creation", {

    configuration =

        public_export_metadata_test_configuration(

            dry_run = FALSE,

            acknowledge = TRUE

        )

    decision =

        AnonymiseR:::.anon_construct_export_privacy_decision(

            evidence = public_export_test_evidence(),

            integrity = public_export_test_integrity(),

            acknowledge = TRUE

        )

    status = AnonymiseR:::.anon_export_execution_status(

        configuration = configuration,

        decision = decision

    )

    metadata =

        AnonymiseR:::.anon_create_export_decision_metadata(

            configuration = configuration,

            decision = decision,

            execution_status = status

        )

    expect_identical(

        metadata$decision_status,

        "eligible"

    )

    expect_identical(

        metadata$execution_status,

        "ready_to_write"

    )

    expect_true(metadata$privacy_eligible)

    expect_true(metadata$export_eligible)

    expect_false(metadata$export_authorised)

    expect_false(metadata$file_creation_attempted)

    expect_false(metadata$file_created)

    expect_false(metadata$file_verified)

})


###### 5.7. Configuration Failure Metadata ####

test_that("Configuration failures do not report unperformed validation as successful", {

    metadata =

        AnonymiseR:::.anon_create_export_decision_metadata(

            execution_status = "configuration_failed",

            failure_code = "ANON-G013"

        )

    expect_false(metadata$configuration_validated)

    expect_false(metadata$generation_validated)

    expect_false(metadata$destination_validated)

    expect_false(metadata$privacy_validation_performed)

    expect_identical(

        metadata$decision_status,

        "not_validated"

    )

    expect_identical(

        metadata$execution_status,

        "configuration_failed"

    )

    expect_identical(

        metadata$failure_code,

        "ANON-G013"

    )

    expect_null(metadata[["file", exact = TRUE]])

    expect_null(metadata[["format", exact = TRUE]])

    expect_false(metadata$file_created)

})


###### 5.8. Metadata Privacy Boundaries ####

test_that("Export metadata excludes sensitive diagnostic payloads", {

    configuration =

        public_export_metadata_test_configuration()

    decision =

        AnonymiseR:::.anon_construct_export_privacy_decision(

            evidence = public_export_test_evidence(),

            integrity = public_export_test_integrity(),

            acknowledge = FALSE

        )

    metadata =

        AnonymiseR:::.anon_create_export_decision_metadata(

            configuration = configuration,

            decision = decision,

            execution_status = "dry_run"

        )

    expect_null(metadata[["data", exact = TRUE]])

    expect_null(metadata[["original", exact = TRUE]])

    expect_null(metadata[["privacy", exact = TRUE]])

    expect_null(metadata[["utility", exact = TRUE]])

    expect_null(metadata[["models", exact = TRUE]])

    expect_null(metadata[["data_fingerprint", exact = TRUE]])

    expect_null(

        metadata[["assessment_fingerprint", exact = TRUE]]

    )

    expect_true(metadata$local_only)

    expect_false(metadata$original_records_retained)

    expect_false(metadata$dataset_fingerprints_retained)

    expect_false(metadata$individual_diagnostics_retained)

    expect_false(metadata$formal_privacy_guarantee)

})


###### 5.9. Export Failure Code Validation ####

test_that("Export failure metadata retains only valid structured condition codes", {

    expect_identical(

        AnonymiseR:::.anon_export_failure_code(

            "ANON-G013"

        ),

        "ANON-G013"

    )

    expect_true(

        is.na(

            AnonymiseR:::.anon_export_failure_code(

                "Unstructured error message"

            )

        )

    )

    expect_true(

        is.na(

            AnonymiseR:::.anon_export_failure_code(

                NULL

            )

        )

    )

})


#### 6. Export Dataset and Format Writers ####

###### 6.1. Export Dataset Metadata Protection ####

test_that("Export dataset preparation removes unnecessary attributes and row names", {

    data = data.frame(

        age = c(25L, 35L),

        income = c(1500.5, 2450.5),

        group = factor(

            c("A", "B")

        )

    )

    rownames(data) = c("original_1", "original_2")

    attr(data, "local_diagnostics") = list(

        information = "local only"

    )

    attr(data$income, "reference_statistics") =

        c(1000, 2000)

    prepared = AnonymiseR:::.anon_prepare_export_dataset(

        data

    )

    expect_s3_class(prepared, "data.frame")

    expect_identical(

        names(prepared),

        names(data)

    )

    expect_identical(

        rownames(prepared),

        c("1", "2")

    )

    expect_null(

        attr(prepared, "local_diagnostics")

    )

    expect_null(

        attr(prepared$income, "reference_statistics")

    )

    expect_true(is.integer(prepared$age))

    expect_true(is.factor(prepared$group))

    expect_identical(

        levels(prepared$group),

        levels(data$group)

    )

})


###### 6.2. CSV Export Values ####

test_that("CSV export preserves numerical values and explicit missing-value representation", {

    data = data.frame(

        age = c(25L, NA_integer_, 40L),

        income = c(

            pi,

            1500.1234567890123,

            NA_real_

        ),

        group = c(

            "NA",

            "",

            NA_character_

        )

    )

    destination = tempfile(

        fileext = ".csv"

    )

    AnonymiseR:::.anon_write_export_csv(

        data = data,

        file = destination

    )

    restored = read.csv(

        file = destination,

        na.strings = "__ANONYMISER_NA__",

        stringsAsFactors = FALSE,

        colClasses = c(

            "integer",

            "numeric",

            "character"

        ),

        check.names = FALSE,

        fileEncoding = "UTF-8"

    )

    expect_true(file.exists(destination))

    expect_identical(names(restored), names(data))

    expect_identical(restored$age, data$age)

    expect_equal(

        restored$income,

        data$income,

        tolerance = 1e-15

    )

    expect_identical(restored$group, data$group)

    unlink(destination)

})


###### 6.3. CSV Missing Marker Collision ####

test_that("CSV export rejects reserved missing-value marker collisions", {

    data = data.frame(

        group = c(

            "A",

            "__ANONYMISER_NA__"

        )

    )

    destination = tempfile(

        fileext = ".csv"

    )

    expect_error(

        AnonymiseR:::.anon_write_export_csv(

            data = data,

            file = destination

        ),

        regexp = "reserved CSV"

    )

    expect_false(file.exists(destination))

})


###### 6.4. RDS Export Class Preservation ####

test_that("RDS export preserves supported statistical classes and missing values", {

    data = data.frame(

        age = c(25L, NA_integer_, 40L),

        income = c(

            pi,

            NA_real_,

            NaN

        ),

        group = ordered(

            c("low", "medium", "high"),

            levels = c(

                "low",

                "medium",

                "high"

            )

        ),

        date = as.Date(

            c(

                "2026-01-01",

                NA,

                "2026-12-31"

            )

        )

    )

    destination = tempfile(

        fileext = ".rds"

    )

    AnonymiseR:::.anon_write_export_rds(

        data = data,

        file = destination

    )

    restored = readRDS(destination)

    expect_true(file.exists(destination))

    expect_identical(restored, data)

    expect_true(is.ordered(restored$group))

    expect_s3_class(restored$date, "Date")

    expect_true(is.nan(restored$income[3L]))

    unlink(destination)

})


###### 6.5. Optional Stata Export ####

test_that("Stata export uses haven when the optional dependency is available", {

    data = data.frame(

        age = c(25L, 35L, NA_integer_),

        income = c(1500.5, 2450.5, 3000.5),

        group = factor(

            c("A", "B", "A")

        )

    )

    destination = tempfile(

        fileext = ".dta"

    )

    if (requireNamespace("haven", quietly = TRUE)) {

        AnonymiseR:::.anon_write_export_dta(

            data = data,

            file = destination

        )

        restored = haven::read_dta(destination)

        expect_true(file.exists(destination))

        expect_identical(

            names(restored),

            names(data)

        )

        expect_equal(

            as.numeric(restored$age),

            as.numeric(data$age)

        )

        expect_equal(

            as.numeric(restored$income),

            as.numeric(data$income)

        )

        expect_identical(

            as.character(

                haven::as_factor(restored$group)

            ),

            as.character(data$group)

        )

        unlink(destination)

    } else {

        expect_error(

            AnonymiseR:::.anon_write_export_dta(

                data = data,

                file = destination

            ),

            regexp = "optional haven package"

        )

        expect_false(file.exists(destination))

    }

})


#### 7. Export Receipt Verification ####

###### 7.1. Verified Previous Export ####

test_that("Registered export receipts verify unchanged files", {

    destination = tempfile(

        fileext = ".csv"

    )

    writeLines(

        "age,income,",

        destination

    )

    fingerprint = AnonymiseR:::.anon_export_file_fingerprint(

        destination

    )

    AnonymiseR:::.anon_register_export_receipt(

        file = destination,

        format = "csv",

        fingerprint = fingerprint

    )

    expect_true(

        AnonymiseR:::.anon_verify_export_receipt(

            destination

        )

    )

    unlink(destination)

})


###### 7.2. Modified Previous Export ####

test_that("Changed export files cannot be verified for overwrite", {

    destination = tempfile(

        fileext = ".csv"

    )

    writeLines(

        "age,income",

        destination

    )

    AnonymiseR:::.anon_register_export_receipt(

        file = destination,

        format = "csv",

        fingerprint =

            AnonymiseR:::.anon_export_file_fingerprint(

                destination

            )

    )

    writeLines(

        "Modified file",

        destination

    )

    expect_false(

        AnonymiseR:::.anon_verify_export_receipt(

            destination

        )

    )

    expect_error(

        AnonymiseR:::.anon_validate_export_overwrite(

            file = destination,

            overwrite = TRUE

        ),

        regexp = "previous AnonymiseR export"

    )

    unlink(destination)

})


#### 8. Verified Export File Execution ####

###### 8.1. Eligible Writer Integration ####

test_that("An eligible export decision writes and verifies the returned dataset only", {

    result = public_export_integrity_test_result()

    destination = tempfile(

        fileext = ".rds"

    )

    configuration =

        AnonymiseR:::.anon_public_export_configuration(

            object = result,

            file = destination,

            format = "rds",

            overwrite = FALSE,

            acknowledge = TRUE,

            dry_run = FALSE

        )

    decision =

        AnonymiseR:::.anon_construct_export_privacy_decision(

            evidence = public_export_test_evidence(),

            integrity = public_export_test_integrity(),

            acknowledge = TRUE

        )

    plan = AnonymiseR:::.anon_create_export_plan(

        configuration = configuration,

        decision = decision

    )

    exported = AnonymiseR:::.anon_execute_export_write(

        object = result,

        configuration = configuration,

        plan = plan

    )

    expect_s3_class(

        exported,

        "anonymiser_export_result"

    )

    expect_identical(exported$status, "exported")

    expect_true(file.exists(destination))

    expect_true(exported$file_created)

    expect_true(exported$metadata$file_verified)

    expect_true(exported$metadata$receipt_registered)

    expect_identical(

        exported$metadata$execution_status,

        "completed"

    )

    expect_identical(

        exported$metadata$file_creation_status,

        "created"

    )

    expect_identical(

        readRDS(destination),

        anonymised_data(result)

    )

    expect_false(exported$export_authorised)

    unlink(destination)

})