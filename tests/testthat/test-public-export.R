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