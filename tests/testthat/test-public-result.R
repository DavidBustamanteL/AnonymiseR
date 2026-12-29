#### 1. Public Result Test Data ####

###### 1.1. Internal Result Fixture ####

public_result_test_object = function() {

    structure(

        list(

            data = data.frame(

                age = c(25L, 30L, 35L),

                income = c(
                    1500.5,
                    2300.5,
                    3100.5
                )

            ),

            specification = list(),

            selection = list(),

            types = list(),

            generation = list(

                status = "generated",

                models = NULL,

                diagnostics = list()

            ),

            utility = list(),

            privacy = list(),

            warnings = list(),

            metadata = list(

                generation_complete = TRUE,

                utility_assessment_complete = FALSE,

                privacy_assessment_complete = FALSE

            ),

            version = "0.0.0.9000"

        ),

        class = "anonymiser"

    )
}


#### 2. Result Components ####

###### 2.1. Standard Result Components ####

test_that("Public result architecture defines the standard components", {

    components = AnonymiseR:::.anon_public_result_components()

    expect_identical(

        components,

        c(

            "data",

            "specification",

            "selection",

            "types",

            "generation",

            "utility",

            "privacy",

            "warnings",

            "metadata",

            "version"

        )

    )

    expect_length(components, 10L)

    expect_false(anyDuplicated(components) > 0L)

})


###### 2.2. Component Manifest ####

test_that("Public result manifest identifies local diagnostic components", {

    object = public_result_test_object()

    manifest = AnonymiseR:::.anon_public_result_manifest(

        object

    )

    expect_s3_class(manifest, "data.frame")

    expect_equal(nrow(manifest), 10L)

    expect_true(all(manifest$present))

    expect_true(all(manifest$local_only))

    expect_false(any(manifest$export_authorised))

    expect_identical(

        manifest$component[manifest$export_candidate],

        "data"

    )

})


###### 2.3. Unavailable Dataset ####

test_that("Planning results do not identify an unavailable dataset as an export candidate", {

    object = public_result_test_object()

    object["data"] = list(NULL)

    manifest = AnonymiseR:::.anon_public_result_manifest(

        object

    )

    expect_false(

        manifest$present[
            manifest$component == "data"
        ]

    )

    expect_false(any(manifest$export_candidate))

    expect_false(any(manifest$export_authorised))

})


#### 3. Result Retention ####

###### 3.1. Valid Diagnostic Retention ####

test_that("Results containing ordinary diagnostic information pass retention inspection", {

    object = public_result_test_object()

    retention =

        AnonymiseR:::.anon_inspect_public_result_retention(

            object

        )

    expect_true(retention$performed)

    expect_true(retention$valid)

    expect_true(retention$diagnostic_retention_checked)

    expect_false(retention$source_copy_checked)

    expect_length(retention$violations, 0L)

    expect_equal(retention$n_violations, 0L)

    expect_false(retention$formal_privacy_guarantee)

})


###### 3.2. Original Dataset Retention ####

test_that("Original datasets retained in diagnostic components are detected", {

    object = public_result_test_object()

    original = data.frame(

        age = c(22L, 28L, 40L),

        income = c(
            1700.5,
            2500.5,
            4200.5
        )

    )

    object$metadata$original_data = original

    retention =

        AnonymiseR:::.anon_inspect_public_result_retention(

            object = object,

            original = original

        )

    expect_false(retention$valid)

    expect_true(retention$source_copy_checked)

    expect_true(

        "metadata$original_data" %in%

            retention$violations

    )

})


###### 3.3. Nested Original Dataset Retention ####

test_that("Original datasets cannot be concealed in nested diagnostic components", {

    object = public_result_test_object()

    original = data.frame(

        x = c(1, 2, 3),

        y = c(4, 5, 6)

    )

    object$privacy$diagnostics$additional = original

    retention =

        AnonymiseR:::.anon_inspect_public_result_retention(

            object = object,

            original = original

        )

    expect_false(retention$valid)

    expect_true(

        "privacy$diagnostics$additional" %in%

            retention$violations

    )

})


###### 3.4. Matching Index Retention ####

test_that("Individual matching indices are not retained in public diagnostics", {

    object = public_result_test_object()

    object$generation$diagnostics$matching_indices =

        c(2L, 1L, 3L)

    retention =

        AnonymiseR:::.anon_inspect_public_result_retention(

            object

        )

    expect_false(retention$valid)

    expect_true(

        "generation$diagnostics$matching_indices" %in%

            retention$violations

    )

})


###### 3.5. Individual Distance Retention ####

test_that("Raw individual distances are not retained in privacy diagnostics", {

    object = public_result_test_object()

    object$privacy$diagnostics$individual_distances =

        c(0.1, 0.3, 0.7)

    retention =

        AnonymiseR:::.anon_inspect_public_result_retention(

            object

        )

    expect_false(retention$valid)

    expect_true(

        "privacy$diagnostics$individual_distances" %in%

            retention$violations

    )

})


###### 3.6. Fitted Model Retention ####

test_that("Fitted statistical models are rejected from public results", {

    object = public_result_test_object()

    object$utility$fitted_model = stats::lm(

        income ~ age,

        data = object$data

    )

    retention =

        AnonymiseR:::.anon_inspect_public_result_retention(

            object

        )

    expect_false(retention$valid)

    expect_true(

        "utility$fitted_model" %in%

            retention$violations

    )

})


###### 3.7. Generation Model Retention ####

test_that("Generation model storage is not permitted in public results", {

    object = public_result_test_object()

    object$generation$models = list(

        income = list(
            mean = 2300.5
        )

    )

    retention =

        AnonymiseR:::.anon_inspect_public_result_retention(

            object

        )

    expect_false(retention$valid)

    expect_true(

        "generation$models" %in%

            retention$violations

    )

})


###### 3.8. Environment Retention ####

test_that("Environments are not retained in public diagnostic components", {

    object = public_result_test_object()

    object$specification$environment = new.env()

    retention =

        AnonymiseR:::.anon_inspect_public_result_retention(

            object

        )

    expect_false(retention$valid)

    expect_true(

        "specification$environment" %in%

            retention$violations

    )

})


###### 3.9. Attribute Retention ####

test_that("Original datasets attached as diagnostic attributes are detected", {

    object = public_result_test_object()

    original = data.frame(

        x = c(1, 2, 3)

    )

    attr(
        object$utility,
        "original_data"
    ) = original

    retention =

        AnonymiseR:::.anon_inspect_public_result_retention(

            object = object,

            original = original

        )

    expect_false(retention$valid)

    expect_true(

        "utility@original_data" %in%

            retention$violations

    )

})


###### 3.10. Aggregated Diagnostic Information ####

test_that("Aggregated original-data diagnostics remain available locally", {

    object = public_result_test_object()

    object$utility$distributional$original = data.frame(

        variable = "income",

        mean = 2300.5,

        sd = 800

    )

    object$privacy$diagnostics$distance_summary = list(

        mean = 0.5,

        median = 0.4,

        minimum = 0.1

    )

    retention =

        AnonymiseR:::.anon_inspect_public_result_retention(

            object

        )

    expect_true(retention$valid)

    expect_length(retention$violations, 0L)

})


###### 3.11. Returned Dataset Boundary ####

test_that("Original-derived values in the returned dataset are not treated as diagnostic retention", {

    object = public_result_test_object()

    original = object$data

    retention =

        AnonymiseR:::.anon_inspect_public_result_retention(

            object = object,

            original = original

        )

    expect_true(retention$valid)

    expect_true(retention$source_copy_checked)

    expect_false(retention$formal_privacy_guarantee)

})


###### 3.12. Variable Name Independence ####

test_that("Returned variable names are not confused with restricted diagnostic fields", {

    object = public_result_test_object()

    object$data$source_indices = c(
        10L,
        20L,
        30L
    )

    retention =

        AnonymiseR:::.anon_inspect_public_result_retention(

            object

        )

    expect_true(retention$valid)

    expect_length(retention$violations, 0L)

})


###### 3.13. Retention Validation ####

test_that("Invalid diagnostic retention prevents result finalisation", {

    object = public_result_test_object()

    object$privacy$diagnostics$matching_indices =

        c(1L, 2L, 3L)

    expect_error(

        AnonymiseR:::.anon_finalise_public_result_architecture(

            object

        ),

        regexp = "restricted diagnostic information"

    )

})


#### 4. Result Architecture Metadata ####

###### 4.1. Complete Architecture Construction ####

test_that("Result architecture metadata describes the returned dataset", {

    object = public_result_test_object()

    result =

        AnonymiseR:::.anon_finalise_public_result_architecture(

            object

        )

    architecture = result$metadata$result_architecture

    expect_s3_class(result, "anonymiser")

    expect_identical(

        names(result),

        names(object)

    )

    expect_identical(

        architecture$schema_version,

        "1.0.0"

    )

    expect_identical(

        architecture$class,

        "anonymiser"

    )

    expect_true(architecture$data_available)

    expect_equal(architecture$n_returned, 3L)

    expect_equal(architecture$p_returned, 2L)

    expect_identical(

        architecture$returned_variables,

        c("age", "income")

    )

    expect_true(architecture$generation_complete)

    expect_false(architecture$utility_assessment_complete)

    expect_false(architecture$privacy_assessment_complete)

    expect_true(architecture$retention$valid)

})


###### 4.2. Result Privacy Boundaries ####

test_that("Result architecture does not establish disclosure authorisation", {

    object = public_result_test_object()

    result =

        AnonymiseR:::.anon_finalise_public_result_architecture(

            object

        )

    architecture = result$metadata$result_architecture

    expect_true(architecture$diagnostics_local_only)

    expect_true(architecture$data_export_candidate)

    expect_false(architecture$complete_object_shareable)

    expect_false(architecture$export_authorised)

    expect_false(architecture$formal_privacy_guarantee)

})


###### 4.3. Planning Result Architecture ####

test_that("Planning architecture correctly reports unavailable output data", {

    object = public_result_test_object()

    object["data"] = list(NULL)

    object$generation$status = "not_requested"

    object$metadata$generation_complete = FALSE

    result =

        AnonymiseR:::.anon_finalise_public_result_architecture(

            object

        )

    architecture = result$metadata$result_architecture

    expect_false(architecture$data_available)

    expect_equal(architecture$n_returned, 0L)

    expect_equal(architecture$p_returned, 0L)

    expect_length(architecture$returned_variables, 0L)

    expect_false(architecture$generation_complete)

    expect_false(architecture$data_export_candidate)

    expect_false(architecture$export_authorised)

})


###### 4.4. Unexpected Result Components ####

test_that("Unexpected top-level components invalidate result architecture", {

    object = public_result_test_object()

    object$additional = list()

    expect_error(

        AnonymiseR:::.anon_finalise_public_result_architecture(

            object

        ),

        regexp = "Invalid public result architecture"

    )

})


###### 4.5. Serialisation Compatibility ####

test_that("Public result architecture remains intact after serialisation", {

    object = public_result_test_object()

    result =

        AnonymiseR:::.anon_finalise_public_result_architecture(

            object

        )

    restored = unserialize(

        serialize(
            result,
            connection = NULL
        )

    )

    expect_s3_class(restored, "anonymiser")

    expect_identical(restored, result)

    expect_true(

        restored$metadata$result_architecture$retention$valid

    )

})