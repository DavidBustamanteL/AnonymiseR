######################################### AnonymiseR #########################################
############################### Record-Level Disclosure Tests ################################


#### 1. Test Data ####

###### 1.1. Original Dataset ####

disclosure_original_data = function() {

    data.frame(
        id = seq_len(8),
        age = c(
            20, 20, 30, 30,
            40, 40, 50, 50
        ),
        income = c(
            1000, 1000, 2000, 2000,
            3000, 4000, 5000, 6000
        ),
        gender = factor(
            c(
                "Female", "Female",
                "Male", "Male",
                "Female", "Male",
                "Female", "Male"
            )
        )
    )
}


###### 1.2. Synthetic Dataset ####

disclosure_synthetic_data = function() {

    data.frame(
        id = 101:104,
        age = c(20, 30, 40, 50),
        income = c(1000, 2200, 3000, 5500),
        gender = factor(
            c(
                "Female", "Male",
                "Female", "Male"
            )
        )
    )
}


#### 2. Disclosure Configuration ####

test_that("Default disclosure configuration is valid", {

    config = .anon_disclosure_config()

    expect_s3_class(
        config,
        "anonymiser_disclosure_config"
    )

    expect_equal(config$min_coverage, 1)

    expect_equal(config$dcr_threshold, 0.05)

    expect_equal(config$nndr_threshold, 0.10)

    expect_equal(config$rare_max_count, 2)

    expect_equal(config$max_pairs, 1000000)

    expect_length(config$quantiles, 5)
})


test_that("Invalid disclosure configurations are rejected", {

    expect_error(
        .anon_disclosure_config(min_coverage = 0),
        "min_coverage"
    )

    expect_error(
        .anon_disclosure_config(min_coverage = 1.1),
        "min_coverage"
    )

    expect_error(
        .anon_disclosure_config(min_coverage = NA),
        "min_coverage"
    )

    expect_error(
        .anon_disclosure_config(dcr_threshold = -0.1),
        "dcr_threshold"
    )

    expect_error(
        .anon_disclosure_config(nndr_threshold = 2),
        "nndr_threshold"
    )

    expect_error(
        .anon_disclosure_config(rare_max_count = 1.5),
        "rare_max_count"
    )

    expect_error(
        .anon_disclosure_config(max_pairs = Inf),
        "max_pairs"
    )

    expect_error(
        .anon_disclosure_config(max_pairs = 0),
        "max_pairs"
    )

    expect_error(
        .anon_disclosure_config(
            quantiles = c(0.5, 1.5)
        ),
        "quantiles"
    )

    expect_error(
        .anon_disclosure_config(
            quantiles = c(0.5, 0.5)
        ),
        "quantiles"
    )

    expect_error(
        .anon_disclosure_validate_config(list()),
        "Invalid"
    )
})


test_that("Modified configurations are revalidated", {

    config = .anon_disclosure_config()

    config$min_coverage = -1

    expect_error(
        .anon_disclosure_validate_config(config),
        "min_coverage"
    )
})


#### 3. Numerical Variable Preparation ####

test_that("Non-finite numerical values become unavailable", {

    result = .anon_disclosure_numeric(
        c(1, 2, NA, NaN, Inf, -Inf)
    )

    expect_equal(
        result,
        c(1, 2, NA, NA, NA, NA)
    )
})


test_that("Numerical reference scaling is correct", {

    scaling = .anon_disclosure_numeric_scale(
        c(0, 5, 10)
    )

    expect_false(scaling$constant)

    expect_equal(scaling$scale, 10)

    expect_equal(scaling$range, 1)

    constant = .anon_disclosure_numeric_scale(
        rep(5, 10)
    )

    expect_true(constant$constant)

    expect_equal(constant$range, 0)

    expect_null(
        .anon_disclosure_numeric_scale(
            c(NA_real_, Inf)
        )
    )
})


#### 4. Categorical Variable Preparation ####

test_that("Categorical labels are preserved", {

    result = .anon_disclosure_categorical(
        factor(c("A", "B", NA)),
        family = "label"
    )

    expect_identical(
        result,
        c("A", "B", NA_character_)
    )
})


test_that("Categorical numerical values retain precision", {

    result = .anon_disclosure_categorical(
        c(0, 1, NA, Inf),
        family = "numeric"
    )

    expect_equal(
        result,
        c(0, 1, NA, NA)
    )
})


test_that("Logical values retain their original semantics", {

    result = .anon_disclosure_categorical(
        c(TRUE, FALSE, NA),
        family = "logical"
    )

    expect_identical(
        result,
        c(TRUE, FALSE, NA)
    )
})


#### 5. Variable Compatibility and Selection ####

test_that("Compatible numerical variables are recognised", {

    expect_true(
        .anon_disclosure_compatibility(
            original = c(1L, 2L),
            synthetic = c(1, 2),
            family = "numeric"
        )
    )

    expect_false(
        .anon_disclosure_compatibility(
            original = as.Date("2020-01-01"),
            synthetic = 1,
            family = "numeric"
        )
    )
})


test_that("Factor and character labels are compatible", {

    expect_true(
        .anon_disclosure_compatibility(
            original = factor(c("A", "B")),
            synthetic = c("A", "B"),
            family = "categorical"
        )
    )
})


test_that("Potential identifiers are excluded", {

    result = .anon_disclosure_prepare(
        original = disclosure_original_data(),
        synthetic = disclosure_synthetic_data()
    )

    expect_false(
        "id" %in% result$variables
    )

    expect_true(
        all(
            c("age", "income", "gender") %in%
                result$variables
        )
    )

    expect_identical(
        result$diagnostics$status[
            result$diagnostics$variable == "id"
        ],
        "identifier_excluded"
    )
})


test_that("Explicit disclosure variable selection is supported", {

    result = .anon_disclosure_prepare(
        original = disclosure_original_data(),
        synthetic = disclosure_synthetic_data(),
        variables = c("age", "income")
    )

    expect_identical(
        result$variables,
        c("age", "income")
    )
})


test_that("Unknown disclosure variables are rejected", {

    expect_error(
        .anon_disclosure_prepare(
            original = disclosure_original_data(),
            synthetic = disclosure_synthetic_data(),
            variables = "unknown"
        )
    )
})


test_that("Incompatible variables are explicitly reported", {

    original = disclosure_original_data()

    synthetic = disclosure_synthetic_data()

    synthetic$income =
        as.character(synthetic$income)

    result = .anon_disclosure_prepare(
        original = original,
        synthetic = synthetic
    )

    expect_identical(
        result$diagnostics$status[
            result$diagnostics$variable == "income"
        ],
        "incompatible"
    )

    expect_false(
        "income" %in% result$variables
    )
})


#### 6. Numerical Gower Distance ####

test_that("Numerical Gower distances are correct", {

    x = c(0, 5, 10)

    result = .anon_disclosure_numeric_distance(
        x = x,
        y = 5,
        scaling = .anon_disclosure_numeric_scale(x)
    )

    expect_equal(
        result,
        c(0.5, 0, 0.5)
    )
})


test_that("Distances outside reference ranges are bounded", {

    x = c(0, 5, 10)

    result = .anon_disclosure_numeric_distance(
        x = x,
        y = 100,
        scaling = .anon_disclosure_numeric_scale(x)
    )

    expect_equal(
        result,
        c(1, 1, 1)
    )
})


test_that("Constant numerical variables are handled correctly", {

    x = rep(5, 3)

    scaling = .anon_disclosure_numeric_scale(x)

    expect_equal(
        .anon_disclosure_numeric_distance(
            x,
            5,
            scaling
        ),
        rep(0, 3)
    )

    expect_equal(
        .anon_disclosure_numeric_distance(
            x,
            6,
            scaling
        ),
        rep(1, 3)
    )
})


test_that("Missing numerical values are not compared", {

    x = c(0, NA, 10)

    result = .anon_disclosure_numeric_distance(
        x,
        5,
        .anon_disclosure_numeric_scale(x)
    )

    expect_equal(
        result,
        c(0.5, NA, 0.5)
    )
})


test_that("Extreme numerical ranges remain computationally valid", {

    x = c(-1e308, 0, 1e308)

    result = .anon_disclosure_numeric_distance(
        x,
        0,
        .anon_disclosure_numeric_scale(x)
    )

    expect_true(
        all(is.finite(result))
    )

    expect_equal(
        result,
        c(0.5, 0, 0.5)
    )
})


#### 7. Categorical Gower Distance ####

test_that("Categorical equality receives zero distance", {

    result = .anon_disclosure_categorical_distance(
        x = c("A", "B", "A", NA),
        y = "A"
    )

    expect_equal(
        result,
        c(0, 1, 0, NA)
    )
})


test_that("Missing synthetic categories are not compared", {

    result = .anon_disclosure_categorical_distance(
        x = c("A", "B"),
        y = NA_character_
    )

    expect_true(
        all(is.na(result))
    )
})


#### 8. Mixed-Type Record Comparisons ####

###### 8.1. Mixed-Type Test Data ####

disclosure_mixed_prepared = function() {

    list(
        original = list(
            x = c(0, 10, NA_real_),
            group = c("A", "B", "A")
        ),
        synthetic = list(
            x = 5,
            group = "A"
        ),
        specifications = list(
            x = list(
                family = "numeric",
                scaling =
                    .anon_disclosure_numeric_scale(
                        c(0, 10)
                    )
            ),
            group = list(
                family = "categorical"
            )
        ),
        variables = c("x", "group"),
        n_original = 3L,
        n_synthetic = 1L
    )
}


###### 8.2. Complete Comparisons ####

test_that("Mixed-type Gower distances are correctly averaged", {

    result = .anon_disclosure_compare_record(
        prepared = disclosure_mixed_prepared(),
        row = 1
    )

    expect_equal(
        result$distance,
        c(0.25, 0.75, NA)
    )

    expect_equal(
        result$coverage,
        c(1, 1, 0.5)
    )

    expect_equal(
        result$exact_count,
        0
    )
})


###### 8.3. Partial Comparisons ####

test_that("Partial comparisons require sufficient coverage", {

    result = .anon_disclosure_compare_record(
        prepared = disclosure_mixed_prepared(),
        row = 1,
        min_coverage = 0.5
    )

    expect_equal(
        result$distance,
        c(0.25, 0.75, 0)
    )

    expect_equal(
        result$exact_count,
        0
    )
})


test_that("Zero partial distance does not imply an exact match", {

    prepared = disclosure_mixed_prepared()

    prepared$synthetic$x = NA_real_

    result = .anon_disclosure_compare_record(
        prepared = prepared,
        row = 1,
        min_coverage = 0.5
    )

    expect_equal(
        result$distance,
        c(0, 1, 0)
    )

    expect_equal(
        result$exact_count,
        0
    )
})


#### 9. Distance to Closest Record ####

test_that("DCR identifies the minimum available distance", {

    expect_equal(
        .anon_disclosure_dcr(
            c(0.3, 0.1, 0.5, NA)
        ),
        0.1
    )

    expect_equal(
        .anon_disclosure_dcr(
            c(0, 0.5)
        ),
        0
    )

    expect_true(
        is.na(
            .anon_disclosure_dcr(
                c(NA_real_, NA_real_)
            )
        )
    )
})


#### 10. Nearest-Neighbour Distance Ratio ####

test_that("NNDR is calculated correctly", {

    expect_equal(
        .anon_disclosure_nndr(
            c(0.1, 0.2, 0.4)
        ),
        0.5
    )

    expect_equal(
        .anon_disclosure_nndr(
            c(0.2, 0.1, 0.1)
        ),
        1
    )

    expect_equal(
        .anon_disclosure_nndr(
            c(0, 0.3, 0.5)
        ),
        0
    )
})


test_that("Undefined nearest-neighbour ratios remain unavailable", {

    expect_true(
        is.na(
            .anon_disclosure_nndr(
                c(0, 0, 0.4)
            )
        )
    )

    expect_true(
        is.na(
            .anon_disclosure_nndr(0.1)
        )
    )

    expect_true(
        is.na(
            .anon_disclosure_nndr(
                c(0.1, NA)
            )
        )
    )
})


test_that("Nearest-distance ties use conservative coverage", {

    expect_equal(
        .anon_disclosure_closest_coverage(
            distances = c(0, 0, 0.5),
            coverage = c(1, 0.5, 1)
        ),
        0.5
    )
})


#### 11. Duplicate Diagnostics ####

test_that("Exact duplicate groups are correctly identified", {

    values = list(
        x = c(1, 1, 2, 3, 3),
        y = c("A", "A", "B", "C", "C")
    )

    result =
        .anon_disclosure_duplicates(
            values,
            n = 5
        )

    expect_equal(result$n_total, 5)

    expect_equal(result$n_complete, 5)

    expect_equal(result$n_unique_records, 3)

    expect_equal(result$n_duplicate_groups, 2)

    expect_equal(result$n_duplicate_rows, 4)

    expect_equal(result$n_excess_duplicates, 2)

    expect_equal(result$duplicate_rate, 0.8)
})


test_that("Incomplete observations are excluded from duplicate calculations", {

    values = list(
        x = c(1, 1, NA, NA),
        y = c("A", "A", "B", "B")
    )

    result = .anon_disclosure_duplicates(
        values,
        n = 4
    )

    expect_equal(result$n_complete, 2)

    expect_equal(result$n_incomplete, 2)

    expect_equal(result$n_duplicate_groups, 1)

    expect_equal(result$n_duplicate_rows, 2)

    expect_equal(result$duplicate_rate, 1)
})


test_that("Numerical precision is retained in duplicate detection", {

    values = list(
        x = c(
            1,
            1 + .Machine$double.eps,
            1
        )
    )

    result = .anon_disclosure_duplicates(
        values,
        n = 3
    )

    expect_equal(result$n_unique_records, 2)

    expect_equal(result$n_duplicate_rows, 2)
})


test_that("Unavailable duplicate rates are represented as missing", {

    result = .anon_disclosure_duplicates(
        list(
            x = c(NA_real_, NA_real_)
        ),
        n = 2
    )

    expect_equal(result$n_complete, 0)

    expect_equal(result$n_duplicate_rows, 0)

    expect_true(
        is.na(result$duplicate_rate)
    )
})


#### 12. Exact and Rare Record Matches ####

test_that("Exact matching counts synthetic observations rather than pairs", {

    result = .anon_disclosure_match_summary(
        matches = c(0, 1, 2, 5, NA),
        rare_max_count = 2
    )

    expect_equal(result$n_assessed, 4)

    expect_equal(result$n_exact_matches, 3)

    expect_equal(result$exact_match_rate, 0.75)

    expect_equal(result$n_unique_original_matches, 1)

    expect_equal(result$n_rare_matches, 2)

    expect_equal(result$rare_match_rate, 0.5)

    expect_equal(result$n_matched_pairs, 8)
})


test_that("Rare match definitions are configurable", {

    result = .anon_disclosure_match_summary(
        matches = c(0, 1, 2, 3),
        rare_max_count = 1
    )

    expect_equal(
        result$n_rare_matches,
        1
    )
})


test_that("Unavailable exact matching does not imply no disclosure", {

    result = .anon_disclosure_match_summary(
        matches = c(NA_integer_, NA_integer_)
    )

    expect_equal(result$n_assessed, 0)

    expect_true(
        is.na(result$n_exact_matches)
    )

    expect_true(
        is.na(result$exact_match_rate)
    )
})


#### 13. Aggregated Distance Diagnostics ####

test_that("Distance distribution summaries are correct", {

    result = .anon_disclosure_distance_summary(
        distances = c(0, 0.1, 0.2, NA),
        threshold = 0.15,
        quantiles = c(0.25, 0.50, 0.75)
    )

    expect_equal(result$n_assessed, 3)

    expect_equal(result$n_unassessed, 1)

    expect_equal(result$minimum, 0)

    expect_equal(result$maximum, 0.2)

    expect_equal(result$mean, 0.1)

    expect_equal(result$median, 0.1)

    expect_equal(result$sd, 0.1)

    expect_equal(
        unname(result$quantiles),
        c(0.05, 0.10, 0.15)
    )

    expect_equal(result$n_below_threshold, 2)

    expect_equal(result$rate_below_threshold, 2 / 3)
})


test_that("Unavailable distance summaries remain missing", {

    result = .anon_disclosure_distance_summary(
        distances = c(NA_real_, NA_real_),
        threshold = 0.05,
        quantiles = 0.5
    )

    expect_equal(result$n_assessed, 0)

    expect_equal(result$n_unassessed, 2)

    expect_true(is.na(result$mean))

    expect_true(is.na(result$median))

    expect_true(is.na(result$rate_below_threshold))
})


#### 14. Complete Record-Level Disclosure Assessment ####

test_that("Complete disclosure assessment returns expected components", {

    result = .anon_assess_record_disclosure(
        original = disclosure_original_data(),
        synthetic = disclosure_synthetic_data(),
        variables = c("age", "income", "gender")
    )

    expect_s3_class(
        result,
        "anonymiser_record_disclosure"
    )

    expect_identical(
        result$status,
        "assessed"
    )

    expect_equal(
        result$assessment$n_original,
        8
    )

    expect_equal(
        result$assessment$n_synthetic,
        4
    )

    expect_equal(
        result$assessment$n_eligible_variables,
        3
    )

    expect_equal(
        result$assessment$n_candidate_pairs,
        32
    )

    expect_equal(
        result$exact_matches$n_exact_matches,
        2
    )

    expect_equal(
        result$exact_matches$exact_match_rate,
        0.5
    )

    expect_equal(
        result$exact_matches$n_matched_pairs,
        3
    )

    expect_equal(
        result$exact_matches$n_unique_original_matches,
        1
    )

    expect_equal(
        result$exact_matches$n_rare_matches,
        2
    )

    expect_equal(
        result$duplicates$original$n_duplicate_rows,
        4
    )

    expect_equal(
        result$duplicates$synthetic$n_duplicate_rows,
        0
    )

    expect_equal(
        result$dcr$n_assessed,
        4
    )

    expect_equal(
        result$nndr$n_assessed,
        3
    )

    expect_equal(
        result$nndr_unavailable_despite_dcr,
        1
    )
})


test_that("Identical datasets exhibit complete exact matching", {

    data = disclosure_original_data()

    result = .anon_assess_record_disclosure(
        original = data,
        synthetic = data,
        variables = c("age", "income", "gender")
    )

    expect_equal(
        result$exact_matches$exact_match_rate,
        1
    )

    expect_equal(
        result$dcr$mean,
        0
    )

    expect_equal(
        result$dcr$maximum,
        0
    )
})


test_that("Missingness limits complete record-level assessment", {

    original = disclosure_original_data()

    synthetic = disclosure_synthetic_data()

    synthetic$income[1] = NA_real_

    result = .anon_assess_record_disclosure(
        original = original,
        synthetic = synthetic,
        variables = c("age", "income", "gender")
    )

    expect_identical(
        result$status,
        "partially_assessed"
    )

    expect_equal(
        result$dcr$n_assessed,
        3
    )

    expect_equal(
        result$exact_matches$n_assessed,
        3
    )

    expect_equal(
        result$duplicates$synthetic$n_incomplete,
        1
    )
})


test_that("Explicit partial coverage increases distance availability", {

    original = disclosure_original_data()

    synthetic = disclosure_synthetic_data()

    synthetic$income[1] = NA_real_

    result = .anon_assess_record_disclosure(
        original = original,
        synthetic = synthetic,
        variables = c("age", "income", "gender"),
        config = .anon_disclosure_config(
            min_coverage = 0.5
        )
    )

    expect_equal(
        result$dcr$n_assessed,
        4
    )

    expect_equal(
        result$exact_matches$n_assessed,
        3
    )

    expect_equal(
        result$coverage$minimum,
        2 / 3
    )
})


test_that("Computational pair limits prevent incomplete silent comparisons", {

    result = .anon_assess_record_disclosure(
        original = disclosure_original_data(),
        synthetic = disclosure_synthetic_data(),
        config = .anon_disclosure_config(
            max_pairs = 10
        )
    )

    expect_identical(
        result$status,
        "pair_limit_exceeded"
    )

    expect_equal(
        result$assessment$n_candidate_pairs,
        32
    )

    expect_equal(
        result$dcr$n_assessed,
        0
    )

    expect_equal(
        result$exact_matches$n_assessed,
        0
    )

    expect_true(
        is.na(
            result$exact_matches$exact_match_rate
        )
    )
})


test_that("Identifier-only selections cannot establish record safety", {

    result = .anon_assess_record_disclosure(
        original = disclosure_original_data(),
        synthetic = disclosure_synthetic_data(),
        variables = "id"
    )

    expect_identical(
        result$status,
        "no_eligible_variables"
    )

    expect_equal(
        result$assessment$n_eligible_variables,
        0
    )

    expect_true(
        is.na(
            result$exact_matches$exact_match_rate
        )
    )
})


#### 15. Privacy and Input Preservation ####

test_that("Disclosure results contain aggregate diagnostics only", {

    result = .anon_assess_record_disclosure(
        original = disclosure_original_data(),
        synthetic = disclosure_synthetic_data()
    )

    expect_true(result$privacy$local_only)

    expect_true(result$privacy$aggregate_only)

    expect_false(
        result$privacy$original_records_returned
    )

    expect_false(
        result$privacy$synthetic_records_returned
    )

    expect_false(
        result$privacy$matching_indices_returned
    )

    expect_false(
        result$privacy$individual_distances_returned
    )

    expect_false(
        result$privacy$anonymity_guaranteed
    )

    expect_false(
        result$privacy$differential_privacy_guaranteed
    )

    expect_false(
        any(
            c(
                "original",
                "synthetic",
                "matching_indices",
                "individual_distances"
            ) %in% names(result)
        )
    )
})


test_that("Record disclosure assessment preserves both input datasets", {

    original = disclosure_original_data()

    synthetic = disclosure_synthetic_data()

    original_copy = original

    synthetic_copy = synthetic

    .anon_assess_record_disclosure(
        original = original,
        synthetic = synthetic
    )

    expect_identical(
        original,
        original_copy
    )

    expect_identical(
        synthetic,
        synthetic_copy
    )
})


test_that("Record disclosure assessment does not alter the random seed", {

    set.seed(123)

    initial_seed = .Random.seed

    .anon_assess_record_disclosure(
        original = disclosure_original_data(),
        synthetic = disclosure_synthetic_data()
    )

    expect_identical(
        .Random.seed,
        initial_seed
    )
})


#### 16. Disclosure Capability Metadata ####

test_that("Record-level disclosure capabilities are correctly reported", {

    result = .anon_disclosure_metadata()

    expect_true(result$available)

    expect_true(result$local_only)

    expect_true(result$record_level_available)

    expect_true(result$exact_match_available)

    expect_true(result$duplicate_detection_available)

    expect_true(result$rare_match_available)

    expect_true(result$distance_available)

    expect_true(result$dcr_available)

    expect_true(result$nndr_available)

    expect_false(result$identity_available)

    expect_false(result$attribute_available)

    expect_false(result$performed)

    expect_false(result$record_level_assessed)

    expect_identical(
        result$status,
        "not_performed"
    )

    expect_null(result$diagnostics)
})