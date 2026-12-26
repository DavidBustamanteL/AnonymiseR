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

    expect_true(result$identity_available)

    expect_true(result$attribute_available)

    expect_true(result$equivalence_classes_available)

    expect_true(result$k_anonymity_available)

    expect_true(result$l_diversity_available)

    expect_true(result$t_closeness_available)

    expect_true(result$reference_linkage_available)

    expect_true(result$attribute_concentration_available)

    expect_true(result$preserved_disclosure_available)

    expect_false(result$identity_assessed)

    expect_false(result$attribute_assessed)

    expect_false(result$performed)

    expect_false(result$record_level_assessed)

    expect_identical(
        result$status,
        "not_performed"
    )

    expect_null(result$diagnostics)
})


#### 17. Identity Disclosure Test Data ####

###### 17.1. Original Dataset ####

identity_original_data = function() {

    data.frame(
        id = 1:8,

        age = c(
            20, 20, 30, 30,
            40, 40, 50, 50
        ),

        health = factor(
            c(
                "A", "A", "A", "B",
                "B", "B", "B", "B"
            )
        ),

        income = c(
            1000, 1000, 2000, 2000,
            3000, 3000, 4000, 4000
        )
    )
}


###### 17.2. Synthetic Dataset ####

identity_synthetic_data = function() {

    data.frame(
        id = c(1, 101, 3, 102),

        age = c(
            20, 20, 30, 60
        ),

        health = factor(
            c("A", "B", "A", "B")
        ),

        income = c(
            1000, 1500, 2000, 5000
        )
    )
}


#### 18. Identity Disclosure Configuration ####

test_that("Identity disclosure configuration is correctly constructed", {

    config = .anon_identity_config()

    expect_s3_class(
        config,
        "anonymiser_identity_config"
    )

    expect_equal(config$k, 5)

    expect_equal(config$l, 2)

    expect_equal(config$t, 0.20)

    expect_equal(
        config$dominance_threshold,
        0.80
    )

    expect_equal(
        config$min_sensitive_coverage,
        1
    )

    expect_equal(
        config$max_t_work,
        1000000
    )
})


test_that("Invalid identity configurations are rejected", {

    expect_error(
        .anon_identity_config(k = 0),
        "k"
    )

    expect_error(
        .anon_identity_config(k = 2.5),
        "k"
    )

    expect_error(
        .anon_identity_config(l = 0),
        "l"
    )

    expect_error(
        .anon_identity_config(t = 1.1),
        "t"
    )

    expect_error(
        .anon_identity_config(t = -1),
        "t"
    )

    expect_error(
        .anon_identity_config(
            dominance_threshold = 0
        ),
        "dominance_threshold"
    )

    expect_error(
        .anon_identity_config(
            min_sensitive_coverage = 0
        ),
        "min_sensitive_coverage"
    )

    expect_error(
        .anon_identity_config(
            max_t_work = Inf
        ),
        "max_t_work"
    )

    expect_error(
        .anon_identity_validate_config(list()),
        "Invalid"
    )
})


test_that("Identity configurations are revalidated", {

    config = .anon_identity_config()

    config$k = -1

    expect_error(
        .anon_identity_validate_config(config),
        "k"
    )
})


#### 19. Disclosure Variable Roles ####

test_that("Disclosure roles support explicit variable selection", {

    result = .anon_identity_roles(
        original = identity_original_data(),
        synthetic = identity_synthetic_data(),
        quasi_identifiers = "age",
        sensitive = c("income", "health"),
        preserved = c("age", "id")
    )

    expect_identical(
        result$quasi_identifiers,
        "age"
    )

    expect_identical(
        result$sensitive,
        c("health", "income")
    )

    expect_identical(
        result$preserved,
        c("id", "age")
    )
})


test_that("Unknown and duplicated disclosure variables are rejected", {

    original = identity_original_data()

    synthetic = identity_synthetic_data()

    expect_error(
        .anon_identity_roles(
            original,
            synthetic,
            quasi_identifiers = "unknown"
        ),
        "Unknown"
    )

    expect_error(
        .anon_identity_roles(
            original,
            synthetic,
            quasi_identifiers = c("age", "age")
        ),
        "Duplicated"
    )

    expect_error(
        .anon_identity_roles(
            original,
            synthetic,
            sensitive = NA_character_
        ),
        "Invalid"
    )
})


test_that("Sensitive and quasi-identifier roles cannot overlap", {

    expect_error(
        .anon_identity_roles(
            original = identity_original_data(),
            synthetic = identity_synthetic_data(),
            quasi_identifiers = "age",
            sensitive = "age"
        ),
        "simultaneously"
    )
})


test_that("Preserved variables may also have sensitive roles", {

    result = .anon_identity_roles(
        original = identity_original_data(),
        synthetic = identity_synthetic_data(),
        sensitive = "health",
        preserved = "health"
    )

    expect_identical(
        result$sensitive,
        result$preserved
    )
})


test_that("Direct identifiers cannot become quasi-identifiers silently", {

    expect_error(
        .anon_assess_identity_disclosure(
            original = identity_original_data(),
            synthetic = identity_synthetic_data(),
            quasi_identifiers = "id"
        ),
        "Ineligible"
    )
})


#### 20. Equivalence Class Construction ####

test_that("Identical quasi-identifier combinations form equivalence classes", {

    result = .anon_equivalence_ids(
        values = list(
            age = c(20, 20, 30, 30),
            group = c("A", "A", "A", "B")
        ),
        n = 4
    )

    expect_equal(
        result,
        c(1, 1, 2, 3)
    )

    expect_equal(
        length(unique(result)),
        3
    )
})


test_that("Incomplete quasi-identifier combinations remain unassessed", {

    result = .anon_equivalence_ids(
        values = list(
            age = c(20, 20, NA, 30),
            group = c("A", "A", "B", NA)
        ),
        n = 4
    )

    expect_equal(
        result,
        c(1, 1, NA, NA)
    )
})


test_that("Equivalence classes preserve numerical precision", {

    result = .anon_equivalence_ids(
        values = list(
            x = c(
                1,
                1 + .Machine$double.eps,
                1
            )
        ),
        n = 3
    )

    expect_equal(
        result,
        c(1, 2, 1)
    )
})


test_that("Empty quasi-identifier selections create no equivalence classes", {

    result = .anon_equivalence_ids(
        values = list(),
        n = 3
    )

    expect_true(
        all(is.na(result))
    )

    expect_length(result, 3)
})


test_that("Original and synthetic equivalence classes share consistent identifiers", {

    result = .anon_equivalence_shared(
        original_values = list(
            age = c(20, 20, 30, 40)
        ),
        synthetic_values = list(
            age = c(20, 30, 50)
        ),
        n_original = 4,
        n_synthetic = 3
    )

    expect_equal(
        result$original_counts,
        c(2, 1, 1, 0)
    )

    expect_equal(
        result$synthetic_counts,
        c(1, 1, 0, 1)
    )

    expect_equal(
        result$n_groups,
        4
    )

    expect_equal(
        result$original_ids[1],
        result$synthetic_ids[1]
    )
})


#### 21. k-Anonymity Diagnostics ####

test_that("k-anonymity class sizes are correctly assessed", {

    result = .anon_assess_k_anonymity(
        counts = c(1, 2, 5),
        n_total = 8,
        k = 3
    )

    expect_equal(result$n_classes, 3)

    expect_equal(result$n_complete, 8)

    expect_equal(result$minimum_class_size, 1)

    expect_equal(result$maximum_class_size, 5)

    expect_equal(result$median_class_size, 2)

    expect_equal(result$n_unique_records, 1)

    expect_equal(result$unique_record_rate, 1 / 8)

    expect_equal(
        result$mean_reciprocal_class_size,
        3 / 8
    )

    expect_false(result$threshold_satisfied)

    expect_equal(
        result$violations$n_flagged_classes,
        2
    )

    expect_equal(
        result$violations$n_flagged_rows,
        3
    )

    expect_equal(
        result$violations$flagged_row_rate,
        3 / 8
    )
})


test_that("Complete equivalence classes can satisfy k-anonymity", {

    result = .anon_assess_k_anonymity(
        counts = c(5, 5, 10),
        n_total = 20,
        k = 5
    )

    expect_true(
        result$threshold_satisfied
    )

    expect_equal(
        result$violations$n_flagged_rows,
        0
    )
})


test_that("Incomplete assessment cannot establish complete k-anonymity", {

    result = .anon_assess_k_anonymity(
        counts = c(5, 5),
        n_total = 12,
        k = 5
    )

    expect_identical(
        result$status,
        "partially_assessed"
    )

    expect_equal(
        result$n_incomplete,
        2
    )

    expect_equal(
        result$coverage,
        10 / 12
    )

    expect_true(
        is.na(result$threshold_satisfied)
    )
})


test_that("Unavailable equivalence classes do not imply safety", {

    result = .anon_assess_k_anonymity(
        counts = integer(0),
        n_total = 10
    )

    expect_identical(
        result$status,
        "not_assessed"
    )

    expect_true(
        is.na(result$minimum_class_size)
    )

    expect_true(
        is.na(result$threshold_satisfied)
    )

    expect_true(
        is.na(
            result$violations$flagged_row_rate
        )
    )
})


#### 22. Original Reference Linkage ####

test_that("Reference linkage distinguishes matched and unmatched observations", {

    shared = .anon_equivalence_shared(
        original_values = list(
            age = c(20, 20, 30, 40)
        ),
        synthetic_values = list(
            age = c(20, 30, 50)
        ),
        n_original = 4,
        n_synthetic = 3
    )

    result = .anon_assess_reference_linkage(
        shared,
        k = 2
    )

    expect_equal(result$n_assessed, 3)

    expect_equal(result$n_matched, 2)

    expect_equal(result$n_unmatched, 1)

    expect_equal(result$match_rate, 2 / 3)

    expect_equal(result$n_unique_matches, 1)

    expect_equal(result$unique_match_rate, 0.5)

    expect_equal(result$n_below_k, 1)

    expect_equal(result$below_k_rate, 0.5)

    expect_equal(
        result$mean_reciprocal_class_size,
        0.75
    )
})


test_that("Absent original reference matches remain distinct from unavailable comparisons", {

    shared = .anon_equivalence_shared(
        original_values = list(
            age = c(20, 20)
        ),
        synthetic_values = list(
            age = c(50, 60)
        ),
        n_original = 2,
        n_synthetic = 2
    )

    result = .anon_assess_reference_linkage(
        shared
    )

    expect_equal(result$n_matched, 0)

    expect_equal(result$n_unmatched, 2)

    expect_equal(result$match_rate, 0)

    expect_true(
        is.na(result$unique_match_rate)
    )
})


#### 23. Sensitive Attribute Diversity ####

test_that("Uniform categorical frequencies maximise entropy", {

    result = .anon_attribute_diversity(
        c("A", "A", "B", "B")
    )

    expect_equal(result$distinct, 2)

    expect_equal(
        result$entropy,
        log(2)
    )

    expect_equal(
        result$effective_diversity,
        2
    )

    expect_equal(
        result$dominance,
        0.5
    )
})


test_that("Homogeneous sensitive values exhibit minimum diversity", {

    result = .anon_attribute_diversity(
        rep("A", 10)
    )

    expect_equal(result$distinct, 1)

    expect_equal(result$entropy, 0)

    expect_equal(
        result$effective_diversity,
        1
    )

    expect_equal(result$dominance, 1)
})


test_that("Imbalanced distributions have lower effective diversity", {

    result = .anon_attribute_diversity(
        c(rep("A", 9), "B")
    )

    expect_equal(result$distinct, 2)

    expect_true(
        result$effective_diversity < 2
    )

    expect_equal(
        result$dominance,
        0.9
    )
})


test_that("Missing sensitive attributes do not imply diversity", {

    result = .anon_attribute_diversity(
        c(NA_character_, NA_character_)
    )

    expect_true(is.na(result$distinct))

    expect_true(is.na(result$entropy))

    expect_true(is.na(result$dominance))
})


#### 24. t-Closeness Diagnostics ####

###### 24.1. Categorical t-Closeness ####

test_that("Categorical t-closeness equals total variation distance", {

    reference =
        .anon_attribute_reference(
            x = c("A", "A", "B", "B"),
            family = "categorical"
        )

    expect_equal(
        .anon_attribute_t_categorical(
            c("A", "B"),
            reference
        ),
        0
    )

    expect_equal(
        .anon_attribute_t_categorical(
            c("A", "A"),
            reference
        ),
        0.5
    )
})


###### 24.2. Numerical t-Closeness ####

test_that("Numerical t-closeness equals normalised Wasserstein distance", {

    reference =
        .anon_attribute_reference(
            x = c(0, 10),
            family = "numeric"
        )

    expect_equal(
        .anon_attribute_t_numeric(
            c(0, 10),
            reference
        ),
        0
    )

    expect_equal(
        .anon_attribute_t_numeric(
            c(0, 0),
            reference
        ),
        0.5
    )
})


test_that("Constant numerical attributes have zero distributional distance", {

    reference =
        .anon_attribute_reference(
            x = rep(5, 10),
            family = "numeric"
        )

    expect_equal(
        .anon_attribute_t_numeric(
            c(5, 5),
            reference
        ),
        0
    )
})


test_that("Numerical t-closeness supports extreme reference ranges", {

    reference =
        .anon_attribute_reference(
            x = c(-1e308, 1e308),
            family = "numeric"
        )

    result =
        .anon_attribute_t_numeric(
            x = -1e308,
            reference = reference
        )

    expect_true(is.finite(result))

    expect_equal(result, 0.5)
})


#### 25. Complete Sensitive Attribute Assessment ####

test_that("Sensitive attribute disclosure diagnostics identify homogeneous classes", {

    result = .anon_assess_sensitive_attribute(
        x = c("A", "A", "A", "B"),
        ids = c(1, 1, 2, 2),
        family = "categorical",
        config = .anon_identity_config()
    )

    expect_identical(
        result$status,
        "assessed"
    )

    expect_equal(result$n_classes, 2)

    expect_equal(result$n_covered_classes, 2)

    expect_equal(
        result$distinct_l_diversity$
            violations$n_flagged_classes,
        1
    )

    expect_equal(
        result$entropy_l_diversity$
            violations$n_flagged_classes,
        1
    )

    expect_equal(
        result$concentration$
            violations$n_flagged_rows,
        2
    )

    expect_equal(
        result$t_closeness$
            distribution$maximum,
        0.25
    )

    expect_equal(
        result$t_closeness$
            violations$n_flagged_classes,
        2
    )
})


test_that("Numerical attributes use t-closeness instead of categorical diversity", {

    result = .anon_assess_sensitive_attribute(
        x = c(0, 0, 10, 10),
        ids = c(1, 1, 2, 2),
        family = "numeric",
        config = .anon_identity_config()
    )

    expect_false(
        result$distinct_l_diversity$applicable
    )

    expect_false(
        result$entropy_l_diversity$applicable
    )

    expect_false(
        result$concentration$applicable
    )

    expect_identical(
        result$t_closeness$metric,
        "normalised_wasserstein"
    )

    expect_equal(
        result$t_closeness$
            distribution$maximum,
        0.5
    )
})


test_that("Missing sensitive observations limit class coverage", {

    result = .anon_assess_sensitive_attribute(
        x = c("A", NA, "A", "B"),
        ids = c(1, 1, 2, 2),
        family = "categorical",
        config = .anon_identity_config()
    )

    expect_identical(
        result$status,
        "partially_assessed"
    )

    expect_equal(
        result$n_covered_classes,
        1
    )

    expect_equal(
        result$n_covered_rows,
        2
    )

    expect_equal(
        result$distinct_l_diversity$
            violations$n_assessed_classes,
        1
    )
})


test_that("Explicit sensitive coverage thresholds permit partial classes", {

    result = .anon_assess_sensitive_attribute(
        x = c("A", NA, "A", "B"),
        ids = c(1, 1, 2, 2),
        family = "categorical",
        config = .anon_identity_config(
            min_sensitive_coverage = 0.5
        )
    )

    expect_equal(
        result$n_covered_classes,
        2
    )

    expect_equal(
        result$n_covered_rows,
        4
    )

    expect_equal(
        result$coverage$minimum,
        0.5
    )
})


test_that("Numerical t-closeness respects computational limits", {

    result = .anon_assess_sensitive_attribute(
        x = 1:10,
        ids = rep(1:5, each = 2),
        family = "numeric",
        config = .anon_identity_config(
            max_t_work = 1
        )
    )

    expect_true(
        result$t_closeness$work_limit_exceeded
    )

    expect_identical(
        result$status,
        "partially_assessed"
    )

    expect_equal(
        result$t_closeness$
            distribution$n_assessed_classes,
        0
    )

    expect_true(
        is.na(
            result$t_closeness$
                distribution$maximum
        )
    )
})


#### 26. Preserved Variable Disclosure ####

test_that("Preserved identifiers receive an explicit overlap assessment", {

    result = .anon_assess_identity_disclosure(
        original = identity_original_data(),
        synthetic = identity_synthetic_data(),
        quasi_identifiers = "age",
        preserved = "id"
    )

    preserved =
        result$preserved

    expect_true(preserved$requested)

    expect_equal(preserved$n_preserved, 1)

    expect_equal(
        preserved$n_potential_identifiers,
        1
    )

    expect_true(
        preserved$variables$potential_identifier
    )

    expect_equal(
        preserved$variables$
            n_original_value_matches,
        2
    )

    expect_equal(
        preserved$variables$
            original_value_match_rate,
        0.5
    )

    expect_equal(
        preserved$variables$
            n_unique_original_matches,
        2
    )
})


test_that("Joint preserved-variable combinations are assessed", {

    result = .anon_assess_identity_disclosure(
        original = identity_original_data(),
        synthetic = identity_synthetic_data(),
        quasi_identifiers = "age",
        preserved = c("id", "age")
    )

    expect_equal(
        result$preserved$n_preserved,
        2
    )

    expect_equal(
        result$preserved$n_quasi_identifiers,
        1
    )

    expect_equal(
        result$preserved$joint_overlap$n_matched,
        2
    )

    expect_equal(
        result$preserved$joint_overlap$match_rate,
        0.5
    )
})


test_that("Preserved sensitive attributes are explicitly identified", {

    result = .anon_assess_identity_disclosure(
        original = identity_original_data(),
        synthetic = identity_synthetic_data(),
        quasi_identifiers = "age",
        sensitive = "health",
        preserved = "health"
    )

    expect_equal(
        result$preserved$n_sensitive,
        1
    )

    expect_true(
        result$preserved$variables$sensitive
    )
})


test_that("Preserved-variable assessments remain available without quasi-identifiers", {

    result = .anon_assess_identity_disclosure(
        original = identity_original_data(),
        synthetic = identity_synthetic_data(),
        preserved = "id"
    )

    expect_identical(
        result$status,
        "no_quasi_identifiers"
    )

    expect_true(
        result$preserved$requested
    )

    expect_equal(
        result$preserved$joint_overlap$n_matched,
        2
    )
})


#### 27. Complete Identity Disclosure Assessment ####

test_that("Complete identity and attribute disclosure assessment is correct", {

    result = .anon_assess_identity_disclosure(
        original = identity_original_data(),
        synthetic = identity_synthetic_data(),
        quasi_identifiers = "age",
        sensitive = c("health", "income"),
        preserved = "id",
        config = .anon_identity_config(
            k = 2
        )
    )

    expect_s3_class(
        result,
        "anonymiser_identity_disclosure"
    )

    expect_identical(
        result$status,
        "assessed"
    )

    expect_equal(
        result$identity$original$n_classes,
        4
    )

    expect_equal(
        result$identity$synthetic$n_classes,
        3
    )

    expect_true(
        result$identity$original$
            threshold_satisfied
    )

    expect_false(
        result$identity$synthetic$
            threshold_satisfied
    )

    expect_equal(
        result$identity$synthetic$
            n_unique_records,
        2
    )

    expect_equal(
        result$identity$reference_linkage$
            n_matched,
        3
    )

    expect_equal(
        result$identity$reference_linkage$
            n_unmatched,
        1
    )

    expect_equal(
        result$identity$reference_linkage$
            mean_reciprocal_class_size,
        0.5
    )

    expect_length(
        result$attributes,
        2
    )

    expect_equal(
        result$attributes$health$original$
            distinct_l_diversity$
                violations$n_flagged_classes,
        3
    )

    expect_equal(
        result$attributes$health$original$
            t_closeness$distribution$maximum,
        0.625
    )

    expect_equal(
        result$attributes$health$original$
            linked_concentration$n_flagged_rows,
        2
    )

    expect_equal(
        result$attributes$health$original$
            linked_concentration$n_assessed_rows,
        3
    )

    expect_identical(
        result$attributes$income$original$
            t_closeness$metric,
        "normalised_wasserstein"
    )
})


test_that("Quasi-identifiers are never selected automatically", {

    result = .anon_assess_identity_disclosure(
        original = identity_original_data(),
        synthetic = identity_synthetic_data()
    )

    expect_identical(
        result$status,
        "no_quasi_identifiers"
    )

    expect_length(
        result$roles$quasi_identifiers,
        0
    )

    expect_false(
        any(
            result$candidates$
                selected_quasi_identifier
        )
    )

    expect_true(
        any(
            result$candidates$
                eligible_candidate
        )
    )
})


test_that("Incomplete quasi-identifiers are reported explicitly", {

    original = identity_original_data()

    synthetic = identity_synthetic_data()

    synthetic$age[1] = NA

    result = .anon_assess_identity_disclosure(
        original = original,
        synthetic = synthetic,
        quasi_identifiers = "age"
    )

    expect_identical(
        result$status,
        "partially_assessed"
    )

    expect_equal(
        result$identity$synthetic$n_complete,
        3
    )

    expect_equal(
        result$identity$synthetic$n_incomplete,
        1
    )

    expect_equal(
        result$identity$reference_linkage$
            n_assessed,
        3
    )
})


#### 28. Privacy and Input Preservation ####

test_that("Identity disclosure assessment returns no individual sensitive records", {

    result = .anon_assess_identity_disclosure(
        original = identity_original_data(),
        synthetic = identity_synthetic_data(),
        quasi_identifiers = "age",
        sensitive = "health",
        preserved = "id"
    )

    expect_true(result$privacy$local_only)

    expect_true(result$privacy$aggregate_only)

    expect_false(
        result$privacy$
            equivalence_class_ids_returned
    )

    expect_false(
        result$privacy$
            original_records_returned
    )

    expect_false(
        result$privacy$
            synthetic_records_returned
    )

    expect_false(
        result$privacy$
            sensitive_values_returned
    )

    expect_false(
        result$privacy$
            matching_indices_returned
    )

    expect_false(
        result$privacy$
            anonymity_guaranteed
    )

    expect_false(
        result$privacy$
            differential_privacy_guaranteed
    )
})


test_that("Identity disclosure assessment preserves both input datasets", {

    original = identity_original_data()

    synthetic = identity_synthetic_data()

    original_copy = original

    synthetic_copy = synthetic

    .anon_assess_identity_disclosure(
        original = original,
        synthetic = synthetic,
        quasi_identifiers = "age",
        sensitive = "health",
        preserved = "id"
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


test_that("Identity disclosure assessment preserves the random number generator", {

    set.seed(123)

    initial_seed = .Random.seed

    .anon_assess_identity_disclosure(
        original = identity_original_data(),
        synthetic = identity_synthetic_data(),
        quasi_identifiers = "age",
        sensitive = "health"
    )

    expect_identical(
        .Random.seed,
        initial_seed
    )
})


#### 29. Identity and Attribute Capability Metadata ####

test_that("Identity and attribute disclosure capabilities are available", {

    result = .anon_disclosure_metadata()

    expect_true(result$identity_available)

    expect_true(result$attribute_available)

    expect_true(
        result$equivalence_classes_available
    )

    expect_true(
        result$k_anonymity_available
    )

    expect_true(
        result$l_diversity_available
    )

    expect_true(
        result$t_closeness_available
    )

    expect_true(
        result$reference_linkage_available
    )

    expect_true(
        result$attribute_concentration_available
    )

    expect_true(
        result$preserved_disclosure_available
    )

    expect_false(result$identity_assessed)

    expect_false(result$attribute_assessed)

    expect_false(result$performed)
})