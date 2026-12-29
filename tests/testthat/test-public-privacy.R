#### 1. Public Privacy Configuration ####

###### 1.1. Default Privacy Configuration ####

test_that("Public privacy assessment is enabled by default", {

    configuration = .anon_validate_public_privacy()

    expect_true(

        configuration$requested

    )

    expect_null(

        configuration$quasi_identifiers

    )

    expect_null(

        configuration$sensitive

    )

    expect_true(

        is.list(configuration$record_config)

    )

    expect_true(

        is.list(configuration$identity_config)

    )

    expect_true(

        is.list(configuration$config)

    )

})


###### 1.2. Configurable Disclosure Thresholds ####

test_that("Public privacy assessment supports custom thresholds", {

    configuration = .anon_validate_public_privacy(

        quasi_identifiers = "gender",

        sensitive = "income",

        record_config = list(

            dcr_threshold = 0.10

        ),

        identity_config = list(

            k = 10,

            l = 3,

            t = 0.15

        ),

        config = list(

            min_assessment_coverage = 0.80

        )

    )

    expect_identical(

        configuration$quasi_identifiers,

        "gender"

    )

    expect_identical(

        configuration$sensitive,

        "income"

    )

    expect_equal(

        configuration$record_config$dcr_threshold,

        0.10

    )

    expect_equal(

        configuration$identity_config$k,

        10

    )

    expect_equal(

        configuration$identity_config$l,

        3

    )

    expect_equal(

        configuration$identity_config$t,

        0.15

    )

    expect_equal(

        configuration$config$min_assessment_coverage,

        0.80

    )

})


###### 1.3. Invalid Privacy Configuration ####

test_that("Invalid public privacy configurations are rejected", {

    expect_error(

        .anon_validate_public_privacy(

            assess_privacy = "yes"

        )

    )

    expect_error(

        .anon_validate_public_privacy(

            quasi_identifiers = c("gender", "gender")

        )

    )

    expect_error(

        .anon_validate_public_privacy(

            sensitive = NA_character_

        )

    )

    expect_error(

        .anon_validate_public_privacy(

            quasi_identifiers = "income",

            sensitive = "income"

        )

    )

    expect_error(

        .anon_validate_public_privacy(

            identity_config = list(unknown = 1)

        )

    )

})


#### 2. Privacy Assessment Scope ####

###### 2.1. Eligible Privacy Roles ####

test_that("Privacy assessment roles correspond to requested output", {

    configuration = .anon_validate_public_privacy(

        quasi_identifiers = "gender",

        sensitive = "income"

    )

    selection = list(

        output = c("gender", "income", "children"),

        anonymise = c("income", "children"),

        preserve = "gender",

        exclude = "id",

        transform = character(0)

    )

    configuration =

        .anon_validate_public_privacy_selection(

            configuration = configuration,

            selection = selection

        )

    expect_identical(

        configuration$variables,

        selection$output

    )

})


###### 2.2. Ineligible Privacy Roles ####

test_that("Excluded variables cannot be assigned output privacy roles", {

    configuration = .anon_validate_public_privacy(

        quasi_identifiers = "id"

    )

    selection = list(

        output = c("gender", "income"),

        exclude = "id"

    )

    expect_error(

        .anon_validate_public_privacy_selection(

            configuration = configuration,

            selection = selection

        ),

        class = "anonymiser_error"

    )

})


###### 2.3. Actual Preserved Variable Scope ####

test_that("Privacy scope identifies actual preserved variables", {

    data = data.frame(

        gender = rep(c("A", "B"), 50),

        income = seq_len(100),

        children = rep(0:4, 20)

    )

    selection = list(

        output = names(data),

        anonymise = "income",

        preserve = "gender",

        transform = "children",

        exclude = character(0)

    )

    configuration = .anon_validate_public_privacy_selection(

        configuration = .anon_validate_public_privacy(

            quasi_identifiers = "gender",

            sensitive = "income"

        ),

        selection = selection

    )

    scope = .anon_resolve_public_privacy_scope(

        original = data,

        synthetic = data,

        selection = selection,

        configuration = configuration

    )

    expect_identical(

        scope$preserved,

        "gender"

    )

    expect_identical(

        scope$transformed,

        "children"

    )

    expect_equal(

        scope$variable_coverage,

        1

    )

    expect_true(

        scope$roles_complete

    )

    expect_true(

        scope$output_scope_complete

    )

})


###### 2.4. Partial Output Privacy Scope ####

test_that("Privacy scope records omitted variables and roles", {

    original = data.frame(

        gender = rep(c("A", "B"), 50),

        income = seq_len(100)

    )

    synthetic = original["income"]

    selection = list(

        output = names(original),

        anonymise = names(original),

        preserve = character(0),

        exclude = character(0),

        transform = character(0)

    )

    configuration = .anon_validate_public_privacy_selection(

        configuration = .anon_validate_public_privacy(

            quasi_identifiers = "gender",

            sensitive = "income"

        ),

        selection = selection

    )

    scope = .anon_resolve_public_privacy_scope(

        original = original,

        synthetic = synthetic,

        selection = selection,

        configuration = configuration

    )

    expect_identical(

        scope$omitted,

        "gender"

    )

    expect_identical(

        scope$quasi_identifiers_omitted,

        "gender"

    )

    expect_equal(

        scope$variable_coverage,

        0.5

    )

    expect_false(

        scope$roles_complete

    )

    expect_false(

        scope$output_scope_complete

    )

})


#### 3. Public Privacy Assessment Completion ####

###### 3.1. Complete Assessment Metadata ####

test_that("Complete integrated privacy coverage is recorded correctly", {

    scope = list(

        roles_complete = TRUE,

        output_scope_complete = TRUE,

        variable_coverage = 1,

        omitted = character(0)

    )

    privacy = .anon_complete_public_privacy_assessment(

        privacy = list(),

        assessment = list(

            status = "assessed"

        ),

        scope = scope

    )

    expect_identical(

        privacy$status,

        "assessed"

    )

    expect_true(

        privacy$performed

    )

    expect_true(

        privacy$assessment_complete

    )

    expect_false(

        privacy$release_authorised

    )

})


###### 3.2. Incomplete Assessment Roles ####

test_that("Incomplete privacy roles prevent completed assessment status", {

    scope = list(

        roles_complete = FALSE,

        output_scope_complete = TRUE,

        variable_coverage = 1,

        omitted = character(0)

    )

    privacy = .anon_complete_public_privacy_assessment(

        privacy = list(),

        assessment = list(

            status = "assessed"

        ),

        scope = scope

    )

    expect_true(

        privacy$performed

    )

    expect_false(

        privacy$assessment_complete

    )

    expect_identical(

        privacy$status,

        "partially_assessed"

    )

    expect_false(

        privacy$release_authorised

    )

})


###### 3.3. Incomplete Output Coverage ####

test_that("Incomplete output scope prevents completed privacy assessment", {

    scope = list(

        roles_complete = TRUE,

        output_scope_complete = FALSE,

        variable_coverage = 0.8,

        omitted = "id"

    )

    privacy = .anon_complete_public_privacy_assessment(

        privacy = list(),

        assessment = list(

            status = "assessed"

        ),

        scope = scope

    )

    expect_identical(

        privacy$status,

        "partially_assessed"

    )

    expect_false(

        privacy$assessment_complete

    )

    expect_identical(

        privacy$diagnostics$omitted_variables,

        "id"

    )

    expect_false(

        privacy$release_authorised

    )

})


###### 3.4. Incomplete Integrated Engine Assessment ####

test_that("Incomplete engine assessment cannot be reported as complete", {

    scope = list(

        roles_complete = TRUE,

        output_scope_complete = TRUE,

        variable_coverage = 1,

        omitted = character(0)

    )

    privacy = .anon_complete_public_privacy_assessment(

        privacy = list(),

        assessment = list(

            status = "partially_assessed"

        ),

        scope = scope

    )

    expect_true(

        privacy$performed

    )

    expect_false(

        privacy$assessment_complete

    )

    expect_identical(

        privacy$status,

        "partially_assessed"

    )

})


#### 4. Public Utility Classification ####

###### 4.1. Existing Statistical Utility Integration ####

test_that("Public trade-off reuses existing statistical utility", {

    utility = list(

        requested = TRUE,

        performed = TRUE,

        assessment_complete = TRUE,

        status = "assessed",

        overall = list(

            score = 95,

            status = "complete",

            weight_coverage = 1

        )

    )

    input = .anon_public_tradeoff_utility_input(

        utility

    )

    expect_s3_class(

        input,

        "anonymiser_statistical_utility"

    )

    expect_equal(

        input$overall$score,

        95

    )

    expect_identical(

        input$overall$status,

        "complete"

    )

})


###### 4.2. Partial Utility Classification ####

test_that("Incomplete utility scores cannot satisfy the utility threshold", {

    utility = list(

        requested = TRUE,

        performed = TRUE,

        assessment_complete = FALSE,

        status = "partially_assessed",

        overall = list(

            score = 100,

            status = "partial",

            weight_coverage = 0.75

        )

    )

    configuration = .anon_validate_public_privacy()

    summary = .anon_public_tradeoff_utility_summary(

        utility = utility,

        configuration = configuration

    )

    expect_identical(

        summary$status,

        "partial"

    )

    expect_equal(

        summary$score,

        100

    )

    expect_true(

        is.na(summary$threshold_satisfied)

    )

    expect_false(

        summary$assessment_complete

    )

})


###### 4.3. Complete Utility Threshold Assessment ####

test_that("Complete utility scores are evaluated against their threshold", {

    utility = list(

        requested = TRUE,

        performed = TRUE,

        assessment_complete = TRUE,

        status = "assessed",

        overall = list(

            score = 90,

            status = "complete",

            weight_coverage = 1

        )

    )

    configuration = .anon_validate_public_privacy(

        config = list(

            min_utility_score = 80

        )

    )

    summary = .anon_public_tradeoff_utility_summary(

        utility = utility,

        configuration = configuration

    )

    expect_identical(

        summary$status,

        "assessed"

    )

    expect_true(

        summary$threshold_satisfied

    )

    expect_equal(

        summary$threshold,

        80

    )

})


#### 5. Public Privacy Risk Classification ####

###### 5.1. Incomplete Favourable Privacy Diagnostics ####

test_that("Incomplete assessment cannot imply favourable privacy classification", {

    privacy = list(

        assessment_complete = FALSE,

        integrated = list(

            risk_level = "no_threshold_exceedance"

        )

    )

    expect_identical(

        .anon_public_tradeoff_risk_level(privacy),

        "undetermined"

    )

})


###### 5.2. Identified Privacy Risks ####

test_that("Incomplete assessment retains identified privacy risks", {

    for (risk in c("critical", "high", "moderate")) {

        privacy = list(

            assessment_complete = FALSE,

            integrated = list(

                risk_level = risk

            )

        )

        expect_identical(

            .anon_public_tradeoff_risk_level(privacy),

            risk

        )

    }

})


#### 6. Public Release Recommendation Policy ####

###### 6.1. Privacy Risk Precedence ####

test_that("Perfect utility cannot compensate for high privacy risk", {

    for (risk in c("critical", "high")) {

        privacy = list(

            assessment_complete = TRUE,

            export_status = "NOT_ASSESSED",

            integrated = list(

                summary = list()

            )

        )

        assessment = list(

            risk_level = risk,

            preliminary_blocking = FALSE,

            utility = list(

                score = 100,

                assessment_requested = TRUE,

                assessment_complete = TRUE,

                threshold_satisfied = TRUE

            )

        )

        release =

            .anon_resolve_public_release_recommendation(

                privacy = privacy,

                assessment = assessment

            )

        expect_identical(

            release$status,

            "do_not_release"

        )

        expect_true(

            release$blocking

        )

        expect_false(

            release$release_authorised

        )

        expect_false(

            release$utility_can_override_release

        )

    }

})


###### 6.2. Incomplete Privacy Assessment ####

test_that("High utility cannot compensate for incomplete privacy assessment", {

    privacy = list(

        assessment_complete = FALSE,

        export_status = "NOT_ASSESSED",

        integrated = list(

            summary = list()

        )

    )

    assessment = list(

        risk_level = "undetermined",

        preliminary_blocking = FALSE,

        utility = list(

            score = 100,

            assessment_requested = TRUE,

            assessment_complete = TRUE,

            threshold_satisfied = TRUE

        )

    )

    release = .anon_resolve_public_release_recommendation(

        privacy = privacy,

        assessment = assessment

    )

    expect_identical(

        release$status,

        "assessment_incomplete"

    )

    expect_true(

        release$assessment_incomplete

    )

    expect_false(

        release$release_authorised

    )

})


###### 6.3. Mandatory Manual Review ####

test_that("Favourable privacy and utility still require manual review", {

    privacy = list(

        assessment_complete = TRUE,

        export_status = "NOT_ASSESSED",

        integrated = list(

            summary = list()

        )

    )

    assessment = list(

        risk_level = "no_threshold_exceedance",

        preliminary_blocking = FALSE,

        utility = list(

            score = 100,

            assessment_requested = TRUE,

            assessment_complete = TRUE,

            threshold_satisfied = TRUE

        )

    )

    release = .anon_resolve_public_release_recommendation(

        privacy = privacy,

        assessment = assessment

    )

    expect_identical(

        release$status,

        "manual_review_required"

    )

    expect_true(

        release$manual_review_required

    )

    expect_false(

        release$release_authorised

    )

    expect_false(

        release$anonymity_guaranteed

    )

    expect_false(

        release$legal_compliance_established

    )

})


###### 6.4. Insufficient Statistical Utility ####

test_that("Insufficient utility requires additional review", {

    privacy = list(

        assessment_complete = TRUE,

        export_status = "NOT_ASSESSED",

        integrated = list(

            summary = list()

        )

    )

    assessment = list(

        risk_level = "no_threshold_exceedance",

        preliminary_blocking = FALSE,

        utility = list(

            score = 50,

            assessment_requested = TRUE,

            assessment_complete = TRUE,

            threshold_satisfied = FALSE

        )

    )

    release = .anon_resolve_public_release_recommendation(

        privacy = privacy,

        assessment = assessment

    )

    expect_identical(

        release$status,

        "review_required"

    )

    expect_false(

        release$release_authorised

    )

})


###### 6.5. Preliminary Privacy Restrictions ####

test_that("Preliminary privacy restrictions remain release blockers", {

    privacy = list(

        assessment_complete = TRUE,

        export_status = "BLOCKED",

        integrated = list(

            summary = list()

        )

    )

    assessment = list(

        risk_level = "no_threshold_exceedance",

        preliminary_blocking = TRUE,

        utility = list(

            score = 100,

            assessment_requested = TRUE,

            assessment_complete = TRUE,

            threshold_satisfied = TRUE

        )

    )

    release = .anon_resolve_public_release_recommendation(

        privacy = privacy,

        assessment = assessment

    )

    expect_identical(

        release$status,

        "do_not_release"

    )

    expect_true(

        release$blocking

    )

    expect_false(

        release$release_authorised

    )

})