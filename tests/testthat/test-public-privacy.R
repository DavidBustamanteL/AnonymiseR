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