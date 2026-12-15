######################################### AnonymiseR #########################################
##############################################################################################

# Interactive execution, experimentation and manual validation

rm(list = ls())
gc()

# English Format and Avoiding scientific notation
Sys.setlocale("LC_TIME", "English")
options(scipen = 999)

# Packages
library(tidyverse)
library(magrittr)
library(estimatr)
library(devtools)
library(testthat)

# Installing test pack if required
if (!requireNamespace("AnonymiseR", quietly = TRUE)) {
    install.packages(
        "G:/My Drive/5. CURSOS ONLINE/R Practice FULL/AnonymiseR",
        repos = NULL,
        type = "source"
    )
}

library(AnonymiseR)


#### 1. Generate Example Data ####

set.seed(123)

n = 1000

example_data = data.frame(
    id = seq_len(n),

    age = sample(18:80, n, replace = TRUE),

    income = round(rlnorm(
        n,
        meanlog = 10.5,
        sdlog = 0.6
    ), 2),

    height = rnorm(n, mean = 170, sd = 10),

    children = rpois(n, lambda = 1.8),

    gender = factor(sample(
        c("Female", "Male"),
        n,
        replace = TRUE,
        prob = c(0.52, 0.48)
    )),

    education = ordered(
        sample(
            c("Primary", "Secondary", "Bachelor", "Master", "PhD"),
            n,
            replace = TRUE,
            prob = c(0.10, 0.40, 0.30, 0.15, 0.05)
        ),
        levels = c(
            "Primary",
            "Secondary",
            "Bachelor",
            "Master",
            "PhD"
        )
    ),

    employed = sample(
        c(TRUE, FALSE),
        n,
        replace = TRUE,
        prob = c(0.75, 0.25)
    ),

    country = factor(sample(
        c("Germany", "France", "Spain"),
        n,
        replace = TRUE
    )),

    year = sample(2020:2026, n, replace = TRUE)
)


###### 1.1. Introduce Missing Values ####

example_data$income[
    sample(seq_len(n), 100)
] = NA

example_data$education[
    sample(seq_len(n), 50)
] = NA


###### 1.2. Inspect Example Data ####

head(example_data)

str(example_data)

summary(example_data)

colSums(is.na(example_data))


#### 2. Condition Handling ####

devtools::load_all()


###### 2.1. Condition Formatting ####

.anon_format_condition(
    message = "Test condition.",
    code = "ANON-G001"
)


###### 2.2. Error Handling ####

tryCatch(

    .anon_error(
        message = "Input data must be a data frame.",
        code = "ANON-S301"
    ),

    anonymiser_error = function(e) {

        print(e$message)

        print(e$code)

    }

)


###### 2.3. Warning Handling ####

.anon_warning(
    message = "Potential direct identifier detected.",
    code = "ANON-P101",
    details = list(
        variable = "email"
    )
)


###### 2.4. Informational Messages ####

.anon_message(
    message = "Synthetic data generation completed.",
    code = "ANON-G003"
)


###### 2.5. Automated Tests ####

devtools::test(filter = "conditions")


#### 3. Input Validation ####

devtools::load_all()


###### 3.1. Dataset Validation ####

.anon_validate_data(
    example_data
)


###### 3.2. Column Validation ####

.anon_validate_columns(
    example_data
)


###### 3.3. Sample Size Validation ####

# Default sample size

.anon_validate_n(
    n = NULL,
    data = example_data
)


# Smaller synthetic sample

.anon_validate_n(
    n = 250,
    data = example_data
)


# Larger synthetic sample

.anon_validate_n(
    n = 5000,
    data = example_data
)


###### 3.4. Random Seed Validation ####

.anon_validate_seed(123)

.anon_validate_seed(NULL)


###### 3.5. Argument Choice Validation ####

.anon_validate_choice(
    value = "auto",
    choices = c(
        "auto",
        "independent",
        "conditional",
        "copula"
    ),
    argument = "method"
)


###### 3.6. Logical Argument Validation ####

.anon_validate_logical(
    value = TRUE,
    argument = "preserve_missing"
)


###### 3.7. Numerical Argument Validation ####

.anon_validate_numeric(
    value = 0.5,
    argument = "alpha",
    minimum = 0
)


###### 3.8. Probability Validation ####

.anon_validate_probability(
    value = 0.95,
    argument = "probability"
)


###### 3.9. Numerical Boundary Validation ####

.anon_validate_bounds(
    lower = 18,
    upper = 80,
    argument = "age"
)


###### 3.10. Combined Input Validation ####

validated_inputs = .anon_validate_inputs(
    data = example_data,
    n = 250,
    seed = 123
)

validated_inputs

str(validated_inputs)


###### 3.11. Invalid Input Examples ####

# Invalid sample size

tryCatch(

    .anon_validate_n(
        n = -100,
        data = example_data
    ),

    anonymiser_error = function(e) {

        print(e$message)

        print(e$code)

        print(e$details)

    }

)


# Duplicated column names

invalid_data = example_data

names(invalid_data)[2] = "id"

tryCatch(

    .anon_validate_data(invalid_data),

    anonymiser_error = function(e) {

        print(e$message)

        print(e$code)

        print(e$details)

    }

)


###### 3.12. Automated Tests ####

devtools::test(filter = "validation")


#### 4. Variable Selection ####

devtools::load_all()


###### 4.1. Default Anonymisation ####

selection_all = .anon_resolve_selection(
    data = example_data
)

selection_all$selection

selection_all$summary


###### 4.2. Selective Anonymisation ####

selection_partial = .anon_resolve_selection(
    data = example_data,

    variables = c(
        "age",
        "income",
        "height"
    )
)

selection_partial$selection

selection_partial$summary

selection_partial$warnings


###### 4.3. Explicit Variable Preservation ####

selection_preserve = .anon_resolve_selection(
    data = example_data,

    preserve = c(
        "country",
        "year"
    )
)

selection_preserve$selection

selection_preserve$summary


###### 4.4. Variable Exclusion ####

selection_exclude = .anon_resolve_selection(
    data = example_data,

    exclude = "id"
)

selection_exclude$selection

selection_exclude$output


###### 4.5. Variable Transformation ####

selection_transform = .anon_resolve_selection(
    data = example_data,

    transform = list(
        id = "synthetic_id",

        age = list(
            method = "generalise",
            width = 5
        )
    )
)

selection_transform$selection

selection_transform$transforms


###### 4.6. Variable-Specific Statistical Methods ####

selection_methods = .anon_resolve_selection(
    data = example_data,

    methods = list(

        income = "lognormal",

        height = "normal",

        children = "poisson",

        gender = list(
            method = "dirichlet",
            alpha = 1
        ),

        employed = "beta_bernoulli",

        education = "ordinal"
    )
)

selection_methods$selection

selection_methods$methods


###### 4.7. Complete Variable Selection ####

selection_complete = .anon_resolve_selection(
    data = example_data,

    variables = c(
        "age",
        "income",
        "height",
        "children",
        "gender",
        "education",
        "employed"
    ),

    preserve = c(
        "country",
        "year"
    ),

    transform = list(
        id = "synthetic_id"
    ),

    methods = list(
        income = "lognormal",
        height = "normal",
        children = "poisson",
        gender = "dirichlet"
    )
)

selection_complete$selection

selection_complete$summary

selection_complete$warnings


###### 4.8. Conflicting Variable Selections ####

tryCatch(

    .anon_resolve_selection(
        data = example_data,

        variables = c(
            "income",
            "age"
        ),

        preserve = "income"
    ),

    anonymiser_error = function(e) {

        print(e$message)

        print(e$code)

        print(e$details)

    }

)


###### 4.9. Unknown Variable Selection ####

tryCatch(

    .anon_resolve_selection(
        data = example_data,

        variables = "unknown_variable"
    ),

    anonymiser_error = function(e) {

        print(e$message)

        print(e$code)

        print(e$details)

    }

)


###### 4.10. No Anonymisation ####

selection_none = .anon_resolve_selection(
    data = example_data,

    preserve = names(example_data)
)

selection_none$selection

selection_none$warnings


###### 4.11. Suppressed Warning Emission ####

selection_silent = .anon_resolve_selection(
    data = example_data,

    variables = "income",

    warn = FALSE
)

selection_silent$warnings


###### 4.12. Automated Tests ####

devtools::test(filter = "selection")


#### 5. Variable-Type Detection ####

devtools::load_all()


###### 5.1. Supported Statistical Types ####

.anon_supported_types()

.anon_supported_types(
    include_unknown = TRUE
)


###### 5.2. Individual Variable Characteristics ####

.anon_variable_characteristics(
    example_data$income
)

.anon_variable_characteristics(
    example_data$children
)

.anon_variable_characteristics(
    example_data$education
)


###### 5.3. Individual Variable-Type Detection ####

.anon_detect_type(
    x = example_data$income,
    variable = "income"
)

.anon_detect_type(
    x = example_data$age,
    variable = "age"
)

.anon_detect_type(
    x = example_data$children,
    variable = "children"
)

.anon_detect_type(
    x = example_data$education,
    variable = "education"
)


###### 5.4. Potential Identifier Detection ####

.anon_detect_identifier(
    x = example_data$id,
    variable = "id"
)

.anon_detect_identifier(
    x = example_data$income,
    variable = "income"
)


###### 5.5. Automatic Dataset Classification ####

detected_types = .anon_detect_types(
    data = example_data
)

detected_types$types

detected_types$counts

detected_types$summary


###### 5.6. Simplified Classification Table ####

detected_types$types %>%
    select(
        variable,
        type,
        source,
        storage_class,
        ambiguous,
        potential_identifier,
        reason
    )


###### 5.7. Missingness and Variable Characteristics ####

detected_types$types %>%
    select(
        variable,
        n,
        n_missing,
        missing_rate,
        n_distinct,
        unique_rate,
        constant,
        all_missing,
        high_cardinality
    )


###### 5.8. Numerical Characteristics ####

detected_types$types %>%
    select(
        variable,
        type,
        integer_valued,
        non_negative,
        bounded_01,
        zero_rate,
        zero_inflated_candidate
    )


###### 5.9. Manual Statistical Type Overrides ####

manual_types = .anon_detect_types(
    data = example_data,

    types = list(
        age = "continuous",
        children = "count",
        education = "ordinal",
        id = "identifier"
    )
)

manual_types$types

manual_types$summary


###### 5.10. Ambiguous Variable Classifications ####

detected_types$types %>%
    filter(ambiguous) %>%
    select(
        variable,
        type,
        reason
    )


###### 5.11. Potential Identifiers ####

detected_types$types %>%
    filter(potential_identifier) %>%
    select(
        variable,
        type,
        unique_rate,
        reason
    )


###### 5.12. Invalid Statistical Type Override ####

tryCatch(

    .anon_detect_types(
        data = example_data,

        types = list(
            income = "invalid_type"
        )
    ),

    anonymiser_error = function(e) {

        print(e$message)

        print(e$code)

        print(e$details)

    }

)


###### 5.13. Incompatible Statistical Type Override ####

tryCatch(

    .anon_detect_types(
        data = example_data,

        types = list(
            country = "continuous"
        )
    ),

    anonymiser_error = function(e) {

        print(e$message)

        print(e$code)

        print(e$details)

    }

)


###### 5.14. Automated Tests ####

devtools::test(filter = "types")


#### 6. Statistical Profiling ####

#### 7. Privacy Warnings ####

devtools::load_all()


###### 7.1. Warning Severity Levels ####

.anon_warning_levels()

.anon_warning_ranks()


###### 7.2. Privacy Warning Registry ####

.anon_warning_registry()

.anon_warning_definition(
    "ANON-P101"
)


###### 7.3. Construct Individual Warnings ####

warning_medium = .anon_create_warning(

    code = "ANON-P103",

    variables = c(
        "age",
        "country"
    ),

    recommendation = paste0(
        "Review implicitly preserved variables ",
        "before external sharing."
    )
)

warning_high = .anon_create_warning(

    code = "ANON-P105",

    variables = "id",

    recommendation = paste0(
        "Exclude or replace the identifier."
    )
)

warning_critical = .anon_create_warning(

    code = "ANON-P101",

    variables = "email",

    recommendation = paste0(
        "Remove the direct identifier."
    )
)

warning_medium

warning_high

warning_critical


###### 7.4. Collect Privacy Warnings ####

privacy_warnings = .anon_collect_warnings(

    warning_medium,

    warning_high,

    warning_critical
)

privacy_warnings


###### 7.5. Sort Privacy Warnings ####

sorted_warnings = .anon_sort_warnings(
    privacy_warnings
)

.anon_warning_table(
    sorted_warnings
)


###### 7.6. Filter Privacy Warnings ####

# High and critical severity

.anon_filter_warnings(

    warnings = privacy_warnings,

    severity = c(
        "HIGH",
        "CRITICAL"
    )
)


# Blocking warnings

.anon_filter_warnings(

    warnings = privacy_warnings,

    blocking = TRUE
)


# Warnings concerning a specific variable

.anon_filter_warnings(

    warnings = privacy_warnings,

    variables = "id"
)


###### 7.7. Warning Summary ####

.anon_warning_summary(
    privacy_warnings
)

.anon_max_severity(
    privacy_warnings
)

.anon_has_blocking_warnings(
    privacy_warnings
)


###### 7.8. Preliminary Export Status ####

.anon_export_status(
    privacy_warnings
)


# Empty warning collection

.anon_export_status(
    list()
)


# Medium warning

.anon_export_status(
    list(warning_medium)
)


# High warning

.anon_export_status(
    list(warning_high)
)


# Critical warning

.anon_export_status(
    list(warning_critical)
)


###### 7.9. Generate Privacy Assessment Data ####

privacy_example_data = example_data

privacy_example_data$email = paste0(

    "person",

    seq_len(
        nrow(privacy_example_data)
    ),

    "@example.invalid"
)

privacy_example_data$comments = paste(

    "This is an artificial example of free-text information.",

    seq_len(
        nrow(privacy_example_data)
    )
)

privacy_example_data$constant = 10

privacy_example_data$unknown = NA_real_


###### 7.10. Detect Privacy Assessment Variable Types ####

privacy_types = .anon_detect_types(
    privacy_example_data
)

privacy_types$types %>%

    select(

        variable,

        type,

        ambiguous,

        potential_identifier
    )


###### 7.11. Privacy Assessment with Preserved Identifiers ####

privacy_selection = .anon_resolve_selection(

    data = privacy_example_data,

    preserve = c(

        "id",

        "email",

        "comments",

        "country",

        "year"
    ),

    warn = FALSE
)

privacy_assessment = .anon_assess_preliminary_privacy(

    selection = privacy_selection,

    types = privacy_types,

    warn = FALSE
)

privacy_assessment$table

privacy_assessment$summary

privacy_assessment$export_status


###### 7.12. Inspect Critical Privacy Warnings ####

.anon_filter_warnings(

    warnings = privacy_assessment$warnings,

    severity = "CRITICAL"
)


###### 7.13. Inspect Blocking Privacy Warnings ####

.anon_filter_warnings(

    warnings = privacy_assessment$warnings,

    blocking = TRUE
)


###### 7.14. Explicit Privacy Warning Emission ####

.anon_emit_warnings(

    warnings = privacy_assessment$warnings,

    emit = TRUE
)


###### 7.15. Revised Variable Selection ####

privacy_selection_revised = .anon_resolve_selection(

    data = privacy_example_data,

    preserve = c(

        "country",

        "year"
    ),

    exclude = c(

        "email",

        "comments",

        "unknown"
    ),

    transform = list(

        id = "synthetic_id"
    ),

    warn = FALSE
)

privacy_assessment_revised =
    .anon_assess_preliminary_privacy(

        selection = privacy_selection_revised,

        types = privacy_types,

        warn = FALSE
    )

privacy_assessment_revised$table

privacy_assessment_revised$summary

privacy_assessment_revised$export_status


###### 7.16. Compare Privacy Assessment Results ####

data.frame(

    Assessment = c(

        "Original",

        "Revised"
    ),

    Total = c(

        privacy_assessment$summary$total,

        privacy_assessment_revised$summary$total
    ),

    Critical = c(

        privacy_assessment$summary$critical,

        privacy_assessment_revised$summary$critical
    ),

    High = c(

        privacy_assessment$summary$high,

        privacy_assessment_revised$summary$high
    ),

    Medium = c(

        privacy_assessment$summary$medium,

        privacy_assessment_revised$summary$medium
    ),

    Low = c(

        privacy_assessment$summary$low,

        privacy_assessment_revised$summary$low
    ),

    Blocking = c(

        privacy_assessment$summary$blocking,

        privacy_assessment_revised$summary$blocking
    ),

    Export_Status = c(

        privacy_assessment$export_status,

        privacy_assessment_revised$export_status
    )
)


###### 7.17. Automated Tests ####

devtools::test(filter = "warnings")


#### 8. Synthetic Data Generation ####

devtools::load_all()


###### 8.1. Public Anonymisation Interface ####

result = anonymise(

    data = example_data,

    n = 250,

    seed = 123,

    warn = FALSE
)

class(result)

names(result)


###### 8.2. Anonymisation Specification ####

result$specification


###### 8.3. Variable Selection ####

result$selection$selection

result$selection$summary


###### 8.4. Statistical Variable Types ####

result$types$types %>%

    select(

        variable,

        type,

        source,

        ambiguous,

        potential_identifier
    )


###### 8.5. Generation Status ####

result$generation

result$data


###### 8.6. Statistical Utility Status ####

result$utility


###### 8.7. Preliminary Privacy Assessment ####

result$privacy$table

result$privacy$summary

result$privacy$export_status


###### 8.8. Processing Metadata ####

result$metadata

result$version


###### 8.9. Selective Anonymisation ####

result_partial = anonymise(

    data = example_data,

    n = 250,

    variables = c(

        "age",

        "income",

        "height"
    ),

    exclude = "id",

    seed = 123,

    warn = FALSE
)

result_partial$selection$selection

result_partial$privacy$table


###### 8.10. Explicit Variable Preservation ####

result_preserve = anonymise(

    data = example_data,

    n = 250,

    preserve = c(

        "country",

        "year"
    ),

    exclude = "id",

    seed = 123,

    warn = FALSE
)

result_preserve$selection$selection

result_preserve$metadata


###### 8.11. Manual Statistical Type Overrides ####

result_types = anonymise(

    data = example_data,

    n = 250,

    types = list(

        age = "continuous",

        children = "count",

        education = "ordinal"
    ),

    seed = 123,

    warn = FALSE
)

result_types$types$types %>%

    select(

        variable,

        type,

        source
    )


###### 8.12. Variable-Specific Statistical Methods ####

result_methods = anonymise(

    data = example_data,

    n = 250,

    methods = list(

        income = "lognormal",

        height = "normal",

        children = "poisson",

        gender = list(

            method = "dirichlet",

            alpha = 1
        ),

        employed = "beta_bernoulli"
    ),

    seed = 123,

    warn = FALSE
)

result_methods$selection$selection

result_methods$specification$methods


###### 8.13. Complete Anonymisation Specification ####

result_complete = anonymise(

    data = example_data,

    n = 250,

    preserve = c(

        "country",

        "year"
    ),

    transform = list(

        id = "synthetic_id"
    ),

    types = list(

        age = "discrete",

        children = "count",

        education = "ordinal"
    ),

    methods = list(

        income = "lognormal",

        height = "normal",

        children = "poisson",

        gender = "dirichlet"
    ),

    method = "conditional",

    structure = "cross_sectional",

    missing = "preserve",

    privacy = "standard",

    seed = 123,

    warn = FALSE
)

result_complete$specification

result_complete$selection$selection

result_complete$types$types

result_complete$privacy$table

result_complete$metadata


###### 8.14. Unsupported Differential Privacy ####

tryCatch(

    anonymise(

        data = example_data,

        privacy = "differential",

        epsilon = 1,

        delta = 0.00001
    ),

    anonymiser_error = function(e) {

        print(e$message)

        print(e$code)

        print(e$details)

    }

)


###### 8.15. Unsupported Panel Structure ####

tryCatch(

    anonymise(

        data = example_data,

        structure = "panel"
    ),

    anonymiser_error = function(e) {

        print(e$message)

        print(e$code)

        print(e$details)

    }

)


###### 8.16. Verify Result Integrity ####

.anon_validate_anonymiser(

    result_complete
)

.anon_validate_planned_result(

    result_complete
)

is.null(

    result_complete$data
)

result_complete$generation$performed

result_complete$metadata$export_eligible


###### 8.17. Automated Tests ####

devtools::test(filter = "anonymise")


###### 8.18. Print Anonymisation Result ####

result


# Explicit printing

print(result)


###### 8.19. Complete Anonymisation Result ####

print(
    result_complete
)


###### 8.20. Structured Summary ####

result_summary = summary(
    result_complete
)

class(result_summary)

names(result_summary)

result_summary


###### 8.21. Compact Summary ####

print(

    result_summary,

    details = FALSE
)


###### 8.22. Limited Privacy Diagnostic Output ####

print(

    result_summary,

    max_warnings = 2L
)


###### 8.23. Complete Privacy Diagnostic Output ####

print(

    result_summary,

    max_warnings = Inf
)


###### 8.24. Programmatic Summary Access ####

result_summary$overview

result_summary$dimensions

result_summary$selection

result_summary$types

result_summary$configuration

result_summary$generation

result_summary$utility

result_summary$privacy

result_summary$warnings


###### 8.25. Print Individual Privacy Warning ####

warning_example = .anon_create_warning(

    code = "ANON-P105",

    variables = "id",

    recommendation = paste0(
        "Exclude or replace the identifier."
    )
)

print(
    warning_example
)


###### 8.26. Print Privacy Assessment ####

print(
    privacy_assessment
)

print(
    privacy_assessment_revised
)


###### 8.27. Compare Print and Summary Methods ####

print(
    result_complete
)

summary(
    result_complete
)


###### 8.28. Validate Summary Object ####

.anon_validate_summary(
    result_summary
)


###### 8.29. Automated Print Tests ####

devtools::test(filter = "print")


###### 8.30. Automated Summary Tests ####

devtools::test(filter = "summary")


#### 9. Statistical Utility ####

#### 10. Privacy Assessment ####

#### 11. Package Testing ####

devtools::load_all()
devtools::test()
devtools::document()
devtools::check()
devtools::install()