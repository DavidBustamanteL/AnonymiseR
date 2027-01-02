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
library(EconR)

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

devtools::load_all()


###### 6.1. Profiling Configuration ####

.anon_profile_quantile_probs()

.anon_profile_config()


###### 6.2. Numerical Observation Handling ####

numeric_example = c(

    1,

    2,

    3,

    NA,

    NaN,

    Inf,

    -Inf
)

.anon_finite_values(
    numeric_example
)

.anon_numeric_observation_counts(
    numeric_example
)


###### 6.3. Statistical Moments ####

.anon_skewness(
    example_data$income
)

.anon_kurtosis(
    example_data$income
)

.anon_coefficient_variation(
    example_data$income
)


###### 6.4. Numerical Quantiles ####

.anon_profile_quantiles(
    example_data$income
)


# Custom quantile probabilities

.anon_profile_quantiles(

    x = example_data$income,

    probs = c(

        0.05,

        0.25,

        0.50,

        0.75,

        0.95
    )
)


###### 6.5. Numerical Support ####

.anon_profile_numeric_support(
    example_data$income
)

.anon_profile_numeric_support(
    example_data$children
)


###### 6.6. Complete Numerical Profile ####

income_profile = .anon_profile_numeric(

    example_data$income
)

income_profile$counts

income_profile$central

income_profile$dispersion

income_profile$shape

income_profile$support

income_profile$distinct

income_profile$quantiles


###### 6.7. Entropy and Concentration ####

uniform_probabilities = c(

    0.25,

    0.25,

    0.25,

    0.25
)

concentrated_probabilities = c(

    0.97,

    0.01,

    0.01,

    0.01
)

data.frame(

    Distribution = c(

        "Uniform",

        "Concentrated"
    ),

    Entropy = c(

        .anon_shannon_entropy(
            uniform_probabilities
        ),

        .anon_shannon_entropy(
            concentrated_probabilities
        )
    ),

    Normalised_Entropy = c(

        .anon_normalised_entropy(
            uniform_probabilities
        ),

        .anon_normalised_entropy(
            concentrated_probabilities
        )
    ),

    HHI = c(

        .anon_hhi(
            uniform_probabilities
        ),

        .anon_hhi(
            concentrated_probabilities
        )
    ),

    Effective_Categories = c(

        .anon_effective_categories(
            uniform_probabilities
        ),

        .anon_effective_categories(
            concentrated_probabilities
        )
    )
)


###### 6.8. Categorical Frequencies ####

.anon_profile_frequencies(
    example_data$country
)

.anon_profile_frequencies(
    example_data$education
)

.anon_profile_frequencies(
    example_data$gender
)


###### 6.9. Categorical Distribution Profile ####

country_profile = .anon_profile_categorical(

    example_data$country
)

country_profile$counts

country_profile$categories

country_profile$frequencies

country_profile$concentration

country_profile$rare


###### 6.10. Continuous Variable Profile ####

height_profile = .anon_profile_continuous(

    example_data$height
)

height_profile


###### 6.11. Discrete Variable Profile ####

age_profile = .anon_profile_discrete(

    example_data$age
)

age_profile$numeric

age_profile$discrete


###### 6.12. Count Variable Profile ####

children_profile = .anon_profile_count(

    example_data$children
)

children_profile$numeric

children_profile$discrete

children_profile$count


###### 6.13. Binary Variable Profile ####

employment_profile = .anon_profile_binary(

    example_data$employed
)

employment_profile$categorical

employment_profile$binary


###### 6.14. Nominal Variable Profile ####

gender_profile = .anon_profile_nominal(

    example_data$gender
)

gender_profile


###### 6.15. Ordinal Variable Profile ####

education_profile = .anon_profile_ordinal(

    example_data$education
)

education_profile$categorical

education_profile$ordinal

education_profile$ordinal$frequencies


###### 6.16. Proportion Variable Profile ####

set.seed(123)

proportion_example = c(

    rep(0, 100),

    stats::rbeta(
        800,
        shape1 = 2,
        shape2 = 5
    ),

    rep(1, 100)
)

proportion_profile = .anon_profile_proportion(

    proportion_example
)

proportion_profile$numeric

proportion_profile$proportion


###### 6.17. Temporal Variable Profiles ####

# Date

date_example = seq(

    as.Date("2020-01-01"),

    by = "day",

    length.out = 100
)

date_profile = .anon_profile_date(

    date_example
)

date_profile


# Datetime

datetime_example = seq(

    as.POSIXct(

        "2020-01-01 12:00:00",

        tz = "UTC"
    ),

    by = "hour",

    length.out = 100
)

datetime_profile = .anon_profile_datetime(

    datetime_example
)

datetime_profile


# Duration

duration_example = as.difftime(

    c(1, 2, 3, 5, 10),

    units = "hours"
)

duration_profile = .anon_profile_duration(

    duration_example
)

duration_profile


###### 6.18. Text Variable Profile ####

text_example = c(

    "This is an illustrative observation.",

    "Another artificial observation.",

    "",

    NA_character_
)

text_profile = .anon_profile_text(

    text_example
)

text_profile


###### 6.19. Identifier Variable Profile ####

identifier_profile = .anon_profile_identifier(

    example_data$id
)

identifier_profile


###### 6.20. Unknown Variable Profile ####

unknown_example = rep(

    NA_real_,

    100
)

unknown_profile = .anon_profile_unknown(

    unknown_example
)

unknown_profile


###### 6.21. Individual Variable Profiling ####

individual_income_profile = .anon_profile_variable(

    x = example_data$income,

    variable = "income"
)

class(
    individual_income_profile
)

individual_income_profile


###### 6.22. Complete Dataset Profiling ####

example_profiles = .anon_profile_data(

    example_data
)

class(
    example_profiles
)

names(
    example_profiles
)

example_profiles$table

example_profiles$summary

example_profiles$configuration

example_profiles$metadata


###### 6.23. Inspect Individual Profiles ####

example_profiles$profiles$income

example_profiles$profiles$children

example_profiles$profiles$education

example_profiles$profiles$id


###### 6.24. Manual Statistical Type Overrides ####

example_profiles_manual = .anon_profile_data(

    data = example_data,

    types = list(

        age = "discrete",

        income = "continuous",

        children = "count",

        education = "ordinal"
    )
)

example_profiles_manual$table


###### 6.25. Existing Statistical Classifications ####

example_classification = .anon_detect_types(

    example_data
)

example_profiles_existing = .anon_profile_data(

    data = example_data,

    classification = example_classification
)

example_profiles_existing$table


###### 6.26. Compare Numerical Profiles ####

numeric_variables = c(

    "age",

    "income",

    "height",

    "children"
)

numeric_profiles = lapply(

    numeric_variables,

    function(variable) {

        profile = .anon_profile_numeric(

            example_data[[variable]]
        )

        data.frame(

            Variable = variable,

            Mean = profile$central$mean,

            Median = profile$central$median,

            SD = profile$dispersion$sd,

            Variance = profile$dispersion$variance,

            IQR = profile$dispersion$iqr,

            Skewness = profile$shape$skewness,

            Kurtosis = profile$shape$excess_kurtosis,

            Missing = profile$counts$n_missing
        )
    }
)

numeric_profiles_table = do.call(

    rbind,

    numeric_profiles
)

numeric_profiles_table


###### 6.27. Compare Categorical Profiles ####

categorical_variables = c(

    "gender",

    "education",

    "employed",

    "country"
)

categorical_profiles = lapply(

    categorical_variables,

    function(variable) {

        profile = .anon_profile_categorical(

            example_data[[variable]]
        )

        data.frame(

            Variable = variable,

            Categories = profile$categories$n_categories,

            Observed_Categories = profile$categories$n_observed,

            Entropy = profile$concentration$entropy,

            Normalised_Entropy =
                profile$concentration$normalised_entropy,

            HHI = profile$concentration$hhi,

            Effective_Categories =
                profile$concentration$effective_categories,

            Rare_Categories = profile$rare$n_categories
        )
    }
)

categorical_profiles_table = do.call(

    rbind,

    categorical_profiles
)

categorical_profiles_table


###### 6.28. Visualise Numerical Quantiles ####

income_profile$quantiles %>%

    ggplot(

        aes(

            x = probability,

            y = value
        )
    ) +

    geom_line() +

    geom_point() +

    labs(

        title = "Empirical Income Quantiles",

        x = "Quantile Probability",

        y = "Income"
    ) +

    theme_minimal()


###### 6.29. Visualise Category Probabilities ####

education_profile$ordinal$frequencies %>%

    mutate(

        category = factor(

            category,

            levels = category
        )
    ) %>%

    ggplot(

        aes(

            x = category,

            y = probability
        )
    ) +

    geom_col() +

    labs(

        title = "Empirical Education Distribution",

        x = "Education",

        y = "Probability"
    ) +

    theme_minimal()


###### 6.30. Verify Local-Only Profiling Status ####

example_profiles$metadata$local_only

example_profiles$metadata$export_eligible

example_profiles$metadata$differential_privacy


###### 6.31. Automated Profiling Tests ####

devtools::test(filter = "profiling")


###### 6.32. Distribution Registry ####

devtools::load_all()

distribution_registry = .anon_distribution_registry()

names(distribution_registry)

length(distribution_registry)


###### 6.33. Distribution Registry Table ####

distribution_registry_table =
    .anon_distribution_registry_table()

distribution_registry_table

distribution_registry_table %>%

    select(

        distribution,

        family,

        support,

        mechanism,

        parameters
    )


###### 6.34. Distribution Families ####

.anon_distribution_families()

.anon_distribution_supports()

.anon_distribution_mechanisms()


###### 6.35. Individual Distribution Definitions ####

.anon_distribution_definition(
    "normal"
)

.anon_distribution_definition(
    "lognormal"
)

.anon_distribution_definition(
    "negative_binomial"
)

.anon_distribution_definition(
    "dirichlet"
)


###### 6.36. Distribution Parameter Specifications ####

.anon_distribution_parameters(
    "normal"
)

.anon_distribution_parameters(
    "gamma"
)

.anon_distribution_parameters(
    "poisson"
)

.anon_distribution_parameters(
    "beta_bernoulli"
)

.anon_distribution_parameters(
    "zero_one_inflated_beta"
)


###### 6.37. Distribution Filtering ####

.anon_supported_distributions(

    type = "continuous"
)

.anon_supported_distributions(

    type = "count"
)

.anon_supported_distributions(

    type = "ordinal"
)

.anon_supported_distributions(

    family = "positive_continuous"
)


###### 6.38. Distribution Availability ####

.anon_distribution_availability()

.anon_distribution_availability(
    "normal"
)

.anon_distribution_availability(
    "dirichlet"
)


###### 6.39. Distribution Diagnostic Configuration ####

distribution_config = .anon_distribution_config()

distribution_config


# Custom diagnostic thresholds

.anon_distribution_config(

    dispersion_tolerance = 0.10,

    zero_excess_tolerance = 0.02,

    minimum_observations = 25
)


###### 6.40. Statistical Profiles for Distribution Screening ####

distribution_profiles = .anon_profile_data(

    data = example_data,

    types = list(

        age = "discrete",

        income = "continuous",

        children = "count",

        education = "ordinal"
    )
)

distribution_profiles$table


###### 6.41. Income Distribution Diagnostic Context ####

income_distribution_context =
    .anon_distribution_context(

        distribution_profiles$profiles$income
    )

income_distribution_context


###### 6.42. Income Distribution Compatibility ####

.anon_distribution_compatibility(

    distribution = "normal",

    profile = distribution_profiles$profiles$income
)

.anon_distribution_compatibility(

    distribution = "lognormal",

    profile = distribution_profiles$profiles$income
)

.anon_distribution_compatibility(

    distribution = "gamma",

    profile = distribution_profiles$profiles$income
)

.anon_distribution_compatibility(

    distribution = "beta",

    profile = distribution_profiles$profiles$income
)

.anon_distribution_compatibility(

    distribution = "poisson",

    profile = distribution_profiles$profiles$income
)


###### 6.43. Complete Income Distribution Diagnostics ####

income_distribution_diagnostics =
    .anon_distribution_diagnostics(

        distribution_profiles$profiles$income
    )

income_distribution_diagnostics$table %>%

    select(

        distribution,

        status,

        candidate,

        requirements
    )

income_distribution_diagnostics$summary


###### 6.44. Income Candidate Distributions ####

income_candidates = .anon_distribution_candidates(

    distribution_profiles$profiles$income
)

income_candidates %>%

    select(

        distribution,

        family,

        status,

        requirements
    )


###### 6.45. Strictly Compatible Income Candidates ####

.anon_distribution_candidates(

    profile = distribution_profiles$profiles$income,

    include_conditional = FALSE
)


###### 6.46. Count Distribution Diagnostics ####

children_distribution_context =
    .anon_distribution_context(

        distribution_profiles$profiles$children
    )

children_distribution_context$dispersion_ratio

children_distribution_context$dispersion

children_distribution_context$zero_excess

children_distribution_context$excess_zero_candidate


children_distribution_diagnostics =
    .anon_distribution_diagnostics(

        distribution_profiles$profiles$children
    )

children_distribution_diagnostics$table %>%

    filter(candidate) %>%

    select(

        distribution,

        status,

        reasons,

        requirements,

        notes
    )


###### 6.47. Simulated Count Dispersion Examples ####

set.seed(123)

count_examples = list(

    poisson = stats::rpois(

        1000,

        lambda = 3
    ),

    negative_binomial = stats::rnbinom(

        1000,

        size = 1.5,

        mu = 3
    ),

    underdispersed = stats::rbinom(

        1000,

        size = 5,

        prob = 0.8
    )
)


count_dispersion_comparison = lapply(

    names(count_examples),

    function(variable) {

        x = count_examples[[variable]]

        profile = .anon_profile_data(

            data.frame(count = x),

            types = list(count = "count")
        )

        context = .anon_distribution_context(

            profile$profiles$count
        )

        data.frame(

            Distribution = variable,

            Mean = mean(x),

            Variance = stats::var(x),

            Dispersion_Ratio = context$dispersion_ratio,

            Dispersion = context$dispersion,

            Zero_Excess = context$zero_excess,

            Excess_Zero_Candidate =
                context$excess_zero_candidate
        )

    }
)

count_dispersion_comparison = do.call(

    rbind,

    count_dispersion_comparison
)

count_dispersion_comparison


###### 6.48. Zero-Inflated Count Example ####

set.seed(123)

zero_heavy_count = ifelse(

    stats::rbinom(

        1000,

        size = 1,

        prob = 0.5
    ) == 1,

    0,

    stats::rpois(

        1000,

        lambda = 5
    )
)

zero_heavy_profile = .anon_profile_data(

    data.frame(

        count = zero_heavy_count
    ),

    types = list(

        count = "count"
    )
)

zero_heavy_context = .anon_distribution_context(

    zero_heavy_profile$profiles$count
)

zero_heavy_context$dispersion

zero_heavy_context$zero_excess

zero_heavy_context$excess_zero_candidate


.anon_distribution_candidates(

    zero_heavy_profile$profiles$count
) %>%

    select(

        distribution,

        status,

        reasons,

        requirements
    )


###### 6.49. Binary Distribution Candidates ####

employment_candidates =
    .anon_distribution_candidates(

        distribution_profiles$profiles$employed
    )

employment_candidates %>%

    select(

        distribution,

        mechanism,

        status,

        requirements
    )


###### 6.50. Nominal Distribution Candidates ####

country_candidates =
    .anon_distribution_candidates(

        distribution_profiles$profiles$country
    )

country_candidates %>%

    select(

        distribution,

        mechanism,

        status,

        requirements
    )


###### 6.51. Ordinal Distribution Candidates ####

education_candidates =
    .anon_distribution_candidates(

        distribution_profiles$profiles$education
    )

education_candidates %>%

    select(

        distribution,

        mechanism,

        status,

        requirements
    )


###### 6.52. Proportion Distribution Candidates ####

set.seed(123)

proportion_examples = data.frame(

    interior = stats::rbeta(

        1000,

        shape1 = 2,

        shape2 = 5
    ),

    zero_inflated = c(

        rep(0, 200),

        stats::rbeta(

            800,

            shape1 = 2,

            shape2 = 5
        )
    ),

    one_inflated = c(

        stats::rbeta(

            800,

            shape1 = 2,

            shape2 = 5
        ),

        rep(1, 200)
    ),

    zero_one_inflated = c(

        rep(0, 100),

        stats::rbeta(

            800,

            shape1 = 2,

            shape2 = 5
        ),

        rep(1, 100)
    )
)

proportion_profiles = .anon_profile_data(

    data = proportion_examples,

    types = list(

        interior = "proportion",

        zero_inflated = "proportion",

        one_inflated = "proportion",

        zero_one_inflated = "proportion"
    )
)

proportion_diagnostics =
    .anon_distribution_diagnostics_data(

        proportion_profiles
    )

proportion_diagnostics$table


###### 6.53. Compare Proportion Distribution Compatibility ####

proportion_models = c(

    "beta",

    "zero_inflated_beta",

    "one_inflated_beta",

    "zero_one_inflated_beta"
)

proportion_comparison = lapply(

    names(proportion_profiles$profiles),

    function(variable) {

        diagnostics = .anon_distribution_diagnostics(

            profile = proportion_profiles$profiles[[variable]],

            distributions = proportion_models
        )

        data.frame(

            Variable = variable,

            Distribution =
                diagnostics$table$distribution,

            Status =
                diagnostics$table$status
        )

    }
)

proportion_comparison = do.call(

    rbind,

    proportion_comparison
)

proportion_comparison


###### 6.54. Visualise Proportion Compatibility ####

proportion_comparison %>%

    mutate(

        Distribution = factor(

            Distribution,

            levels = proportion_models
        )
    ) %>%

    ggplot(

        aes(

            x = Distribution,

            y = Variable,

            fill = Status
        )
    ) +

    geom_tile(

        colour = "white",

        linewidth = 0.5
    ) +

    scale_fill_manual(

        values = c(

            compatible = "#2E7D32",

            conditional = "#E6A23C",

            incompatible = "#C62828",

            insufficient_information = "#9E9E9E"
        )
    ) +

    labs(

        title = "Proportion Distribution Compatibility",

        x = "Distribution",

        y = "Variable"
    ) +

    theme_minimal() +

    theme(

        axis.text.x = element_text(

            angle = 45,

            hjust = 1
        )
    )


###### 6.55. Protected Identifier Candidates ####

.anon_distribution_candidates(

    distribution_profiles$profiles$id
)


###### 6.56. Entirely Missing Variable Candidates ####

missing_profile = .anon_profile_data(

    data.frame(

        unknown = rep(

            NA_real_,

            100
        )
    )
)

.anon_distribution_candidates(

    missing_profile$profiles$unknown
)


###### 6.57. Complete Dataset Distribution Diagnostics ####

example_distribution_assessment =
    .anon_distribution_diagnostics_data(

        distribution_profiles
    )

class(
    example_distribution_assessment
)

example_distribution_assessment$table

example_distribution_assessment$summary

example_distribution_assessment$metadata


###### 6.58. Inspect Individual Dataset Diagnostics ####

example_distribution_assessment$
    diagnostics$income$table

example_distribution_assessment$
    diagnostics$children$table

example_distribution_assessment$
    diagnostics$education$table


###### 6.59. Compare Candidate Counts ####

example_distribution_assessment$table %>%

    select(

        variable,

        type,

        compatible,

        conditional,

        candidates
    )


###### 6.60. Visualise Distribution Candidate Counts ####

example_distribution_assessment$table %>%

    select(

        variable,

        compatible,

        conditional
    ) %>%

    tidyr::pivot_longer(

        cols = c(

            compatible,

            conditional
        ),

        names_to = "Status",

        values_to = "Candidates"
    ) %>%

    ggplot(

        aes(

            x = reorder(

                variable,

                Candidates,

                FUN = sum
            ),

            y = Candidates,

            fill = Status
        )
    ) +

    geom_col() +

    coord_flip() +

    labs(

        title = "Distribution Candidates by Variable",

        x = "Variable",

        y = "Number of Candidate Distributions"
    ) +

    theme_minimal()


###### 6.61. Verify Diagnostic Processing Status ####

example_distribution_assessment$
    metadata$distribution_fitting_performed

example_distribution_assessment$
    metadata$model_selection_performed

example_distribution_assessment$
    metadata$generation_performed

example_distribution_assessment$
    metadata$export_eligible


###### 6.62. Automated Distribution Diagnostic Tests ####

devtools::test(filter = "distributions")


###### 6.63. Missingness Configuration ####

devtools::load_all()

missingness_config = .anon_missingness_config()

missingness_config


###### 6.64. Special Numerical Observations ####

missingness_example = c(
    1,
    2,
    NA,
    NaN,
    Inf,
    -Inf
)

.anon_missingness_indicator(
    missingness_example
)

.anon_missingness_nan(
    missingness_example
)

.anon_missingness_infinite(
    missingness_example
)

.anon_missingness_indicator(
    x = missingness_example,
    infinite_as_missing = TRUE
)


###### 6.65. Missingness Indicator Matrix ####

missingness_matrix = .anon_missingness_matrix(
    example_data
)

dim(missingness_matrix)

head(missingness_matrix)

colSums(missingness_matrix)

colMeans(missingness_matrix)


###### 6.66. Variable-Level Missingness ####

variable_missingness =
    .anon_missingness_variable_profile(
        example_data
    )

variable_missingness


###### 6.67. Observation-Level Missingness ####

observation_missingness =
    .anon_missingness_observation_profile(
        missingness_matrix
    )

observation_missingness

observation_missingness$distribution


###### 6.68. Missingness Pattern Encoding ####

missingness_patterns =
    .anon_missingness_patterns(
        missingness_matrix
    )

head(missingness_patterns)


###### 6.69. Missingness Pattern Frequencies ####

pattern_missingness =
    .anon_missingness_pattern_frequencies(
        missingness_matrix
    )

pattern_missingness$frequencies

pattern_missingness$summary

pattern_missingness$truncated


###### 6.70. Decode Missingness Patterns ####

.anon_decode_missingness_pattern(
    pattern =
        pattern_missingness$frequencies$pattern[1],
    variables = names(example_data)
)


###### 6.71. Joint Missingness Counts ####

joint_missingness_counts =
    .anon_missingness_joint_counts(
        missingness_matrix
    )

joint_missingness_counts


###### 6.72. Joint Missingness Probabilities ####

joint_missingness_probabilities =
    .anon_missingness_joint_probabilities(
        missingness_matrix
    )

round(
    joint_missingness_probabilities,
    4
)


###### 6.73. Conditional Missingness Probabilities ####

conditional_missingness =
    .anon_missingness_conditional_probabilities(
        missingness_matrix
    )

round(
    conditional_missingness,
    4
)


###### 6.74. Missingness Conditional on Observation ####

conditional_observation =
    .anon_missingness_given_observed(
        missingness_matrix
    )

round(
    conditional_observation,
    4
)


###### 6.75. Phi Correlations ####

missingness_correlations =
    .anon_missingness_correlations(
        missingness_matrix
    )

round(
    missingness_correlations,
    4
)


###### 6.76. Independence Reference ####

missingness_independence =
    .anon_missingness_independence(
        missingness_matrix
    )

round(
    missingness_independence,
    4
)


###### 6.77. Excess Joint Missingness ####

excess_joint_missingness =
    .anon_missingness_excess_joint(
        missingness_matrix
    )

round(
    excess_joint_missingness,
    4
)


###### 6.78. Complete Pairwise Missingness ####

pairwise_missingness =
    .anon_missingness_pairwise(
        missingness_matrix
    )

pairwise_missingness$table

pairwise_missingness$table %>%
    filter(!is.na(phi))


###### 6.79. Structural Missingness Relationships ####

structural_missingness =
    .anon_missingness_structural(
        pairwise_missingness
    )

structural_missingness


###### 6.80. Dependent Missingness Example ####

set.seed(123)

dependent_data = example_data

dependent_data$income =
    stats::rlnorm(
        nrow(dependent_data),
        meanlog = 10.5,
        sdlog = 0.6
    )

missing_probability = ifelse(
    dependent_data$employed,
    0.05,
    0.60
)

income_missing = stats::rbinom(
    nrow(dependent_data),
    size = 1,
    prob = missing_probability
) == 1

dependent_data$income[income_missing] = NA


###### 6.81. Conditional Missingness by Employment ####

employment_missingness =
    .anon_missingness_conditional(
        data = dependent_data,
        target = "income",
        predictor = "employed"
    )

employment_missingness$table

employment_missingness$summary

employment_missingness$metadata


###### 6.82. Visualise Conditional Missingness ####

employment_missingness$table %>%
    ggplot(
        aes(
            x = group,
            y = missing_rate
        )
    ) +
    geom_col() +
    scale_y_continuous(
        limits = c(0, 1),
        labels = scales::label_percent()
    ) +
    labs(
        title = "Income Missingness by Employment",
        x = "Employment Status",
        y = "Missingness Probability"
    ) +
    theme_minimal()


###### 6.83. Numerical Conditional Missingness ####

set.seed(123)

age_missingness_data = data.frame(
    age = sample(
        18:80,
        1000,
        replace = TRUE
    ),
    income = stats::rlnorm(
        1000,
        10.5,
        0.6
    )
)

age_probability = stats::plogis(
    -5 + 0.08 * age_missingness_data$age
)

age_missing =
    stats::rbinom(
        nrow(age_missingness_data),
        size = 1,
        prob = age_probability
    ) == 1

age_missingness_data$income[age_missing] = NA

age_conditional_missingness =
    .anon_missingness_conditional(
        data = age_missingness_data,
        target = "income",
        predictor = "age",
        config = .anon_missingness_config(
            numeric_bins = 5
        )
    )

age_conditional_missingness$table


###### 6.84. Visualise Numerical Conditional Missingness ####

age_conditional_missingness$table %>%
    ggplot(
        aes(
            x = group,
            y = missing_rate,
            group = 1
        )
    ) +
    geom_line() +
    geom_point() +
    scale_y_continuous(
        limits = c(0, 1),
        labels = scales::label_percent()
    ) +
    labs(
        title = "Income Missingness across Age Quantiles",
        x = "Age Group",
        y = "Missingness Probability"
    ) +
    theme_minimal()


###### 6.85. Identical Missingness Example ####

identical_missingness_data = data.frame(
    x = c(1, NA, 2, NA),
    y = c(3, NA, 4, NA)
)

identical_missingness_profile =
    .anon_profile_missingness(
        identical_missingness_data
    )

identical_missingness_profile$
    pairwise$correlations

identical_missingness_profile$
    diagnostics$structural


###### 6.86. Negative Missingness Dependence Example ####

negative_missingness_data = data.frame(
    x = c(1, NA, 2, NA),
    y = c(NA, 3, NA, 4)
)

negative_missingness_profile =
    .anon_profile_missingness(
        negative_missingness_data
    )

negative_missingness_profile$
    pairwise$correlations

negative_missingness_profile$
    diagnostics$structural


###### 6.87. Independent Missingness Example ####

set.seed(123)

independent_missingness_data = data.frame(
    x = stats::rnorm(10000),
    y = stats::rnorm(10000)
)

independent_missingness_data$x[
    stats::rbinom(10000, 1, 0.2) == 1
] = NA

independent_missingness_data$y[
    stats::rbinom(10000, 1, 0.3) == 1
] = NA

independent_missingness_profile =
    .anon_profile_missingness(
        independent_missingness_data
    )

independent_missingness_profile$
    pairwise$correlations

independent_missingness_profile$
    pairwise$excess_joint


###### 6.88. Joint Pattern Retention Limits ####

limited_missingness_patterns =
    .anon_missingness_pattern_frequencies(
        matrix = missingness_matrix,
        config = .anon_missingness_config(
            max_patterns = 2
        )
    )

limited_missingness_patterns$frequencies

limited_missingness_patterns$summary

limited_missingness_patterns$truncated


###### 6.89. Complete Dataset Missingness Profile ####

example_missingness_profile =
    .anon_profile_missingness(
        example_data
    )

class(example_missingness_profile)

names(example_missingness_profile)

example_missingness_profile$summary

example_missingness_profile$variables

example_missingness_profile$observations

example_missingness_profile$patterns

example_missingness_profile$diagnostics


###### 6.90. Visualise Variable-Level Missingness ####

example_missingness_profile$variables %>%
    ggplot(
        aes(
            x = reorder(
                variable,
                missing_rate
            ),
            y = missing_rate
        )
    ) +
    geom_col() +
    coord_flip() +
    scale_y_continuous(
        labels = scales::label_percent()
    ) +
    labs(
        title = "Missingness by Variable",
        x = "Variable",
        y = "Missingness Rate"
    ) +
    theme_minimal()


###### 6.91. Visualise Observation-Level Missingness ####

example_missingness_profile$
    observations$distribution %>%
    filter(n_observations > 0) %>%
    ggplot(
        aes(
            x = factor(n_missing),
            y = n_observations
        )
    ) +
    geom_col() +
    labs(
        title = "Missing Cells per Observation",
        x = "Number of Missing Cells",
        y = "Observations"
    ) +
    theme_minimal()


###### 6.92. Visualise Joint Missingness Patterns ####

example_missingness_profile$
    patterns$frequencies %>%
    ggplot(
        aes(
            x = reorder(
                pattern,
                probability
            ),
            y = probability
        )
    ) +
    geom_col() +
    coord_flip() +
    scale_y_continuous(
        labels = scales::label_percent()
    ) +
    labs(
        title = "Joint Missingness Patterns",
        x = "Missingness Pattern",
        y = "Probability"
    ) +
    theme_minimal()


###### 6.93. Visualise Missingness Correlations ####

correlation_table = as.data.frame(
    as.table(
        example_missingness_profile$
            pairwise$correlations
    )
)

names(correlation_table) = c(
    "Variable_1",
    "Variable_2",
    "Phi"
)

correlation_table %>%
    ggplot(
        aes(
            x = Variable_1,
            y = Variable_2,
            fill = Phi
        )
    ) +
    geom_tile(
        colour = "white"
    ) +
    scale_fill_gradient2(
        low = "#C62828",
        mid = "white",
        high = "#1565C0",
        midpoint = 0,
        limits = c(-1, 1),
        na.value = "grey90"
    ) +
    labs(
        title = "Missingness Dependence Matrix",
        x = NULL,
        y = NULL
    ) +
    theme_minimal() +
    theme(
        axis.text.x = element_text(
            angle = 45,
            hjust = 1
        )
    )


###### 6.94. Compare Missingness Profiles ####

dependent_missingness_profile =
    .anon_profile_missingness(
        dependent_data
    )

missingness_comparison = data.frame(
    Dataset = c(
        "Original Example",
        "Employment-Dependent Example"
    ),
    Missing_Rate = c(
        example_missingness_profile$
            summary$missing_rate,
        dependent_missingness_profile$
            summary$missing_rate
    ),
    Complete_Observations = c(
        example_missingness_profile$
            summary$complete_observations,
        dependent_missingness_profile$
            summary$complete_observations
    ),
    Missingness_Patterns = c(
        example_missingness_profile$
            summary$total_patterns,
        dependent_missingness_profile$
            summary$total_patterns
    )
)

missingness_comparison


###### 6.95. Verify Privacy and Processing Metadata ####

example_missingness_profile$metadata

example_missingness_profile$
    metadata$indicator_matrix_retained

example_missingness_profile$
    metadata$mechanism_identified

example_missingness_profile$
    metadata$missingness_generated

example_missingness_profile$
    metadata$export_eligible


###### 6.96. Automated Missingness Tests ####

devtools::test(filter = "missingness")


###### 6.97. Multivariate Dependence Configuration ####

dependence_config = AnonymiseR:::.anon_dependence_config()

dependence_config


###### 6.98. Multivariate Dependence Profiling ####

dependence_profile = AnonymiseR:::.anon_profile_dependence(
    data = example_data,
    config = dependence_config
)

names(dependence_profile)

dependence_profile$summary


###### 6.99. Dependence Variable Selection ####

dependence_profile$selection


###### 6.100. Pairwise Statistical Associations ####

dependence_profile$pairwise


###### 6.101. Primary Association Measures ####

dependence_profile$pairwise[
    ,
    c(
        "variable_x",
        "variable_y",
        "primary_measure",
        "primary_value",
        "n_complete",
        "status"
    )
]


###### 6.102. Pearson Correlation Matrix ####

round(
    dependence_profile$matrices$pearson,
    4
)


###### 6.103. Spearman Correlation Matrix ####

round(
    dependence_profile$matrices$spearman,
    4
)


###### 6.104. Kendall Correlation Matrix ####

round(
    dependence_profile$matrices$kendall,
    4
)


###### 6.105. Covariance Matrix ####

round(
    dependence_profile$matrices$covariance,
    4
)


###### 6.106. Pairwise Sample-Size Matrix ####

dependence_profile$matrices$sample_sizes


###### 6.107. Complete-Case Sample Size ####

dependence_profile$matrices$n_complete


###### 6.108. Matrix Diagnostics ####

dependence_profile$diagnostics


###### 6.109. Pearson Matrix Diagnostics ####

dependence_profile$diagnostics$pearson


###### 6.110. Categorical Associations ####

subset(
    dependence_profile$pairwise,
    primary_measure == "cramers_v"
)


###### 6.111. Mixed Associations ####

subset(
    dependence_profile$pairwise,
    primary_measure %in% c(
        "eta",
        "point_biserial"
    )
)


###### 6.112. Ordinal Associations ####

subset(
    dependence_profile$pairwise,
    type_x == "ordinal" |
        type_y == "ordinal"
)


###### 6.113. Excluded Variables ####

subset(
    dependence_profile$selection,
    !included
)


###### 6.114. Complete-Case Dependence Profiling ####

dependence_complete = AnonymiseR:::.anon_profile_dependence(
    data = example_data,
    config = AnonymiseR:::.anon_dependence_config(
        matrix_use = "complete.obs"
    )
)

dependence_complete$matrices$sample_sizes

dependence_complete$matrices$pearson


###### 6.115. Privacy Metadata ####

dependence_profile$privacy


###### 6.116. Correlation Matrix Visualisation ####

dependence_correlation = as.data.frame(
    as.table(
        dependence_profile$matrices$pearson
    )
)

names(dependence_correlation) = c(
    "Variable_X",
    "Variable_Y",
    "Correlation"
)

ggplot(
    dependence_correlation,
    aes(
        x = Variable_X,
        y = Variable_Y,
        fill = Correlation
    )
) +
    geom_tile(
        colour = "white"
    ) +
    geom_text(
        aes(
            label = round(Correlation, 2)
        )
    ) +
    scale_fill_gradient2(
        low = "steelblue",
        mid = "white",
        high = "firebrick",
        midpoint = 0,
        limits = c(-1, 1)
    ) +
    labs(
        title = "Pearson Correlation Matrix",
        x = NULL,
        y = NULL
    ) +
    coord_equal() +
    theme_minimal()


###### 6.117. Automated Dependence Tests ####

devtools::test(
    filter = "dependence"
)


###### 6.118. Model Fitting Configuration ####

fitting_config = AnonymiseR:::.anon_fitting_config()

fitting_config


###### 6.119. Supported Distribution Models ####

AnonymiseR:::.anon_fitting_supported_models()


###### 6.120. Normal Distribution Fitting ####

normal_fit = AnonymiseR:::.anon_fit_model(
    x = example_data$height,
    model = "normal"
)

normal_fit


###### 6.121. Log-Normal Distribution Fitting ####

lognormal_fit = AnonymiseR:::.anon_fit_model(
    x = example_data$income,
    model = "lognormal"
)

lognormal_fit


###### 6.122. Gamma Distribution Fitting ####

gamma_fit = AnonymiseR:::.anon_fit_model(
    x = example_data$income,
    model = "gamma"
)

gamma_fit


###### 6.123. Weibull Distribution Fitting ####

weibull_fit = AnonymiseR:::.anon_fit_model(
    x = example_data$income,
    model = "weibull"
)

weibull_fit


###### 6.124. Poisson Distribution Fitting ####

poisson_fit = AnonymiseR:::.anon_fit_model(
    x = example_data$children,
    model = "poisson"
)

poisson_fit


###### 6.125. Negative Binomial Distribution Fitting ####

negative_binomial_fit = AnonymiseR:::.anon_fit_model(
    x = example_data$children,
    model = "negative_binomial"
)

negative_binomial_fit


###### 6.126. Bernoulli Distribution Fitting ####

bernoulli_fit = AnonymiseR:::.anon_fit_variable(
    x = example_data$employed,
    variable = "employed",
    type = "binary"
)

bernoulli_fit$selected


###### 6.127. Discretised Normal Distribution Fitting ####

discrete_fit = AnonymiseR:::.anon_fit_model(
    x = example_data$age,
    model = "discretised_normal"
)

discrete_fit


###### 6.128. Complete Dataset Model Fitting ####

fitted_models = AnonymiseR:::.anon_fit_data(
    data = example_data,
    config = fitting_config
)

names(fitted_models)

fitted_models$counts


###### 6.129. Model Fitting Summary ####

fitted_models$summary


###### 6.130. Income Model Comparison ####

fitted_models$models$income$comparison


###### 6.131. Income Selected Model ####

fitted_models$models$income$selected


###### 6.132. Height Model Comparison ####

fitted_models$models$height$comparison


###### 6.133. Height Selected Model ####

fitted_models$models$height$selected


###### 6.134. Children Model Comparison ####

fitted_models$models$children$comparison


###### 6.135. Age Model Comparison ####

fitted_models$models$age$comparison


###### 6.136. Excluded and Deferred Models ####

subset(
    fitted_models$summary,
    !fitted
)


###### 6.137. Model Selection Using BIC ####

fitted_models_bic = AnonymiseR:::.anon_fit_data(
    data = example_data,
    config = AnonymiseR:::.anon_fitting_config(
        criterion = "BIC"
    )
)

fitted_models_bic$summary


###### 6.138. Comparing AIC and BIC Selection ####

model_selection_comparison = data.frame(
    variable = fitted_models$summary$variable,

    AIC = fitted_models$summary$selected_model,

    BIC = fitted_models_bic$summary$selected_model
)

model_selection_comparison


###### 6.139. Income Fitted Distribution Visualisation ####

income_model = fitted_models$models$income$selected

income_grid = seq(
    min(example_data$income, na.rm = TRUE),
    max(example_data$income, na.rm = TRUE),
    length.out = 500
)

if (!is.null(income_model)) {

    fitted_density = data.frame(
        income = income_grid,

        density = exp(
            AnonymiseR:::.anon_fitting_log_density(
                x = income_grid,
                model = income_model$model,
                parameters = income_model$parameters
            )
        )
    )

    ggplot(
        example_data,
        aes(x = income)
    ) +
        geom_histogram(
            aes(y = after_stat(density)),
            bins = 40,
            fill = "steelblue",
            colour = "white",
            alpha = 0.65,
            na.rm = TRUE
        ) +
        geom_line(
            data = fitted_density,
            aes(
                x = income,
                y = density
            ),
            colour = "firebrick",
            linewidth = 1.2
        ) +
        labs(
            title = "Observed and Fitted Income Distribution",

            subtitle = paste(
                "Selected model:",
                income_model$model
            ),

            x = "Income",
            y = "Density"
        ) +
        theme_minimal()
}


###### 6.140. Model Fitting Privacy Metadata ####

fitted_models$privacy


###### 6.141. Automated Model Fitting Tests ####

devtools::test(
    filter = "model-fitting"
)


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


###### 8.31. Univariate Generation Configuration ####

univariate_config =
    AnonymiseR:::.anon_univariate_config()

univariate_config


###### 8.32. Individual Normal Model Generation ####

synthetic_height =
    AnonymiseR:::.anon_generate_model(
        fit = normal_fit,
        n = 500,
        seed = 123
    )

head(synthetic_height$values)

summary(synthetic_height$values)


###### 8.33. Individual Log-Normal Model Generation ####

synthetic_income =
    AnonymiseR:::.anon_generate_model(
        fit = lognormal_fit,
        n = 500,
        seed = 123
    )

head(synthetic_income$values)

summary(synthetic_income$values)


###### 8.34. Individual Poisson Model Generation ####

synthetic_children =
    AnonymiseR:::.anon_generate_model(
        fit = poisson_fit,
        n = 500,
        seed = 123
    )

table(synthetic_children$values)


###### 8.35. Complete Univariate Generation ####

synthetic_result =
    AnonymiseR:::.anon_generate_univariate(
        data = example_data,
        n = 500,
        seed = 123
    )

synthetic_result$status

synthetic_result$counts

synthetic_result$summary


###### 8.36. Extract Synthetic Dataset ####

synthetic_data = synthetic_result$data

head(synthetic_data)

str(synthetic_data)

summary(synthetic_data)

dim(synthetic_data)


###### 8.37. Original and Synthetic Dimensions ####

rbind(
    Original = dim(example_data),
    Synthetic = dim(synthetic_data)
)


###### 8.38. Selective Synthetic Generation ####

synthetic_selected =
    AnonymiseR:::.anon_generate_univariate(
        data = example_data,
        variables = c(
            "income",
            "height",
            "children",
            "employed"
        ),
        n = 250,
        seed = 123
    )

head(synthetic_selected$data)

synthetic_selected$summary


###### 8.39. Larger Synthetic Dataset ####

synthetic_large =
    AnonymiseR:::.anon_generate_univariate(
        data = example_data,
        variables = c(
            "income",
            "height"
        ),
        n = 5000,
        seed = 123
    )

dim(synthetic_large$data)


###### 8.40. Original and Synthetic Income Statistics ####

income_comparison = data.frame(

    Dataset = c(
        "Original",
        "Synthetic"
    ),

    N = c(
        sum(!is.na(example_data$income)),
        nrow(synthetic_data)
    ),

    Mean = c(
        mean(
            example_data$income,
            na.rm = TRUE
        ),
        mean(synthetic_data$income)
    ),

    Median = c(
        median(
            example_data$income,
            na.rm = TRUE
        ),
        median(synthetic_data$income)
    ),

    SD = c(
        sd(
            example_data$income,
            na.rm = TRUE
        ),
        sd(synthetic_data$income)
    )
)

income_comparison


###### 8.41. Original and Synthetic Distribution Comparison ####

generated_numeric_variables = intersect(
    c(
        "age",
        "income",
        "height",
        "children"
    ),
    names(synthetic_data)
)

original_long = example_data %>%
    select(
        all_of(generated_numeric_variables)
    ) %>%
    mutate(
        Dataset = "Original"
    ) %>%
    pivot_longer(
        cols = -Dataset,
        names_to = "Variable",
        values_to = "Value"
    )

synthetic_long = synthetic_data %>%
    select(
        all_of(generated_numeric_variables)
    ) %>%
    mutate(
        Dataset = "Synthetic"
    ) %>%
    pivot_longer(
        cols = -Dataset,
        names_to = "Variable",
        values_to = "Value"
    )

comparison_long = bind_rows(
    original_long,
    synthetic_long
)

ggplot(
    comparison_long,
    aes(
        x = Value,
        colour = Dataset,
        fill = Dataset
    )
) +
    geom_density(
        alpha = 0.2,
        na.rm = TRUE
    ) +
    facet_wrap(
        ~ Variable,
        scales = "free",
        ncol = 2
    ) +
    scale_colour_manual(
        values = c(
            "Original" = "steelblue",
            "Synthetic" = "firebrick"
        )
    ) +
    scale_fill_manual(
        values = c(
            "Original" = "steelblue",
            "Synthetic" = "firebrick"
        )
    ) +
    labs(
        title = "Original and Synthetic Distributions",
        subtitle = "Independent parametric synthetic generation",
        x = NULL,
        y = "Density"
    ) +
    theme_minimal()


###### 8.42. Generated Binary Variable Comparison ####

prop.table(
    table(example_data$employed)
)

prop.table(
    table(synthetic_data$employed)
)


###### 8.43. Excluded and Deferred Variables ####

subset(
    synthetic_result$summary,
    !generated
)


###### 8.44. Reproducibility Verification ####

synthetic_repeated =
    AnonymiseR:::.anon_generate_univariate(
        data = example_data,
        n = 500,
        seed = 123
    )

identical(
    synthetic_data,
    synthetic_repeated$data
)


###### 8.45. Generation Privacy Metadata ####

synthetic_result$privacy


###### 8.46. Automated Univariate Generation Tests ####

devtools::test(
    filter = "univariate"
)


###### 8.47. Bayesian Categorical Configuration ####

categorical_config =
    AnonymiseR:::.anon_categorical_config()

categorical_config


###### 8.48. Dirichlet Prior Specification ####

dirichlet_prior =
    AnonymiseR:::.anon_dirichlet_prior(
        prior = 1,
        k = 3
    )

dirichlet_prior


###### 8.49. Dirichlet Posterior Updating ####

category_counts = c(
    Germany = 500,
    France = 300,
    Spain = 200
)

dirichlet_posterior =
    AnonymiseR:::.anon_dirichlet_posterior(
        counts = category_counts,
        prior = 1
    )

dirichlet_posterior


###### 8.50. Posterior Expected Probabilities ####

AnonymiseR:::.anon_dirichlet_mean(
    dirichlet_posterior
)


###### 8.51. Posterior Probability Draw ####

AnonymiseR:::.anon_dirichlet_draw(
    n = 1,
    alpha = dirichlet_posterior,
    seed = 123
)


###### 8.52. Dirichlet-Multinomial Counts ####

AnonymiseR:::.anon_dirichlet_multinomial_draw(
    n = 500,
    alpha = dirichlet_posterior,
    seed = 123
)


###### 8.53. Nominal Categorical Model Fitting ####

country_model =
    AnonymiseR:::.anon_fit_categorical(
        x = example_data$country,
        variable = "country",
        type = "nominal"
    )

country_model


###### 8.54. Nominal Categorical Generation ####

synthetic_country =
    AnonymiseR:::.anon_generate_categorical_variable(
        fitted = country_model,
        n = 500,
        seed = 123
    )

table(synthetic_country$values)

prop.table(
    table(synthetic_country$values)
)


###### 8.55. Ordinal Categorical Model Fitting ####

education_model =
    AnonymiseR:::.anon_fit_categorical(
        x = example_data$education,
        variable = "education",
        type = "ordinal"
    )

education_model


###### 8.56. Ordinal Categorical Generation ####

synthetic_education =
    AnonymiseR:::.anon_generate_categorical_variable(
        fitted = education_model,
        n = 500,
        seed = 123
    )

table(synthetic_education$values)

is.ordered(
    synthetic_education$values
)

levels(
    synthetic_education$values
)


###### 8.57. Beta-Bernoulli Model Fitting ####

employed_model =
    AnonymiseR:::.anon_fit_categorical(
        x = example_data$employed,
        variable = "employed",
        type = "binary"
    )

employed_model


###### 8.58. Beta-Bernoulli Generation ####

synthetic_employed =
    AnonymiseR:::.anon_generate_categorical_variable(
        fitted = employed_model,
        n = 500,
        seed = 123
    )

prop.table(
    table(synthetic_employed$values)
)


###### 8.59. Complete Categorical Generation ####

categorical_result =
    AnonymiseR:::.anon_generate_categorical(
        data = example_data,
        n = 500,
        seed = 123
    )

categorical_result$summary

head(categorical_result$data)

str(categorical_result$data)


###### 8.60. Original and Synthetic Categorical Shares ####

country_comparison = data.frame(

    Category = levels(
        example_data$country
    ),

    Original = as.numeric(
        prop.table(
            table(example_data$country)
        )
    ),

    Synthetic = as.numeric(
        prop.table(
            table(
                factor(
                    categorical_result$data$country,
                    levels = levels(
                        example_data$country
                    )
                )
            )
        )
    )
)

country_comparison


###### 8.61. Categorical Distribution Visualisation ####

country_comparison_long =
    country_comparison %>%
    pivot_longer(
        cols = c(
            Original,
            Synthetic
        ),
        names_to = "Dataset",
        values_to = "Share"
    )

ggplot(
    country_comparison_long,
    aes(
        x = Category,
        y = Share,
        fill = Dataset
    )
) +
    geom_col(
        position = "dodge"
    ) +
    scale_fill_manual(
        values = c(
            Original = "steelblue",
            Synthetic = "firebrick"
        )
    ) +
    scale_y_continuous(
        labels = scales::label_percent()
    ) +
    labs(
        title = "Original and Synthetic Category Shares",
        x = NULL,
        y = "Share"
    ) +
    theme_minimal()


###### 8.62. Example Compositional Data ####

expenditure_shares = data.frame(

    AnonymiseR:::.anon_dirichlet_draw(
        n = 1000,
        alpha = c(4, 3, 2, 1),
        seed = 123
    )
)

names(expenditure_shares) = c(
    "housing",
    "food",
    "transport",
    "other"
)

head(expenditure_shares)

summary(expenditure_shares)

summary(
    rowSums(expenditure_shares)
)


###### 8.63. Compositional Configuration ####

compositional_config =
    AnonymiseR:::.anon_compositional_config()

compositional_config


###### 8.64. Dirichlet Composition Model Fitting ####

expenditure_model =
    AnonymiseR:::.anon_fit_composition(
        data = expenditure_shares,
        variables = names(expenditure_shares),
        group = "expenditure",
        total = 1
    )

expenditure_model


###### 8.65. Estimated Dirichlet Concentration Parameters ####

expenditure_model$alpha

expenditure_model$concentration

expenditure_model$expected_shares


###### 8.66. Composition Covariance Matrix ####

expenditure_model$covariance


###### 8.67. Synthetic Composition Generation ####

synthetic_expenditure =
    AnonymiseR:::.anon_generate_composition(
        fitted = expenditure_model,
        n = 500,
        seed = 123
    )

head(
    synthetic_expenditure$data
)

summary(
    synthetic_expenditure$data
)


###### 8.68. Sum-to-One Validation ####

summary(
    rowSums(
        synthetic_expenditure$data
    )
)

all(
    abs(
        rowSums(
            synthetic_expenditure$data
        ) - 1
    ) < 1e-8
)


###### 8.69. Percentage Composition Generation ####

expenditure_percentages =
    expenditure_shares * 100

percentage_result =
    AnonymiseR:::.anon_generate_compositional(
        data = expenditure_percentages,

        compositions = list(
            expenditure = names(
                expenditure_percentages
            )
        ),

        totals = 100,

        n = 500,

        seed = 123
    )

head(percentage_result$data)

summary(
    rowSums(percentage_result$data)
)


###### 8.70. Original and Synthetic Composition Means ####

expenditure_comparison = rbind(

    Original = colMeans(
        expenditure_shares
    ),

    Synthetic = colMeans(
        synthetic_expenditure$data
    )
)

round(
    expenditure_comparison,
    4
)


###### 8.71. Composition Distribution Visualisation ####

expenditure_comparison_long =

    bind_rows(

        expenditure_shares %>%
            mutate(
                Dataset = "Original"
            ),

        synthetic_expenditure$data %>%
            mutate(
                Dataset = "Synthetic"
            )
    ) %>%

    pivot_longer(
        cols = -Dataset,
        names_to = "Component",
        values_to = "Share"
    )

ggplot(
    expenditure_comparison_long,
    aes(
        x = Share,
        colour = Dataset,
        fill = Dataset
    )
) +
    geom_density(
        alpha = 0.2
    ) +
    facet_wrap(
        ~ Component,
        scales = "free",
        ncol = 2
    ) +
    scale_colour_manual(
        values = c(
            Original = "steelblue",
            Synthetic = "firebrick"
        )
    ) +
    scale_fill_manual(
        values = c(
            Original = "steelblue",
            Synthetic = "firebrick"
        )
    ) +
    labs(
        title = "Original and Synthetic Composition Distributions",
        x = "Share",
        y = "Density"
    ) +
    theme_minimal()


###### 8.72. Extended Example Dataset ####

example_data_extended = cbind(
    example_data,
    expenditure_shares
)

str(example_data_extended)


###### 8.73. Unified Synthetic Generation ####

synthetic_complete =
    AnonymiseR:::.anon_generate_independent(
        data = example_data_extended,

        n = 500,

        compositions = list(
            expenditure = c(
                "housing",
                "food",
                "transport",
                "other"
            )
        ),

        seed = 123
    )

synthetic_complete$status

synthetic_complete$counts

synthetic_complete$omitted

head(synthetic_complete$data)

str(synthetic_complete$data)


###### 8.74. Extract Complete Synthetic Dataset ####

synthetic_data_complete =
    synthetic_complete$data

dim(synthetic_data_complete)

summary(synthetic_data_complete)


###### 8.75. Unified Composition Validation ####

row_totals = rowSums(
    synthetic_data_complete[
        ,
        c(
            "housing",
            "food",
            "transport",
            "other"
        )
    ]
)

summary(row_totals)

all(
    abs(row_totals - 1) < 1e-8
)


###### 8.76. Unified Generation Privacy Metadata ####

synthetic_complete$privacy


###### 8.77. Automated Categorical Generation Tests ####

devtools::test(
    filter = "categorical"
)


###### 8.78. Automated Compositional Generation Tests ####

devtools::test(
    filter = "^compositional$"
)


###### 8.79. Gaussian Copula Configuration ####

copula_config =
    AnonymiseR:::.anon_copula_config()

copula_config


###### 8.80. Example Data with Statistical Dependence ####

set.seed(123)

n_dependent = 1000

latent_income = rnorm(
    n_dependent
)

latent_height =
    0.8 * latent_income +
    sqrt(1 - 0.8^2) *
    rnorm(n_dependent)

dependent_data = data.frame(

    id = seq_len(
        n_dependent
    ),

    income = 50000 +
        10000 * latent_income,

    height = 170 +
        10 * latent_height,

    age = sample(
        18:80,
        n_dependent,
        replace = TRUE
    ),

    employed = latent_income >
        -0.25,

    education = ordered(

        cut(
            latent_income,

            breaks = c(
                -Inf,
                -1,
                -0.25,
                0.5,
                1.25,
                Inf
            ),

            labels = c(
                "Primary",
                "Secondary",
                "Bachelor",
                "Master",
                "PhD"
            )
        ),

        levels = c(
            "Primary",
            "Secondary",
            "Bachelor",
            "Master",
            "PhD"
        )
    )
)

head(dependent_data)

str(dependent_data)


###### 8.81. Original Numerical Dependence ####

cor(
    dependent_data[
        ,
        c(
            "income",
            "height",
            "age"
        )
    ]
)


###### 8.82. Rank-Based Pseudo-Observations ####

income_pseudo =
    AnonymiseR:::.anon_copula_pseudo_observations(
        dependent_data$income
    )

summary(income_pseudo)

head(income_pseudo)


###### 8.83. Gaussian Rank Transformation ####

income_scores =
    AnonymiseR:::.anon_copula_normal_scores(
        dependent_data$income
    )

summary(income_scores)


###### 8.84. Numerical Gaussian Copula Fitting ####

numerical_copula =
    AnonymiseR:::.anon_fit_copula(
        data = dependent_data[
            ,
            c(
                "income",
                "height",
                "age"
            )
        ]
    )

numerical_copula$status


###### 8.85. Estimated Latent Correlation Matrix ####

round(
    numerical_copula$correlation_raw,
    4
)


###### 8.86. Regularised Correlation Matrix ####

round(
    numerical_copula$correlation,
    4
)

numerical_copula$regularisation


###### 8.87. Pairwise Sample-Size Matrix ####

numerical_copula$sample_sizes


###### 8.88. Joint Latent Probability Generation ####

copula_probabilities =
    AnonymiseR:::.anon_generate_copula(
        fitted = numerical_copula,
        n = 500,
        seed = 123
    )

head(
    copula_probabilities$probabilities
)

summary(
    copula_probabilities$probabilities
)


###### 8.89. Independent Synthetic Benchmark ####

independent_benchmark =
    AnonymiseR:::.anon_generate_independent(
        data = dependent_data,
        n = 1000,
        seed = 123
    )

head(
    independent_benchmark$data
)


###### 8.90. Multivariate Synthetic Generation ####

multivariate_result =
    AnonymiseR:::.anon_generate_multivariate(
        data = dependent_data,
        n = 1000,
        seed = 123
    )

multivariate_result$status

multivariate_result$counts

multivariate_result$summary


###### 8.91. Extract Multivariate Synthetic Data ####

multivariate_data =
    multivariate_result$data

head(multivariate_data)

str(multivariate_data)

dim(multivariate_data)


###### 8.92. Original Independent and Multivariate Correlations ####

correlation_comparison = data.frame(

    Dataset = c(
        "Original",
        "Independent",
        "Gaussian Copula"
    ),

    Correlation = c(

        cor(
            dependent_data$income,
            dependent_data$height
        ),

        cor(
            independent_benchmark$data$income,
            independent_benchmark$data$height
        ),

        cor(
            multivariate_data$income,
            multivariate_data$height
        )
    )
)

correlation_comparison


###### 8.93. Original and Synthetic Dependence Visualisation ####

dependence_comparison = bind_rows(

    dependent_data %>%
        select(
            income,
            height
        ) %>%
        mutate(
            Dataset = "Original"
        ),

    independent_benchmark$data %>%
        select(
            income,
            height
        ) %>%
        mutate(
            Dataset = "Independent"
        ),

    multivariate_data %>%
        select(
            income,
            height
        ) %>%
        mutate(
            Dataset = "Gaussian Copula"
        )
)

dependence_comparison$Dataset = factor(
    dependence_comparison$Dataset,

    levels = c(
        "Original",
        "Independent",
        "Gaussian Copula"
    )
)

ggplot(
    dependence_comparison,
    aes(
        x = income,
        y = height,
        colour = Dataset
    )
) +
    geom_point(
        alpha = 0.35,
        size = 1.5
    ) +
    geom_smooth(
        method = "lm",
        formula = y ~ x,
        se = FALSE,
        colour = "black"
    ) +
    facet_wrap(
        ~ Dataset,
        nrow = 1
    ) +
    scale_colour_manual(
        values = c(
            "Original" = "steelblue",
            "Independent" = "grey50",
            "Gaussian Copula" = "firebrick"
        )
    ) +
    labs(
        title = "Preservation of Numerical Dependence",
        x = "Income",
        y = "Height"
    ) +
    theme_minimal() +
    theme(
        legend.position = "none"
    )


###### 8.94. Binary Dependence Comparison ####

binary_dependence = data.frame(

    Dataset = c(
        "Original",
        "Independent",
        "Gaussian Copula"
    ),

    Correlation = c(

        cor(
            dependent_data$income,
            as.numeric(
                dependent_data$employed
            )
        ),

        cor(
            independent_benchmark$data$income,
            as.numeric(
                independent_benchmark$data$employed
            )
        ),

        cor(
            multivariate_data$income,
            as.numeric(
                multivariate_data$employed
            )
        )
    )
)

binary_dependence


###### 8.95. Ordinal Dependence Comparison ####

ordinal_dependence = data.frame(

    Dataset = c(
        "Original",
        "Independent",
        "Gaussian Copula"
    ),

    Correlation = c(

        cor(
            dependent_data$income,
            as.numeric(
                dependent_data$education
            ),
            method = "spearman"
        ),

        cor(
            independent_benchmark$data$income,
            as.numeric(
                independent_benchmark$data$education
            ),
            method = "spearman"
        ),

        cor(
            multivariate_data$income,
            as.numeric(
                multivariate_data$education
            ),
            method = "spearman"
        )
    )
)

ordinal_dependence


###### 8.96. Ordinal Dependence Visualisation ####

education_comparison = bind_rows(

    dependent_data %>%
        select(
            income,
            education
        ) %>%
        mutate(
            Dataset = "Original"
        ),

    independent_benchmark$data %>%
        select(
            income,
            education
        ) %>%
        mutate(
            Dataset = "Independent"
        ),

    multivariate_data %>%
        select(
            income,
            education
        ) %>%
        mutate(
            Dataset = "Gaussian Copula"
        )
)

education_comparison$Dataset = factor(
    education_comparison$Dataset,
    levels = c(
        "Original",
        "Independent",
        "Gaussian Copula"
    )
)

ggplot(
    education_comparison,

    aes(
        x = education,
        y = income,
        fill = Dataset
    )
) +
    geom_boxplot(
        alpha = 0.6,
        outlier.alpha = 0.3
    ) +
    facet_wrap(
        ~ Dataset,
        nrow = 1
    ) +
    scale_fill_manual(
        values = c(
            "Original" = "steelblue",
            "Independent" = "grey50",
            "Gaussian Copula" = "firebrick"
        )
    ) +
    labs(
        title = "Preservation of Ordinal Dependence",
        x = "Education",
        y = "Income"
    ) +
    theme_minimal() +
    theme(
        legend.position = "none",
        axis.text.x = element_text(
            angle = 45,
            hjust = 1
        )
    )


###### 8.97. Multivariate Generation Reproducibility ####

multivariate_repeated =
    AnonymiseR:::.anon_generate_multivariate(
        data = dependent_data,
        n = 1000,
        seed = 123
    )

identical(
    multivariate_data,
    multivariate_repeated$data
)


###### 8.98. Multivariate Generation Diagnostics ####

multivariate_result$copula$regularisation

multivariate_result$generation

multivariate_result$privacy


###### 8.99. Automated Gaussian Copula Tests ####

devtools::test(
    filter = "^copula$"
)


###### 8.100. Automated Multivariate Generation Tests ####

devtools::test(
    filter = "^multivariate$"
)


###### 8.101. Conditional Generation Configuration ####

conditional_config =
    AnonymiseR:::.anon_conditional_config()

conditional_config


###### 8.102. Dependent Nominal Example Variable ####

dependent_data$country = factor(

    ifelse(
        dependent_data$income < 45000,

        "France",

        ifelse(
            dependent_data$income < 55000,
            "Spain",
            "Germany"
        )
    )
)

table(dependent_data$country)


###### 8.103. Conditional Nominal Model Fitting ####

conditional_country =
    AnonymiseR:::.anon_fit_conditional(
        data = dependent_data,
        variable = "country",

        predictors = c(
            "income",
            "height",
            "education",
            "employed"
        )
    )

conditional_country$status

conditional_country$predictor

conditional_country$association

conditional_country$coverage

conditional_country$score


###### 8.104. Conditional Predictor Specification ####

conditional_country$specification


###### 8.105. Conditional Dirichlet Posteriors ####

conditional_country$posteriors


###### 8.106. Conditional Posterior Expected Probabilities ####

lapply(
    conditional_country$posteriors,

    AnonymiseR:::.anon_dirichlet_mean
)


###### 8.107. Conditional Nominal Generation ####

conditional_country_result =
    AnonymiseR:::.anon_generate_conditional(
        fitted = conditional_country,

        predictor = multivariate_data[[conditional_country$predictor]],

        n = nrow(multivariate_data),

        seed = 123
    )

conditional_country_result$status

conditional_country_result$n_conditional

conditional_country_result$n_fallback


###### 8.108. Extended Dependent Example Dataset ####

dependent_data_extended = cbind(
    dependent_data,
    expenditure_shares
)

str(dependent_data_extended)


###### 8.109. Complete Multivariate Synthetic Generation ####

complete_multivariate =
    AnonymiseR:::.anon_generate_multivariate_complete(
        data = dependent_data_extended,

        n = 1000,

        compositions = list(
            expenditure = c(
                "housing",
                "food",
                "transport",
                "other"
            )
        ),

        seed = 123
    )

complete_multivariate$status

complete_multivariate$counts

complete_multivariate$omitted


###### 8.110. Extract Complete Multivariate Synthetic Dataset ####

synthetic_multivariate =
    complete_multivariate$data

head(synthetic_multivariate)

str(synthetic_multivariate)

summary(synthetic_multivariate)

dim(synthetic_multivariate)


###### 8.111. Conditional Generation Summary ####

complete_multivariate$components$nominal


###### 8.112. Compositional Generation Summary ####

complete_multivariate$components$compositional


###### 8.113. Complete Composition Validation ####

summary(

    rowSums(

        synthetic_multivariate[
            ,
            c(
                "housing",
                "food",
                "transport",
                "other"
            )
        ]
    )
)


###### 8.114. Dependence Preservation Assessment ####

dependence_utility =
    complete_multivariate$dependence_utility

dependence_utility$status

dependence_utility$summary


###### 8.115. Individual Association Comparisons ####

dependence_utility$comparison


###### 8.116. Measure-Specific Dependence Utility ####

dependence_utility$by_measure


###### 8.117. Primary Association Comparisons ####

primary_associations = subset(
    dependence_utility$comparison,

    primary &
        status == "compared"
)

primary_associations


###### 8.118. Largest Association Discrepancies ####

primary_associations[
    order(
        primary_associations$absolute_difference,
        decreasing = TRUE
    ),
    ,
    drop = FALSE
]


###### 8.119. Dependence Preservation Visualisation ####

ggplot(
    primary_associations,

    aes(
        x = original,
        y = synthetic,
        colour = measure
    )
) +
    geom_point(
        size = 3,
        alpha = 0.75
    ) +
    geom_abline(
        intercept = 0,
        slope = 1,
        linetype = "dashed",
        colour = "grey40"
    ) +
    coord_equal(
        xlim = c(-1, 1),
        ylim = c(-1, 1)
    ) +
    labs(
        title = "Original and Synthetic Statistical Associations",
        x = "Original association",
        y = "Synthetic association",
        colour = "Measure"
    ) +
    theme_minimal()


###### 8.120. Original and Synthetic Income by Country ####

country_income_comparison = bind_rows(

    dependent_data_extended %>%
        select(
            income,
            country
        ) %>%
        mutate(
            Dataset = "Original"
        ),

    synthetic_multivariate %>%
        select(
            income,
            country
        ) %>%
        mutate(
            Dataset = "Synthetic"
        )
)

ggplot(
    country_income_comparison,

    aes(
        x = country,
        y = income,
        fill = Dataset
    )
) +
    geom_boxplot(
        alpha = 0.6
    ) +
    facet_wrap(
        ~ Dataset
    ) +
    scale_fill_manual(
        values = c(
            Original = "steelblue",
            Synthetic = "firebrick"
        )
    ) +
    labs(
        title = "Preservation of Conditional Income Distributions",
        x = "Country",
        y = "Income"
    ) +
    theme_minimal()


###### 8.121. Complete Multivariate Privacy Metadata ####

complete_multivariate$privacy


###### 8.122. Automated Conditional Generation Tests ####

devtools::test(
    filter = "^conditional$"
)


###### 8.123. Automated Dependence Utility Tests ####

devtools::test(
    filter = "^dependence-utility$"
)


###### 8.124. Automated Complete Multivariate Generation Tests ####

devtools::test(
    filter = "^multivariate$"
)


###### 8.125. Constraint Enforcement Configuration ####

constraints_config =
    AnonymiseR:::.anon_constraints_config()

constraints_config


###### 8.126. Variable-Specific Constraint Specification ####

variable_constraints = list(

    age = list(
        min = 18,
        max = 80,
        integer = TRUE
    ),

    income = list(
        min = 0
    ),

    children = list(
        min = 0,
        integer = TRUE
    ),

    year = list(
        values = 2020:2026
    )
)

variable_constraints


###### 8.127. Original Data Constraint Validation ####

original_constraint_assessment =
    AnonymiseR:::.anon_check_constraints(
        data = example_data,
        constraints = variable_constraints
    )

original_constraint_assessment$summary

original_constraint_assessment$counts


###### 8.128. Unconstrained Synthetic Data Generation ####

unconstrained_result =
    AnonymiseR:::.anon_generate_multivariate_complete(
        data = example_data,
        n = 500,
        seed = 123,

        assess_dependence = FALSE
    )

unconstrained_data =
    unconstrained_result$data


###### 8.129. Synthetic Constraint Violations ####

unconstrained_assessment =
    AnonymiseR:::.anon_check_constraints(
        data = unconstrained_data,

        constraints =
            variable_constraints
    )

unconstrained_assessment$summary

unconstrained_assessment$counts


###### 8.130. Identification of Invalid Synthetic Observations ####

invalid_observations =
    unconstrained_data[
        !unconstrained_assessment$row_valid,
        ,
        drop = FALSE
    ]

head(invalid_observations)

nrow(invalid_observations)


###### 8.131. Constraint-Based Rejection ####

rejected_result =
    AnonymiseR:::.anon_reject_invalid(
        data = unconstrained_data,

        constraints =
            variable_constraints
    )

rejected_result$n_accepted

rejected_result$n_rejected


###### 8.132. Constrained Multivariate Synthetic Generation ####

constrained_result =
    AnonymiseR:::.anon_generate_constrained(
        data = example_data,

        n = 500,

        constraints =
            variable_constraints,

        seed = 123
    )

constrained_result$status

constrained_result$counts

constrained_result$attempts


###### 8.133. Extract Constrained Synthetic Dataset ####

constrained_data =
    constrained_result$data

head(constrained_data)

str(constrained_data)

summary(constrained_data)


###### 8.134. Final Constraint Assessment ####

constrained_result$assessment$summary

constrained_result$assessment$satisfied


###### 8.135. Synthetic Age Range Verification ####

range(
    constrained_data$age
)

all(
    constrained_data$age >= 18 &
        constrained_data$age <= 80
)


###### 8.136. Synthetic Income Constraint Verification ####

min(
    constrained_data$income
)

all(
    constrained_data$income >= 0
)


###### 8.137. Synthetic Children Constraint Verification ####

all(
    constrained_data$children >= 0
)

all(
    constrained_data$children ==
        floor(constrained_data$children)
)


###### 8.138. Synthetic Year Constraint Verification ####

sort(
    unique(
        constrained_data$year
    )
)

all(
    constrained_data$year %in%
        2020:2026
)


###### 8.139. Accounting Identity Example ####

set.seed(123)

accounting_data = data.frame(

    labour_income = rlnorm(
        1000,
        meanlog = 10,
        sdlog = 0.5
    ),

    capital_income = rlnorm(
        1000,
        meanlog = 7,
        sdlog = 0.8
    )
)

accounting_data$total_income =
    accounting_data$labour_income +
    accounting_data$capital_income

head(accounting_data)


###### 8.140. Accounting Identity Specification ####

accounting_rules = list(

    total_income_identity = list(

        type = "sum",

        components = c(
            "labour_income",
            "capital_income"
        ),

        target = "total_income",

        repair = TRUE
    )
)

accounting_rules


###### 8.141. Constrained Accounting Generation ####

synthetic_accounting =
    AnonymiseR:::.anon_generate_constrained(
        data = accounting_data,

        n = 500,

        rules = accounting_rules,

        seed = 123
    )

head(
    synthetic_accounting$data
)


###### 8.142. Accounting Identity Verification ####

accounting_difference =

    synthetic_accounting$data$total_income -

    (
        synthetic_accounting$data$labour_income +
        synthetic_accounting$data$capital_income
    )

summary(accounting_difference)

all(
    abs(accounting_difference) < 1e-8
)


###### 8.143. Conditional Structural Zero Example ####

employment_data = example_data

set.seed(123)

employment_data$hours =
    ifelse(

        employment_data$employed,

        pmax(
            0,
            rnorm(
                nrow(employment_data),
                mean = 35,
                sd = 5
            )
        ),

        0
    )

head(
    employment_data[
        ,
        c(
            "employed",
            "hours"
        )
    ]
)


###### 8.144. Structural Zero Constraint Specification ####

employment_rules = list(

    unemployment_hours = list(
        type = "conditional",
        when = "employed",
        equals = FALSE,
        target = "hours",
        value = 0,
        repair = TRUE
    )
)

employment_rules


###### 8.145. Constrained Employment Generation ####

synthetic_employment =
    AnonymiseR:::.anon_generate_constrained(
        data = employment_data,

        variables = c(
            "employed",
            "hours",
            "income"
        ),

        constraints = list(
            hours = list(
                min = 0
            )
        ),

        rules =
            employment_rules,

        n = 500,

        seed = 123
    )


###### 8.146. Structural Zero Verification ####

all(

    synthetic_employment$data$hours[
        !synthetic_employment$data$employed
    ] == 0
)

synthetic_employment$assessment$summary


###### 8.147. Structural Zero Visualisation ####

ggplot(

    synthetic_employment$data,

    aes(
        x = factor(employed),
        y = hours,
        fill = factor(employed)
    )
) +
    geom_boxplot(
        alpha = 0.7
    ) +
    labs(
        title = "Synthetic Employment and Working Hours",
        x = "Employment status",
        y = "Weekly working hours"
    ) +
    theme_minimal() +
    theme(
        legend.position = "none"
    )


###### 8.148. Compositional Constraint Specification ####

composition_rules = list(

    expenditure_total = list(
        type = "sum",

        components = c(
            "housing",
            "food",
            "transport",
            "other"
        ),

        total = 1,

        tolerance = 1e-8
    )
)

composition_rules


###### 8.149. Constrained Compositional Generation ####

constrained_composition =
    AnonymiseR:::.anon_generate_constrained(
        data = example_data_extended,

        n = 500,

        compositions = list(
            expenditure = c(
                "housing",
                "food",
                "transport",
                "other"
            )
        ),

        constraints =
            variable_constraints,

        rules =
            composition_rules,

        seed = 123
    )

constrained_composition$assessment$summary


###### 8.150. Composition Total Verification ####

composition_totals = rowSums(

    constrained_composition$data[
        ,
        c(
            "housing",
            "food",
            "transport",
            "other"
        )
    ]
)

summary(composition_totals)

all(
    abs(composition_totals - 1) < 1e-8
)


###### 8.151. Dependence Utility After Constraint Enforcement ####

constrained_result$dependence_utility$summary

constrained_result$dependence_utility$by_measure


###### 8.152. Constraint Enforcement Diagnostics ####

constrained_result$attempts

constrained_result$counts

constrained_result$generation


###### 8.153. Constraint Enforcement Reproducibility ####

constrained_repeated =
    AnonymiseR:::.anon_generate_constrained(
        data = example_data,

        n = 500,

        constraints =
            variable_constraints,

        seed = 123
    )

identical(
    constrained_result$data,
    constrained_repeated$data
)


###### 8.154. Constraint Privacy Metadata ####

constrained_result$privacy


###### 8.155. Automated Constraint Enforcement Tests ####

devtools::test(
    filter = "^constraints$"
)


###### 8.156. Synthetic Missingness Generation Configuration ####

missing_generation_config =
    AnonymiseR:::.anon_missing_generation_config(
        min_pattern_count = 5,
        max_patterns = 1000
    )

missing_generation_config

###### 8.157. Supported Missingness Generation Methods ####

AnonymiseR:::.anon_missing_generation_methods()

###### 8.158. Original Data Missingness Matrix ####

original_missingness =
    AnonymiseR:::.anon_missing_generation_matrix(
        data = example_data
    )

head(original_missingness)

###### 8.159. Original Data Missingness Probabilities ####

original_missingness_probabilities =
    AnonymiseR:::.anon_missing_generation_probabilities(
        original_missingness
    )

original_missingness_probabilities

###### 8.160. Independent Missingness Model Fitting ####

independent_missingness_model =
    AnonymiseR:::.anon_fit_missing_generation(
        data = example_data,
        method = "independent"
    )

independent_missingness_model

###### 8.161. Joint Missingness Pattern Frequencies ####

joint_missingness_counts =
    AnonymiseR:::.anon_missing_generation_pattern_counts(
        original_missingness
    )

joint_missingness_counts

###### 8.162. Joint Missingness Model Fitting ####

joint_missingness_model =
    AnonymiseR:::.anon_fit_missing_generation(
        data = example_data,
        method = "joint"
    )

joint_missingness_model$joint

###### 8.163. Joint Missingness Pattern Probabilities ####

joint_missingness_model$joint$patterns

joint_missingness_model$joint$pattern_probabilities

###### 8.164. Independent Synthetic Missingness Mask ####

independent_missing_mask =
    AnonymiseR:::.anon_generate_missing_mask(
        model = independent_missingness_model,
        n = 500,
        seed = 123
    )

head(independent_missing_mask)

colMeans(independent_missing_mask)

###### 8.165. Joint Synthetic Missingness Mask ####

joint_missing_mask =
    AnonymiseR:::.anon_generate_missing_mask(
        model = joint_missingness_model,
        n = 500,
        seed = 123
    )

head(joint_missing_mask)

colMeans(joint_missing_mask)

###### 8.166. Complete Synthetic Data Generation ####

complete_missingness_example =
    AnonymiseR:::.anon_generate_multivariate_complete(

        data = example_data,

        n = 500,

        variables = setdiff(
            names(example_data),
            "id"
        ),

        seed = 123,

        assess_dependence = FALSE
    )

complete_synthetic_data =
    complete_missingness_example$data

head(complete_synthetic_data)

colSums(
    is.na(complete_synthetic_data)
)

###### 8.167. Independent Synthetic Missingness Generation ####

independent_missingness_result =
    AnonymiseR:::.anon_generate_missingness(
        original = example_data,
        synthetic = complete_synthetic_data,
        method = "independent",
        seed = 123
    )

head(
    independent_missingness_result$data
)

###### 8.168. Independent Missingness Generation Diagnostics ####

independent_missingness_result$diagnostics

independent_missingness_result$summary

###### 8.169. Joint Synthetic Missingness Generation ####

joint_missingness_result =
    AnonymiseR:::.anon_generate_missingness(
        original = example_data,
        synthetic = complete_synthetic_data,
        method = "joint",
        seed = 123
    )

head(
    joint_missingness_result$data
)

###### 8.170. Joint Missingness Generation Diagnostics ####

joint_missingness_result$diagnostics

joint_missingness_result$summary

###### 8.171. Comparison of Missingness Probabilities ####

common_missingness_variables =
    intersect(
        names(example_data),
        names(complete_synthetic_data)
    )

missingness_comparison =
    data.frame(

        Variable =
            common_missingness_variables,

        Original = colMeans(
            is.na(
                example_data[
                    common_missingness_variables
                ]
            )
        ),

        Complete = colMeans(
            is.na(
                complete_synthetic_data[
                    common_missingness_variables
                ]
            )
        ),

        Independent = colMeans(
            is.na(
                independent_missingness_result$data[
                    common_missingness_variables
                ]
            )
        ),

        Joint = colMeans(
            is.na(
                joint_missingness_result$data[
                    common_missingness_variables
                ]
            )
        ),

        row.names = NULL
    )

missingness_comparison

###### 8.172. Missingness Probability Visualisation ####

missingness_comparison %>%

    pivot_longer(
        cols = -Variable,
        names_to = "Method",
        values_to = "Missingness"
    ) %>%

    ggplot(
        aes(
            x = Variable,
            y = Missingness,
            fill = Method
        )
    ) +

    geom_col(
        position = "dodge"
    ) +

    scale_y_continuous(
        labels = scales::label_percent()
    ) +

    labs(
        title = "Original and Synthetic Missingness",
        x = NULL,
        y = "Missingness probability",
        fill = "Method"
    ) +

    theme_minimal()

###### 8.173. Selective Missingness Generation ####

selective_missingness_result =
    AnonymiseR:::.anon_generate_missingness(

        original = example_data,

        synthetic = complete_synthetic_data,

        variables = c(
            "income",
            "education"
        ),

        method = "joint",

        seed = 123
    )

selective_missingness_result$diagnostics

###### 8.174. Disabled Missingness Generation ####

disabled_missingness_result =
    AnonymiseR:::.anon_generate_missingness(
        original = example_data,
        synthetic = complete_synthetic_data,
        method = "none"
    )

identical(
    disabled_missingness_result$data,
    complete_synthetic_data
)

###### 8.175. Joint Missingness Fallback ####

fallback_missingness_result =
    AnonymiseR:::.anon_generate_missingness(

        original = example_data,

        synthetic = complete_synthetic_data,

        method = "joint",

        seed = 123,

        config =
            AnonymiseR:::.anon_missing_generation_config(
                min_pattern_count = 2000
            )
    )

fallback_missingness_result$method_requested

fallback_missingness_result$method_used

fallback_missingness_result$fallback

fallback_missingness_result$fallback_reason

###### 8.176. Missingness Generation Privacy Diagnostics ####

joint_missingness_result$privacy

joint_missingness_result$generation


###### 8.177. Conditional Missingness Configuration ####

conditional_missingness_config =
    AnonymiseR:::.anon_missing_conditional_config(
        min_complete = 50,
        min_cell = 5,
        min_bic_improvement = 2
    )

conditional_missingness_config


###### 8.178. Generate Conditionally Missing Data ####

set.seed(123)

conditional_missingness_data =
    example_data

income_missing_probability =
    ifelse(
        conditional_missingness_data$age < 40,
        0.10,
        0.40
    )

income_missing_indicator =
    rbinom(
        n = nrow(conditional_missingness_data),
        size = 1,
        prob = income_missing_probability
    ) == 1

conditional_missingness_data$income[
    income_missing_indicator
] = NA


###### 8.179. Conditional Missingness Probability Inspection ####

conditional_missingness_data %>%

    mutate(
        age_group =
            ifelse(
                age < 40,
                "Younger",
                "Older"
            )
    ) %>%

    group_by(age_group) %>%

    summarise(
        missing_rate =
            mean(is.na(income)),

        .groups = "drop"
    )


###### 8.180. Conditional Predictor Specification ####

missingness_predictors = list(

    income = c(
        "age",
        "employed",
        "gender"
    )
)

missingness_predictors


###### 8.181. Conditional Missingness Model Fitting ####

conditional_missingness_model =
    AnonymiseR:::.anon_fit_conditional_missingness(
        data = conditional_missingness_data,
        variables = "income",
        predictors = missingness_predictors
    )

conditional_missingness_model


###### 8.182. Selected Missingness Predictor ####

conditional_missingness_model$models$income$predictor

conditional_missingness_model$models$income$coefficients

conditional_missingness_model$models$income$bic_improvement


###### 8.183. Conditional Missingness Predictions ####

selected_missingness_predictor =
    conditional_missingness_model$models$income$predictor

if (!is.null(selected_missingness_predictor)) {

    conditional_probabilities =
        AnonymiseR:::.anon_missing_conditional_predict(

            model =
                conditional_missingness_model$models$income,

            x =
                complete_synthetic_data[[selected_missingness_predictor]]
        )

    summary(
        conditional_probabilities
    )
}


###### 8.184. Conditional Synthetic Missingness Generation ####

conditional_missingness_result =
    AnonymiseR:::.anon_generate_missingness_complete(
        original = conditional_missingness_data,
        synthetic = complete_synthetic_data,
        variables = "income",
        method = "conditional",
        predictors = missingness_predictors,
        seed = 123
    )

head(
    conditional_missingness_result$data
)


###### 8.185. Conditional Missingness Diagnostics ####

conditional_missingness_result$diagnostics

conditional_missingness_result$conditional_diagnostics

conditional_missingness_result$summary


###### 8.186. Conditional Missingness Probability Comparison ####

conditional_missingness_result$data %>%

    mutate(
        age_group =
            ifelse(
                age < 40,
                "Younger",
                "Older"
            )
    ) %>%

    group_by(age_group) %>%

    summarise(
        missing_rate =
            mean(is.na(income)),

        .groups = "drop"
    )


###### 8.187. Compare Independent and Conditional Missingness ####

comparison_independent_missingness =
    AnonymiseR:::.anon_generate_missingness_complete(
        original = conditional_missingness_data,
        synthetic = complete_synthetic_data,
        variables = "income",
        method = "independent",
        seed = 123
    )

missingness_method_comparison =

    bind_rows(

        conditional_missingness_data %>%
            mutate(Method = "Original"),

        comparison_independent_missingness$data %>%
            mutate(Method = "Independent"),

        conditional_missingness_result$data %>%
            mutate(Method = "Conditional")
    ) %>%

    mutate(
        age_group =
            ifelse(
                age < 40,
                "Younger",
                "Older"
            )
    ) %>%

    group_by(
        Method,
        age_group
    ) %>%

    summarise(

        missing_rate =
            mean(is.na(income)),

        .groups = "drop"
    )

missingness_method_comparison


###### 8.188. Conditional Missingness Visualisation ####

ggplot(

    missingness_method_comparison,

    aes(
        x = age_group,
        y = missing_rate,
        fill = Method
    )
) +

    geom_col(
        position = "dodge"
    ) +

    scale_y_continuous(
        labels = scales::label_percent()
    ) +

    labs(
        title = "Independent and Conditional Missingness",
        x = "Age group",
        y = "Missingness probability",
        fill = "Method"
    ) +

    theme_minimal()


###### 8.189. Compositional Missingness Example ####

composition_missingness_data =
    expenditure_shares

composition_missingness_data$housing[
    1:100
] = NA

composition_missingness_groups =
    list(

        expenditure = c(
            "housing",
            "food",
            "transport",
            "other"
        )
    )


###### 8.190. Synchronized Compositional Missingness ####

composition_missingness_result =
    AnonymiseR:::.anon_generate_missingness_complete(
        original = composition_missingness_data,
        synthetic = expenditure_shares,
        method = "joint",
        groups = composition_missingness_groups,
        seed = 123
    )

head(
    composition_missingness_result$data
)

composition_missingness_result$group_diagnostics


###### 8.191. Compositional Total Constraint Reassessment ####

composition_missingness_constraints =

    list(

        expenditure_total = list(

            type = "sum",

            components = c(
                "housing",
                "food",
                "transport",
                "other"
            ),

            total = 1
        )
    )

composition_constraint_assessment =
    AnonymiseR:::.anon_missing_generation_reassess_constraints(

        before =
            expenditure_shares,

        after =
            composition_missingness_result$data,

        rules =
            composition_missingness_constraints
    )

composition_constraint_assessment$status

composition_constraint_assessment$after$summary


###### 8.192. Independent Missingness Dependence Utility ####

independent_missingness_dependence =
    AnonymiseR:::.anon_assess_missingness_dependence(

        original =
            example_data,

        synthetic =
            independent_missingness_result$data
    )

independent_missingness_dependence$summary


###### 8.193. Joint Missingness Dependence Utility ####

joint_missingness_dependence =
    AnonymiseR:::.anon_assess_missingness_dependence(

        original =
            example_data,

        synthetic =
            joint_missingness_result$data
    )

joint_missingness_dependence$summary


###### 8.194. Comparison of Missingness Dependence Utility ####

missingness_dependence_comparison =

    data.frame(

        Method = c(
            "Independent",
            "Joint"
        ),

        Phi_MAE = c(

            independent_missingness_dependence$
                summary$mean_absolute_phi_difference,

            joint_missingness_dependence$
                summary$mean_absolute_phi_difference
        ),

        Joint_Missingness_MAE = c(

            independent_missingness_dependence$
                summary$mean_absolute_joint_difference,

            joint_missingness_dependence$
                summary$mean_absolute_joint_difference
        )
    )

missingness_dependence_comparison


###### 8.195. Complete Missingness Generation with Constraints ####

complete_missingness_result =
    AnonymiseR:::.anon_generate_missingness_complete(

        original =
            conditional_missingness_data,

        synthetic =
            complete_synthetic_data,

        method =
            "conditional",

        predictors =
            missingness_predictors,

        constraints = list(

            age = list(
                min = 18,
                max = 80
            ),

            income = list(
                min = 0
            )
        ),

        seed = 123
    )

complete_missingness_result$constraint_assessment$status

complete_missingness_result$constraint_assessment$after$summary


###### 8.196. Complete Missingness Generation Diagnostics ####

complete_missingness_result$diagnostics

complete_missingness_result$conditional_diagnostics

complete_missingness_result$dependence_utility$summary

complete_missingness_result$summary


###### 8.197. Complete Missingness Generation Privacy Diagnostics ####

complete_missingness_result$generation

complete_missingness_result$privacy


###### 8.198. Public Independent Synthetic Generation ####

public_independent =
    anonymise(
        data = example_data[
            ,
            setdiff(
                names(example_data),
                "id"
            )
        ],

        n = 500,

        method = "independent",

        generate = TRUE,

        seed = 123,

        warn = FALSE
    )

public_independent$generation$status

public_independent$generation$diagnostics

head(public_independent$data)


###### 8.199. Public Automatic Synthetic Generation ####

public_automatic =
    anonymise(
        data = example_data[
            ,
            setdiff(
                names(example_data),
                "id"
            )
        ],

        n = 500,

        method = "auto",

        generate = TRUE,

        seed = 123,

        warn = FALSE
    )

public_automatic$generation$requested_method

public_automatic$generation$actual_method

head(public_automatic$data)


###### 8.200. Public Generation with Protected Identifiers ####

public_identifier =
    anonymise(
        data = example_data,

        n = 500,

        method = "auto",

        generate = TRUE,

        seed = 123,

        warn = FALSE
    )

public_identifier$generation$status

public_identifier$generation$diagnostics$omitted


###### 8.201. Public Compositional Generation ####

public_compositional =
    anonymise(
        data = example_data_extended,

        n = 500,

        method = "independent",

        generate = TRUE,

        compositions = list(
            expenditure = c(
                "housing",
                "food",
                "transport",
                "other"
            )
        ),

        seed = 123,

        warn = FALSE
    )

public_compositional$generation$status

summary(
    rowSums(
        public_compositional$data[
            ,
            c(
                "housing",
                "food",
                "transport",
                "other"
            )
        ]
    )
)


###### 8.202. Public Generation Privacy Status ####

public_automatic$metadata

public_automatic$privacy$assessment_complete

public_automatic$utility$assessment_complete

public_automatic$metadata$export_eligible


###### 8.203. Public Generation Tests ####

devtools::test(
    filter = "anonymise"
)


###### 8.204. Public Generation Execution ####

result_20a2 = anonymise(

    data = data.frame(

        age = rep(20:49, each = 2),

        income = seq(
            20000,
            80000,
            length.out = 60
        )

    ),

    n = 100,

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

head(result_20a2$data)

result_20a2$generation$status


###### 8.205. Generation Execution Diagnostics ####

result_20a2$generation$diagnostics$execution


###### 8.206. Generation Method Reconciliation ####

execution_20a2 =
    result_20a2$generation$diagnostics$execution

execution_20a2$requested_method

execution_20a2$attempted_method

execution_20a2$executed_method


###### 8.207. Generation Sample Size Reconciliation ####

execution_20a2$n_requested

execution_20a2$n_returned


###### 8.208. Generation Variable Coverage ####

execution_20a2$p_requested

execution_20a2$p_returned

execution_20a2$variable_coverage


###### 8.209. Generation Output Integrity ####

execution_20a2$output_valid

execution_20a2$output_complete

execution_20a2$output_discarded

execution_20a2$integrity

###### 8.210. Mixed Statistical Variable Types ####

data_20a3 = data.frame(

    id = 1:60,

    age = rep(20:49, each = 2),

    income = seq(
        20000,
        80000,
        length.out = 60
    ),

    children = rep(
        0:3,
        length.out = 60
    ),

    employed = rep(
        c(TRUE, FALSE),
        length.out = 60
    ),

    share = rep(

        seq(
            0.1,
            0.9,
            length.out = 20
        ),

        each = 3

    ),

    education = ordered(

        rep(
            c("Low", "Medium", "High"),
            length.out = 60
        ),

        levels = c(
            "Low",
            "Medium",
            "High"
        )

    ),

    interview_date = as.Date(

        rep(0:29, each = 2),

        origin = "2020-01-01"

    ),

    constant_value = rep(7.5, 60),

    missing_value = rep(NA_real_, 60)

)

str(data_20a3)


###### 8.211. Automatic Public Type Planning ####

type_plan_20a3 =

    AnonymiseR:::.anon_create_public_type_plan(

        data = data_20a3

    )

type_plan_20a3$variables

type_plan_20a3$summary


###### 8.212. Manual Statistical Type Overrides ####

manual_plan_20a3 =

    AnonymiseR:::.anon_create_public_type_plan(

        data = data_20a3,

        types = list(

            id = "identifier",

            age = "discrete",

            children = "count",

            share = "proportion"

        )

    )

manual_plan_20a3$variables


###### 8.213. Generation Eligibility ####

manual_plan_20a3$eligible

manual_plan_20a3$ineligible

manual_plan_20a3$identifiers

manual_plan_20a3$potential_identifiers


###### 8.214. Public Mixed-Type Generation ####

result_20a3 = anonymise(

    data = data_20a3,

    n = 100,

    types = list(

        id = "identifier",

        children = "count",

        share = "proportion"

    ),

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

head(result_20a3$data)

str(result_20a3$data)


###### 8.215. Public Type Integration Diagnostics ####

result_20a3$generation$diagnostics$type_integration

result_20a3$generation$diagnostics$type_integration$variables


###### 8.216. Actual Generation Coverage ####

result_20a3$generation$diagnostics$execution

result_20a3$generation$diagnostics$type_integration$summary


###### 8.217. Identifier Protection ####

result_20a3$generation$diagnostics$type_integration$identifiers

result_20a3$generation$diagnostics$type_integration$
    identifier_protection_satisfied

"id" %in% names(result_20a3$data)


###### 8.218. Automatic Public Distribution Selection ####

result_20a4_auto = anonymise(

    data = example_data,

    n = 500,

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

result_20a4_auto$generation$diagnostics$
    distribution_selection


###### 8.219. Explicit Numerical Distribution Selection ####

result_20a4 = anonymise(

    data = example_data,

    n = 500,

    types = list(

        children = "count"

    ),

    methods = list(

        income = "lognormal",

        height = "normal",

        children = "poisson"

    ),

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

head(result_20a4$data)


###### 8.220. Distribution Selection Diagnostics ####

distribution_diagnostics_20a4 =

    result_20a4$generation$diagnostics$
        distribution_selection

distribution_diagnostics_20a4$variables

distribution_diagnostics_20a4$summary


###### 8.221. Automatic Distribution Fitting Diagnostics ####

distribution_diagnostics_20a4$reference_fitting


###### 8.222. Distribution Fallback Configuration ####

result_20a4_fallback = anonymise(

    data = example_data,

    n = 500,

    types = list(

        children = "count"

    ),

    methods = list(

        children = list(

            method = "normal",

            fallback = "auto"

        )

    ),

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

result_20a4_fallback$generation$diagnostics$
    distribution_selection


###### 8.223. Public Bayesian Categorical Generation ####

result_20a5 = anonymise(

    data = example_data,

    n = 500,

    methods = list(

        gender = list(

            method = "dirichlet",

            alpha = 1

        ),

        education = list(

            method = "dirichlet",

            prior = 2

        ),

        employed = list(

            method = "beta_bernoulli",

            prior = c(1, 1)

        )

    ),

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

head(result_20a5$data)

str(result_20a5$data)


###### 8.224. Bayesian Categorical Generation Diagnostics ####

categorical_diagnostics_20a5 =

    result_20a5$generation$diagnostics$
        categorical_generation

categorical_diagnostics_20a5$variables

categorical_diagnostics_20a5$summary


###### 8.225. Posterior Probability Generation ####

result_20a5_posterior = anonymise(

    data = example_data,

    n = 500,

    methods = list(

        gender = list(

            method = "dirichlet",

            prior = 1,

            probabilities = "posterior_mean"

        )

    ),

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

result_20a5_posterior$generation$diagnostics$
    categorical_generation


###### 8.226. Mixed Numerical and Bayesian Generation ####

result_20a5_mixed = anonymise(

    data = example_data,

    n = 500,

    methods = list(

        income = "lognormal",

        height = "normal",

        children = "poisson",

        gender = "dirichlet",

        education = "dirichlet",

        employed = "beta_bernoulli"

    ),

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

result_20a5_mixed$generation$diagnostics$
    distribution_selection

result_20a5_mixed$generation$diagnostics$
    categorical_generation


###### 8.227. Categorical Class Preservation ####

str(result_20a5$data$gender)

str(result_20a5$data$education)

str(result_20a5$data$employed)


###### 8.228. Public Compositional Example Data ####

shares_20a6 = data.frame(

    AnonymiseR:::.anon_dirichlet_draw(

        n = 500,

        alpha = c(4, 3, 2, 1),

        seed = 123

    )

)

names(shares_20a6) = c(

    "housing",

    "food",

    "transport",

    "other"

)

head(shares_20a6)


###### 8.229. Public Compositional Generation ####

result_20a6 = anonymise(

    data = shares_20a6,

    n = 1000,

    compositions = list(

        expenditure = names(shares_20a6)

    ),

    totals = 1,

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

head(result_20a6$data)


###### 8.230. Public Composition Diagnostics ####

composition_diagnostics_20a6 =

    result_20a6$generation$diagnostics$
        composition_generation

composition_diagnostics_20a6$summary

composition_diagnostics_20a6$groups

composition_diagnostics_20a6$counts


###### 8.231. Composition Total Validation ####

summary(

    rowSums(result_20a6$data)

)

all(

    abs(rowSums(result_20a6$data) - 1) < 1e-8

)


###### 8.232. Percentage Composition Generation ####

result_20a6_percent = anonymise(

    data = shares_20a6 * 100,

    n = 1000,

    compositions = list(

        expenditure = names(shares_20a6)

    ),

    totals = 100,

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

summary(

    rowSums(result_20a6_percent$data)

)


###### 8.233. Boundary Composition Protection ####

boundary_20a6 = rbind(

    shares_20a6,

    data.frame(

        housing = 0,

        food = 0.5,

        transport = 0.3,

        other = 0.2

    )

)

result_20a6_boundary = anonymise(

    data = boundary_20a6,

    n = 1000,

    compositions = list(

        expenditure = names(boundary_20a6)

    ),

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

result_20a6_boundary$generation$diagnostics$
    composition_generation


###### 8.234. Public Multivariate Generation ####

public_multivariate_result = anonymise(

    data = dependent_data,

    n = 1000,

    method = "conditional",

    generate = TRUE,

    seed = 123

)

public_multivariate_result$generation$multivariate


###### 8.235. Public Dependence Modelling Diagnostics ####

public_multivariate_result$generation$diagnostics$
    multivariate_generation


###### 8.236. Public Dependence Preservation Assessment ####

public_dependence_assessment =

    public_multivariate_result$generation$diagnostics$
        dependence_generation

public_dependence_assessment$status

public_dependence_assessment$summary

public_dependence_assessment$comparison


###### 8.237. Independent and Multivariate Generation Comparison ####

public_independent_result = anonymise(

    data = dependent_data,

    n = 1000,

    method = "independent",

    generate = TRUE,

    seed = 123

)

data.frame(

    Dataset = c(

        "Original",

        "Independent",

        "Multivariate"

    ),

    Correlation = c(

        cor(

            dependent_data$income,

            dependent_data$height

        ),

        cor(

            public_independent_result$data$income,

            public_independent_result$data$height

        ),

        cor(

            public_multivariate_result$data$income,

            public_multivariate_result$data$height

        )

    )

)


###### 8.238. Automated Public Multivariate Generation Tests ####

devtools::test(
    filter = "^public-generation$"
)

devtools::test(
    filter = "^anonymise$"
)


###### 8.239. Explicit Public Generation Reproducibility ####

reproducible_first = anonymise(

    data = dependent_data,

    n = 1000,

    method = "conditional",

    generate = TRUE,

    seed = 123

)

reproducible_second = anonymise(

    data = dependent_data,

    n = 1000,

    method = "conditional",

    generate = TRUE,

    seed = 123

)

identical(

    reproducible_first$data,

    reproducible_second$data

)


###### 8.240. Different Generation Seeds ####

reproducible_third = anonymise(

    data = dependent_data,

    n = 1000,

    method = "conditional",

    generate = TRUE,

    seed = 456

)

identical(

    reproducible_first$data,

    reproducible_third$data

)


###### 8.241. Caller Random State Preservation ####

set.seed(789)

original_rng_state = .Random.seed

rng_preservation_result = anonymise(

    data = dependent_data,

    n = 500,

    method = "conditional",

    generate = TRUE,

    seed = 123

)

identical(

    .Random.seed,

    original_rng_state

)


###### 8.242. Public Reproducibility Diagnostics ####

reproducible_first$generation$diagnostics$
    reproducibility


###### 8.243. Generation Without Explicit Seeds ####

ambient_generation = anonymise(

    data = dependent_data,

    n = 500,

    method = "conditional",

    generate = TRUE,

    seed = NULL

)

ambient_generation$generation$diagnostics$
    reproducibility


###### 8.244. Automated Public Reproducibility Tests ####

devtools::test(
    filter = "^public-generation$"
)

devtools::test(
    filter = "^anonymise$"
)


###### 8.245. Public Synthetic Dataset Assembly ####

assembled_result = anonymise(

    data = dependent_data,

    n = 1000,

    method = "conditional",

    generate = TRUE,

    seed = 123

)

str(assembled_result$data)

dim(assembled_result$data)

names(assembled_result$data)


###### 8.246. Dataset Assembly Diagnostics ####

assembly_diagnostics = assembled_result$generation$
    diagnostics$dataset_assembly

assembly_diagnostics


###### 8.247. Generated Column Classes ####

assembly_diagnostics$columns


###### 8.248. Dataset Structural Comparison ####

data.frame(

    Source_Class = vapply(

        dependent_data,

        function(x) {

            paste(class(x), collapse = "/")

        },

        character(1)

    ),

    Synthetic_Class = vapply(

        assembled_result$data,

        function(x) {

            paste(class(x), collapse = "/")

        },

        character(1)

    )

)


###### 8.249. Synthetic Row Names ####

head(
    rownames(assembled_result$data)
)


###### 8.250. Automated Synthetic Dataset Assembly Tests ####

devtools::test(
    filter = "^public-generation$"
)

devtools::test(
    filter = "^anonymise$"
)


###### 8.251. Public Generation Completion Metadata ####

metadata_result = anonymise(

    data = dependent_data,

    n = 1000,

    method = "conditional",

    generate = TRUE,

    seed = 123

)

metadata_result$metadata


###### 8.252. Complete Generation Diagnostics ####

completion_metadata = metadata_result$generation$
    diagnostics$completion

completion_metadata


###### 8.253. Requested and Actual Generation Models ####

completion_metadata$variables


###### 8.254. Generated Dataset Dimensions ####

data.frame(

    Dimension = c(

        "Observations",

        "Variables"

    ),

    Requested = c(

        completion_metadata$n_requested,

        completion_metadata$p_requested

    ),

    Returned = c(

        completion_metadata$n_returned,

        completion_metadata$p_returned

    )

)


###### 8.255. Generation Dependency Components ####

completion_metadata$dependence_components


###### 8.256. Generation and Privacy Status ####

list(

    generation_complete =

        metadata_result$metadata$generation_complete,

    utility_assessment_complete =

        metadata_result$metadata$utility_assessment_complete,

    privacy_assessment_complete =

        metadata_result$metadata$privacy_assessment_complete,

    export_eligible =

        metadata_result$metadata$export_eligible

)


###### 8.257. Automated Public Generation Metadata Tests ####

devtools::test(
    filter = "^public-generation$"
)

devtools::test(
    filter = "^anonymise$"
)


###### 8.258. Complete Public Generation Workflow ####

complete_public_result = anonymise(

    data = dependent_data_extended,

    n = 1000,

    method = "auto",

    compositions = list(

        expenditure = c(

            "housing",

            "food",

            "transport",

            "other"

        )

    ),

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

complete_public_result


###### 8.259. Complete Synthetic Dataset ####

head(complete_public_result$data)

str(complete_public_result$data)

dim(complete_public_result$data)


###### 8.260. Generation Workflow Diagnostics ####

workflow_diagnostics = list(

    Execution = complete_public_result$generation$
        diagnostics$execution,

    Assembly = complete_public_result$generation$
        diagnostics$dataset_assembly,

    Reproducibility = complete_public_result$generation$
        diagnostics$reproducibility,

    Completion = complete_public_result$generation$
        diagnostics$completion

)

workflow_diagnostics


###### 8.261. Generation Workflow Status ####

data.frame(

    Component = c(

        "Generation",

        "Execution",

        "Assembly",

        "Completion",

        "Public Metadata"

    ),

    Status = c(

        complete_public_result$generation$status,

        workflow_diagnostics$Execution$status,

        workflow_diagnostics$Assembly$status,

        workflow_diagnostics$Completion$status,

        complete_public_result$metadata$status

    )

)


###### 8.262. Final Stage 20A Privacy Boundaries ####

list(

    Synthetic_Data_Generated =

        complete_public_result$metadata$
            generation_complete,

    Original_Records_Retained =

        workflow_diagnostics$Completion$
            original_records_retained,

    Fitted_Models_Retained =

        workflow_diagnostics$Completion$
            fitted_models_retained,

    Utility_Assessment_Complete =

        complete_public_result$metadata$
            utility_assessment_complete,

    Privacy_Assessment_Complete =

        complete_public_result$metadata$
            privacy_assessment_complete,

    Export_Eligible =

        complete_public_result$metadata$
            export_eligible

)


###### 8.263. Automated Public Generation Integration Tests ####

devtools::test(
    filter = "^public-generation$"
)

devtools::test(
    filter = "^anonymise$"
)


###### 8.264. Complete Stage 20A Validation ####

devtools::document()

devtools::load_all()

devtools::test()


###### 8.265. Public Variable Exclusion ####

excluded_result = anonymise(

    data = example_data,

    exclude = "id",

    n = 250,

    method = "independent",

    generate = TRUE,

    seed = 123

)

head(excluded_result$data)

names(excluded_result$data)


###### 8.266. Explicit Public Variable Selection ####

selected_result = anonymise(

    data = example_data,

    variables = c(

        "income",

        "height"

    ),

    exclude = setdiff(

        names(example_data),

        c("income", "height")

    ),

    n = 250,

    method = "copula",

    generate = TRUE,

    seed = 123

)

head(selected_result$data)


###### 8.267. Explicit Public Variable Preservation ####

preserved_result = anonymise(

    data = example_data,

    preserve = c(

        "country",

        "year"

    ),

    exclude = "id",

    n = 250,

    method = "independent",

    generate = TRUE,

    seed = 123

)

head(preserved_result$data)


###### 8.268. Selective Generation Diagnostics ####

preserved_result$generation$diagnostics$
    selection_integration


###### 8.269. Selective Variable Metadata ####

preserved_result$generation$diagnostics$
    selection_integration$variables


###### 8.270. Fully and Partially Synthetic Output ####

data.frame(

    Dataset = c(

        "Fully Synthetic",

        "Partially Synthetic"

    ),

    Synthetic_Variables = c(

        excluded_result$metadata$p_synthetic,

        preserved_result$metadata$p_synthetic

    ),

    Preserved_Variables = c(

        excluded_result$metadata$p_preserved,

        preserved_result$metadata$p_preserved

    ),

    Original_Values_Retained = c(

        excluded_result$metadata$original_values_retained,

        preserved_result$metadata$original_values_retained

    )

)


###### 8.271. Automated Selective Generation Tests ####

devtools::test(
    filter = "^public-generation$"
)

devtools::test(
    filter = "^anonymise$"
)


###### 8.272. Public Preserved Variable Alignment ####

aligned_result = anonymise(

    data = example_data,

    preserve = c(

        "country",

        "year"

    ),

    exclude = "id",

    n = 250,

    method = "independent",

    generate = TRUE,

    seed = 123

)

head(aligned_result$data)


###### 8.273. Preserved Alignment Diagnostics ####

alignment_diagnostics = aligned_result$generation$
    diagnostics$preserved_alignment

alignment_diagnostics


###### 8.274. Preserved Column Verification ####

alignment_diagnostics$columns


###### 8.275. Preserved Observation Sampling ####

data.frame(

    Original_Observations =

        alignment_diagnostics$n_original,

    Requested_Observations =

        alignment_diagnostics$n_requested,

    Sampled_Observations =

        alignment_diagnostics$n_sampled,

    Unique_Source_Observations =

        alignment_diagnostics$n_unique_source_rows,

    Sampling_Fraction =

        alignment_diagnostics$sampling_fraction,

    Replacement =

        alignment_diagnostics$replacement

)


###### 8.276. Original and Preserved Variable Distributions ####

original_distribution = prop.table(

    table(

        example_data$country,

        example_data$year,

        useNA = "ifany"

    )

)

preserved_distribution = prop.table(

    table(

        aligned_result$data$country,

        aligned_result$data$year,

        useNA = "ifany"

    )

)

original_distribution

preserved_distribution


###### 8.277. Preservation Disclosure Boundaries ####

list(

    Values_Verified =

        aligned_result$metadata$
            preserved_values_verified,

    Relationships_Aligned =

        aligned_result$metadata$
            preserved_relationships_aligned,

    Missingness_Verified =

        aligned_result$metadata$
            preserved_missingness_verified,

    Linkage_Possible =

        aligned_result$metadata$
            preservation_linkage_possible,

    Source_Indices_Retained =

        alignment_diagnostics$
            source_row_indices_retained,

    Export_Eligible =

        aligned_result$metadata$
            export_eligible

)


###### 8.278. Automated Preserved Variable Alignment Tests ####

devtools::test(
    filter = "^public-generation$"
)

devtools::test(
    filter = "^anonymise$"
)


###### 8.279. Conditional Generation with Preserved Variables ####

conditional_preserved_result = anonymise(

    data = dependent_data,

    preserve = "height",

    n = 500,

    method = "conditional",

    generate = TRUE,

    seed = 123

)

head(conditional_preserved_result$data)


###### 8.280. Independent Preserved Variable Benchmark ####

independent_preserved_result = anonymise(

    data = dependent_data,

    preserve = "height",

    n = 500,

    method = "independent",

    generate = TRUE,

    seed = 123

)


###### 8.281. Preserved Observation Consistency ####

identical(

    conditional_preserved_result$data$height,

    independent_preserved_result$data$height

)


###### 8.282. Cross-Component Dependence Comparison ####

data.frame(

    Dataset = c(

        "Original",

        "Independent",

        "Conditional"

    ),

    Correlation = c(

        cor(

            dependent_data$height,

            dependent_data$income

        ),

        cor(

            independent_preserved_result$data$height,

            independent_preserved_result$data$income

        ),

        cor(

            conditional_preserved_result$data$height,

            conditional_preserved_result$data$income

        )

    )

)


###### 8.283. Preserved Conditioning Diagnostics ####

conditioning_diagnostics =

    conditional_preserved_result$generation$
        diagnostics$preserved_conditioning

conditioning_diagnostics


###### 8.284. Conditional Predictor Information ####

conditioning_diagnostics$predictors


###### 8.285. Conditional Generation Variable Information ####

conditioning_diagnostics$variables


###### 8.286. Partially Synthetic Dependence Assessment ####

conditioning_diagnostics$dependence_assessment


###### 8.287. Automated Preserved Conditional Generation Tests ####

devtools::test(
    filter = "^public-generation$"
)

devtools::test(
    filter = "^anonymise$"
)


###### 8.288. Public Variable Transformation Data ####

transformation_data = data.frame(

    income = rep(
        seq(20000.5, 80000.5, length.out = 60),
        5
    ),

    height = rep(
        seq(150.1, 190.1, length.out = 60),
        5
    ),

    gender = factor(
        rep(c("A", "B"), 150)
    ),

    education = ordered(
        rep(c("low", "medium", "high"), 100),
        levels = c("low", "medium", "high")
    ),

    children = rep(
        0:4,
        60
    )

)


###### 8.289. Public Variable Generalisation ####

result_generalise = anonymise(

    data = transformation_data,

    variables = setdiff(
        names(transformation_data),
        "income"
    ),

    transform = list(

        income = list(

            method = "generalise",

            width = 5000

        )

    ),

    n = 150,

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

head(result_generalise$data)

result_generalise$generation$diagnostics$transformation

result_generalise$metadata


###### 8.290. Multiple Public Transformations ####

result_transformations = anonymise(

    data = transformation_data,

    variables = c(
        "gender",
        "children"
    ),

    transform = list(

        income = list(

            method = "round",

            digits = -3

        ),

        height = list(

            method = "clip",

            lower = 160,

            upper = 180

        ),

        education = "redact"

    ),

    n = 150,

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

head(result_transformations$data)

result_transformations$generation$diagnostics$transformation

result_transformations$generation$diagnostics$selection_integration

result_transformations$metadata


###### 8.291. Preserved and Transformed Variable Alignment ####

transformation_data$year = ifelse(

    transformation_data$gender == "A",

    2021L,

    2026L

)

result_transformed_alignment = anonymise(

    data = transformation_data,

    variables = c(
        "income",
        "height",
        "education",
        "children"
    ),

    preserve = "gender",

    transform = list(

        year = list(

            method = "generalise",

            width = 5

        )

    ),

    n = 150,

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

head(result_transformed_alignment$data)

table(

    result_transformed_alignment$data$gender,

    result_transformed_alignment$data$year

)

result_transformed_alignment$generation$diagnostics$preserved_alignment

result_transformed_alignment$generation$diagnostics$transformation

result_transformed_alignment$metadata


###### 8.292. Transformation Disclosure Metadata ####

result_transformations$metadata[

    c(

        "p_synthetic",

        "p_preserved",

        "p_transformed",

        "fully_synthetic_generated",

        "partially_synthetic_generated",

        "original_values_retained",

        "original_derived_values_retained",

        "original_information_retained",

        "transformation_disclosure_assessment_required",

        "transformation_privacy_verified",

        "export_eligible"

    )

]

result_transformations$generation$diagnostics$
    transformation$privacy_warning


###### 8.293. Identifier and Text Protection Data ####

protection_data = data.frame(

    id = paste0(
        "SYN-",
        seq_len(300)
    ),

    income = rep(
        seq(20000.5, 80000.5, length.out = 60),
        5
    ),

    height = rep(
        seq(150.1, 190.1, length.out = 60),
        5
    ),

    gender = factor(
        rep(c("A", "B"), 150)
    ),

    notes = paste(
        "Private observation",
        seq_len(300)
    )

)


###### 8.294. Synthetic Identifier Protection ####

result_synthetic_id = anonymise(

    data = protection_data,

    variables = c(
        "income",
        "height",
        "gender",
        "notes"
    ),

    transform = list(

        id = "synthetic_id"

    ),

    types = list(

        id = "identifier"

    ),

    n = 150,

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

head(result_synthetic_id$data)

anyDuplicated(result_synthetic_id$data$id)

intersect(

    protection_data$id,

    result_synthetic_id$data$id

)

result_synthetic_id$generation$diagnostics$identifier_text_protection


###### 8.295. Combined Identifier and Text Protection ####

result_protection = anonymise(

    data = protection_data,

    variables = c(
        "income",
        "height",
        "gender"
    ),

    transform = list(

        id = "synthetic_id",

        notes = "text_placeholder"

    ),

    types = list(

        id = "identifier",

        notes = "text"

    ),

    n = 500,

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

head(result_protection$data)

nrow(result_protection$data)

anyDuplicated(result_protection$data$id)

unique(result_protection$data$notes)

intersect(

    protection_data$id,

    result_protection$data$id

)

intersect(

    protection_data$notes,

    result_protection$data$notes

)

result_protection$generation$diagnostics$identifier_text_protection


###### 8.296. Identifier and Text Protection Metadata ####

result_protection$metadata[

    c(

        "p_synthetic",

        "p_preserved",

        "p_transformed",

        "p_replaced",

        "p_original_derived",

        "synthetic_identifier_variables",

        "text_placeholder_variables",

        "original_information_retained",

        "replacement_collision_checked",

        "original_replacement_values_reproduced",

        "replacement_disclosure_assessment_required",

        "replacement_privacy_verified",

        "export_eligible"

    )

]


###### 8.297. Public Missingness Generation Data ####

missingness_data = data.frame(

    income = rep(
        seq(20000.5, 80000.5, length.out = 60),
        5
    ),

    height = rep(
        seq(150.1, 190.1, length.out = 60),
        5
    ),

    gender = factor(
        rep(c("A", "B"), 150)
    )

)

missingness_data$income[1:90] = NA_real_

missingness_data$height[1:90] = NA_real_

colMeans(is.na(missingness_data))


###### 8.298. Independent Public Missingness Generation ####

result_missing_independent = anonymise(

    data = missingness_data,

    n = 1000,

    method = "independent",

    missing_method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

colMeans(is.na(result_missing_independent$data))

result_missing_independent$generation$diagnostics$missing_generation


###### 8.299. Joint Public Missingness Generation ####

result_missing_joint = anonymise(

    data = missingness_data,

    n = 1000,

    method = "independent",

    missing_method = "joint",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

colMeans(is.na(result_missing_joint$data))

table(

    is.na(result_missing_joint$data$income),

    is.na(result_missing_joint$data$height)

)

result_missing_joint$generation$diagnostics$missing_generation


###### 8.300. Conditional Public Missingness Generation ####

result_missing_conditional = anonymise(

    data = missingness_data,

    n = 1000,

    method = "independent",

    missing_method = "conditional",

    missing_predictors = list(

        income = "gender",

        height = "gender"

    ),

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

result_missing_conditional$generation$diagnostics$missing_generation

result_missing_conditional$metadata


###### 8.301. Public Structural Constraint Data ####

constraint_data = data.frame(

    income = rep(
        seq(20000.5, 80000.5, length.out = 60),
        5
    ),

    capital_income = rep(
        seq(2000.5, 8000.5, length.out = 60),
        5
    ),

    children = rep(
        0:4,
        60
    ),

    employed = rep(
        c(TRUE, FALSE),
        150
    )

)

constraint_data$total_income =

    constraint_data$income +

    constraint_data$capital_income


###### 8.302. Public Variable-Specific Constraints ####

result_constraints = anonymise(

    data = constraint_data,

    n = 300,

    method = "independent",

    constraints = list(

        income = list(

            min = 30000,

            max = 60000

        ),

        children = list(

            min = 0,

            integer = TRUE

        )

    ),

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

summary(result_constraints$data)

result_constraints$generation$diagnostics$constraint_generation

result_constraints$metadata


###### 8.303. Public Accounting Identity Repair ####

result_accounting = anonymise(

    data = constraint_data,

    n = 300,

    method = "independent",

    constraint_rules = list(

        accounting_identity = list(

            type = "sum",

            components = c(
                "income",
                "capital_income"
            ),

            target = "total_income",

            repair = TRUE

        )

    ),

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

summary(

    result_accounting$data$total_income -

        result_accounting$data$income -

        result_accounting$data$capital_income

)

result_accounting$generation$diagnostics$constraint_generation


###### 8.304. Post-Missingness Constraint Reassessment ####

constraint_missing_data = constraint_data

constraint_missing_data$income[1:90] = NA_real_

result_constraint_missing = anonymise(

    data = constraint_missing_data,

    n = 300,

    method = "independent",

    missing_method = "joint",

    constraints = list(

        income = list(min = 0)

    ),

    constraint_config = list(

        missing = "ignore"

    ),

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

result_constraint_missing$generation$diagnostics$constraint_generation

result_constraint_missing$metadata


###### 8.305. Complete Final Dataset Structure ####

result_structure = anonymise(

    data = transformation_data,

    n = 150,

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

result_structure$generation$diagnostics$final_structure

result_structure$generation$diagnostics$final_structure$variables


###### 8.306. Selective Final Dataset Structure ####

result_selective_structure = anonymise(

    data = protection_data,

    variables = c(
        "income",
        "height"
    ),

    preserve = "gender",

    transform = list(

        id = "synthetic_id",

        notes = "text_placeholder"

    ),

    n = 150,

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

result_selective_structure$data

result_selective_structure$generation$diagnostics$final_structure

result_selective_structure$generation$diagnostics$
    final_structure$variables


###### 8.307. Partial Final Dataset Structure ####

result_partial_structure = anonymise(

    data = protection_data,

    types = list(

        id = "identifier",

        notes = "text"

    ),

    n = 150,

    method = "independent",

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

result_partial_structure$generation$status

result_partial_structure$generation$diagnostics$final_structure

result_partial_structure$metadata


###### 8.308. Final Structure Metadata ####

result_selective_structure$metadata[

    c(

        "final_structure_status",

        "final_structure_validated",

        "final_structure_complete",

        "final_sample_size_valid",

        "final_column_order_valid",

        "final_variable_structure_valid",

        "final_selection_valid",

        "final_exclusion_protection_satisfied",

        "final_preservation_verified",

        "final_transformation_verified",

        "final_replacement_verified",

        "final_compositional_structure_valid",

        "final_constraint_policy_satisfied",

        "generation_complete",

        "export_eligible"

    )

]


#### 9. Statistical Utility ####

###### 9.1. Statistical Utility Configuration ####

utility_config =
    AnonymiseR:::.anon_utility_config(
        quantiles = c(
            0.05,
            0.25,
            0.50,
            0.75,
            0.95
        )
    )

utility_config


###### 9.2. Statistical Utility Variable Selection ####

utility_variables =
    AnonymiseR:::.anon_utility_selection(
        original = example_data,
        synthetic = complete_synthetic_data
    )

utility_variables


###### 9.3. Numerical Statistical Utility ####

income_utility =
    AnonymiseR:::.anon_utility_compare_numeric(
        original = example_data$income,
        synthetic = complete_synthetic_data$income,
        variable = "income"
    )

income_utility$statistics

income_utility$standardised_mean_difference


###### 9.4. Categorical Statistical Utility ####

education_utility =
    AnonymiseR:::.anon_utility_compare_categorical(
        original = example_data$education,
        synthetic = complete_synthetic_data$education,
        variable = "education"
    )

education_utility$statistics


###### 9.5. Missingness Statistical Utility ####

income_missingness_utility =
    AnonymiseR:::.anon_utility_compare_missingness(

        original =
            example_data$income,

        synthetic =
            joint_missingness_result$data$income,

        variable =
            "income"
    )

income_missingness_utility


###### 9.6. Complete Univariate Statistical Utility Assessment ####

univariate_utility_result =
    AnonymiseR:::.anon_assess_univariate_utility(
        original = example_data,
        synthetic = joint_missingness_result$data
    )

univariate_utility_result$variables


###### 9.7. Numerical Utility Diagnostics ####

univariate_utility_result$numerical


###### 9.8. Categorical Utility Diagnostics ####

univariate_utility_result$categorical


###### 9.9. Missingness Utility Diagnostics ####

univariate_utility_result$missingness


###### 9.10. Complete Utility Summary ####

univariate_utility_result$summary

univariate_utility_result$counts

univariate_utility_result$omitted


###### 9.11. Standardised Mean Difference Visualisation ####

univariate_utility_result$variables %>%

    filter(
        family == "numeric",
        is.finite(
            standardised_mean_difference
        )
    ) %>%

    ggplot(

        aes(
            x = reorder(
                variable,
                standardised_mean_difference
            ),

            y =
                standardised_mean_difference
        )
    ) +

    geom_col(
        fill = "steelblue"
    ) +

    geom_hline(
        yintercept = 0,
        colour = "black"
    ) +

    coord_flip() +

    labs(
        title = "Standardised Mean Difference",
        subtitle = "Original and synthetic data comparison",
        x = NULL,
        y = "Standardised mean difference"
    ) +

    theme_minimal()


###### 9.12. Numerical Quantile Comparison ####

univariate_utility_result$numerical %>%

    filter(
        statistic == "quantile"
    ) %>%

    select(
        variable,
        probability,
        original,
        synthetic
    ) %>%

    pivot_longer(

        cols =
            c(original, synthetic),

        names_to =
            "Dataset",

        values_to =
            "Quantile"
    ) %>%

    ggplot(

        aes(
            x = probability,
            y = Quantile,
            colour = Dataset
        )
    ) +

    geom_line(
        linewidth = 1
    ) +

    geom_point() +

    facet_wrap(
        ~ variable,
        scales = "free_y"
    ) +

    labs(
        title = "Original and Synthetic Quantiles",
        x = "Probability",
        y = "Quantile value"
    ) +

    theme_minimal()


###### 9.13. Categorical Proportion Comparison ####

univariate_utility_result$categorical %>%

    filter(
        variable == "education"
    ) %>%

    select(
        category,
        original_proportion,
        synthetic_proportion
    ) %>%

    pivot_longer(

        cols =
            c(
                original_proportion,
                synthetic_proportion
            ),

        names_to =
            "Dataset",

        values_to =
            "Proportion"
    ) %>%

    ggplot(

        aes(
            x = category,
            y = Proportion,
            fill = Dataset
        )
    ) +

    geom_col(
        position = "dodge"
    ) +

    scale_y_continuous(
        labels = scales::label_percent()
    ) +

    labs(
        title = "Educational Attainment Distribution",
        x = NULL,
        y = "Proportion"
    ) +

    theme_minimal()


###### 9.14. Missingness Utility Visualisation ####

univariate_utility_result$missingness %>%

    select(
        variable,
        original_missing_rate,
        synthetic_missing_rate
    ) %>%

    pivot_longer(

        cols =
            c(
                original_missing_rate,
                synthetic_missing_rate
            ),

        names_to =
            "Dataset",

        values_to =
            "Missingness"
    ) %>%

    ggplot(

        aes(
            x = variable,
            y = Missingness,
            fill = Dataset
        )
    ) +

    geom_col(
        position = "dodge"
    ) +

    scale_y_continuous(
        labels = scales::label_percent()
    ) +

    coord_flip() +

    labs(
        title = "Statistical Utility of Missingness",
        x = NULL,
        y = "Missingness rate"
    ) +

    theme_minimal()


###### 9.15. Selective Statistical Utility Assessment ####

selective_utility_result =
    AnonymiseR:::.anon_assess_univariate_utility(

        original =
            example_data,

        synthetic =
            joint_missingness_result$data,

        variables =
            c(
                "income",
                "education",
                "age"
            )
    )

selective_utility_result$variables

selective_utility_result$summary


###### 9.16. Compare Complete and Missing Synthetic Data Utility ####

complete_data_utility =
    AnonymiseR:::.anon_assess_univariate_utility(
        original = example_data,
        synthetic = complete_synthetic_data
    )

missing_data_utility =
    AnonymiseR:::.anon_assess_univariate_utility(
        original = example_data,
        synthetic = joint_missingness_result$data
    )

utility_comparison =

    data.frame(

        Dataset =
            c(
                "Complete",
                "With missingness"
            ),

        SMD_MAE = c(

            complete_data_utility$
                summary$
                mean_absolute_standardised_mean_difference,

            missing_data_utility$
                summary$
                mean_absolute_standardised_mean_difference
        ),

        Category_MAE = c(

            complete_data_utility$
                summary$
                mean_absolute_category_difference,

            missing_data_utility$
                summary$
                mean_absolute_category_difference
        ),

        Missingness_MAE = c(

            complete_data_utility$
                summary$
                mean_absolute_missing_rate_difference,

            missing_data_utility$
                summary$
                mean_absolute_missing_rate_difference
        )
    )

utility_comparison


###### 9.17. Statistical Utility Privacy Diagnostics ####

univariate_utility_result$assessment

univariate_utility_result$privacy


###### 9.18. Distributional Utility Configuration ####

distributional_utility_config =
    AnonymiseR:::.anon_utility_distribution_config()

distributional_utility_config


###### 9.19. Kolmogorov-Smirnov Distance ####

income_ks_distance =
    AnonymiseR:::.anon_utility_ks_distance(
        original = example_data$income,
        synthetic = complete_synthetic_data$income
    )

income_ks_distance


###### 9.20. Wasserstein Distance ####

income_wasserstein_distance =
    AnonymiseR:::.anon_utility_wasserstein_distance(
        original = example_data$income,
        synthetic = complete_synthetic_data$income
    )

income_wasserstein_distance


###### 9.21. Normalised Wasserstein Distance ####

income_normalised_wasserstein =
    AnonymiseR:::.anon_utility_normalised_wasserstein(
        original = example_data$income,
        synthetic = complete_synthetic_data$income
    )

income_normalised_wasserstein


###### 9.22. Categorical Probability Distributions ####

education_distribution_comparison =
    AnonymiseR:::.anon_utility_compare_categorical(
        original = example_data$education,
        synthetic = complete_synthetic_data$education,
        variable = "education"
    )

education_distribution_comparison$statistics


###### 9.23. Total Variation Distance ####

education_total_variation =
    AnonymiseR:::.anon_utility_total_variation(

        original =
            education_distribution_comparison$
                statistics$original_proportion,

        synthetic =
            education_distribution_comparison$
                statistics$synthetic_proportion
    )

education_total_variation


###### 9.24. Jensen-Shannon Divergence ####

education_jensen_shannon =
    AnonymiseR:::.anon_utility_jensen_shannon(

        original =
            education_distribution_comparison$
                statistics$original_proportion,

        synthetic =
            education_distribution_comparison$
                statistics$synthetic_proportion
    )

education_jensen_shannon


###### 9.25. Complete Distributional Utility Assessment ####

distributional_utility_result =
    AnonymiseR:::.anon_assess_distributional_utility(
        original = example_data,
        synthetic = joint_missingness_result$data,
        univariate = univariate_utility_result
    )

distributional_utility_result


###### 9.26. Empirical Distribution Function Comparison ####

bind_rows(

    example_data %>%
        select(income) %>%
        mutate(Dataset = "Original"),

    complete_synthetic_data %>%
        select(income) %>%
        mutate(Dataset = "Synthetic")
) %>%

    filter(
        is.finite(income)
    ) %>%

    ggplot(

        aes(
            x = income,
            colour = Dataset
        )
    ) +

    stat_ecdf(
        linewidth = 1
    ) +

    labs(
        title = "Empirical Income Distributions",

        subtitle = paste(
            "KS distance:",
            round(
                income_ks_distance,
                4
            )
        ),

        x = "Income",
        y = "Cumulative probability"
    ) +

    theme_minimal()


###### 9.27. Pearson Correlation Utility ####

original_pearson =
    AnonymiseR:::.anon_utility_correlation(
        x = example_data$age,
        y = example_data$income,
        method = "pearson"
    )

synthetic_pearson =
    AnonymiseR:::.anon_utility_correlation(
        x = complete_synthetic_data$age,
        y = complete_synthetic_data$income,
        method = "pearson"
    )

c(
    Original = original_pearson,
    Synthetic = synthetic_pearson
)


###### 9.28. Spearman Correlation Utility ####

original_spearman =
    AnonymiseR:::.anon_utility_correlation(
        x = example_data$age,
        y = example_data$income,
        method = "spearman"
    )

synthetic_spearman =
    AnonymiseR:::.anon_utility_correlation(
        x = complete_synthetic_data$age,
        y = complete_synthetic_data$income,
        method = "spearman"
    )

c(
    Original = original_spearman,
    Synthetic = synthetic_spearman
)


###### 9.29. Cramer's V Utility ####

original_cramers_v =
    AnonymiseR:::.anon_utility_cramers_v(
        x = example_data$gender,
        y = example_data$education
    )

synthetic_cramers_v =
    AnonymiseR:::.anon_utility_cramers_v(
        x = complete_synthetic_data$gender,
        y = complete_synthetic_data$education
    )

c(
    Original = original_cramers_v,
    Synthetic = synthetic_cramers_v
)


###### 9.30. Correlation Ratio Utility ####

original_eta =
    AnonymiseR:::.anon_utility_eta(
        numeric = example_data$income,
        categorical = example_data$education
    )

synthetic_eta =
    AnonymiseR:::.anon_utility_eta(
        numeric = complete_synthetic_data$income,
        categorical = complete_synthetic_data$education
    )

c(
    Original = original_eta,
    Synthetic = synthetic_eta
)


###### 9.31. Complete Multivariate Utility Assessment ####

multivariate_utility_result =
    AnonymiseR:::.anon_assess_multivariate_utility(
        original = example_data,
        synthetic = joint_missingness_result$data,
        univariate = univariate_utility_result
    )

multivariate_utility_result$pairwise

multivariate_utility_result$summary


###### 9.32. Multivariate Association Visualisation ####

multivariate_utility_result$pairwise %>%

    filter(
        status == "compared"
    ) %>%

    ggplot(

        aes(
            x = original,
            y = synthetic,
            colour = measure
        )
    ) +

    geom_point(
        size = 2
    ) +

    geom_abline(
        intercept = 0,
        slope = 1,
        linetype = "dashed"
    ) +

    coord_equal(
        xlim = c(-1, 1),
        ylim = c(-1, 1)
    ) +

    labs(
        title = "Original and Synthetic Associations",
        x = "Original association",
        y = "Synthetic association",
        colour = "Measure"
    ) +

    theme_minimal()


###### 9.33. Missingness Dependency Utility ####

missing_dependence_utility_result =
    AnonymiseR:::.anon_utility_assess_missing_dependence(

        original =
            example_data,

        synthetic =
            joint_missingness_result$data,

        univariate =
            univariate_utility_result,

        utility_config =
            utility_config,

        distribution_config =
            distributional_utility_config
    )

missing_dependence_utility_result$distance

missing_dependence_utility_result$assessment$summary


###### 9.34. Complete Statistical Utility Assessment ####

statistical_utility_result =
    AnonymiseR:::.anon_assess_statistical_utility(
        original = example_data,
        synthetic = joint_missingness_result$data
    )

statistical_utility_result$summary


###### 9.35. Overall Statistical Utility Score ####

statistical_utility_result$overall$score

statistical_utility_result$overall$status

statistical_utility_result$overall$components


###### 9.36. Statistical Utility Component Visualisation ####

statistical_utility_result$overall$components %>%

    ggplot(

        aes(
            x = reorder(
                component,
                component_score
            ),

            y =
                component_score,

            fill =
                component
        )
    ) +

    geom_col(
        show.legend = FALSE
    ) +

    coord_flip(
        ylim = c(0, 100)
    ) +

    labs(
        title = "Statistical Utility Components",
        x = NULL,
        y = "Utility score"
    ) +

    theme_minimal()


###### 9.37. Custom Statistical Utility Weights ####

custom_utility_config =
    AnonymiseR:::.anon_utility_distribution_config(

        weights = c(
            distributional = 0.30,
            dependence = 0.50,
            missingness = 0.10,
            missing_dependence = 0.10
        )
    )

custom_utility_result =
    AnonymiseR:::.anon_assess_statistical_utility(
        original = example_data,
        synthetic = joint_missingness_result$data,

        distribution_config =
            custom_utility_config
    )

custom_utility_result$overall


###### 9.38. Overall Utility Comparison Across Missingness Methods ####

independent_statistical_utility =
    AnonymiseR:::.anon_assess_statistical_utility(
        original = example_data,
        synthetic = independent_missingness_result$data
    )

joint_statistical_utility =
    AnonymiseR:::.anon_assess_statistical_utility(
        original = example_data,
        synthetic = joint_missingness_result$data
    )

complete_statistical_utility =
    AnonymiseR:::.anon_assess_statistical_utility(
        original = example_data,
        synthetic = complete_synthetic_data
    )

overall_utility_comparison =

    data.frame(

        Method =
            c(
                "Complete",
                "Independent",
                "Joint"
            ),

        Utility = c(

            complete_statistical_utility$
                overall$score,

            independent_statistical_utility$
                overall$score,

            joint_statistical_utility$
                overall$score
        )
    )

overall_utility_comparison


###### 9.39. Partial Statistical Utility Score ####

partial_utility_result =
    AnonymiseR:::.anon_assess_statistical_utility(

        original =
            example_data,

        synthetic =
            complete_synthetic_data,

        variables =
            "income",

        distribution_config =

            AnonymiseR:::.anon_utility_distribution_config(
                allow_partial_score = TRUE
            )
    )

partial_utility_result$overall


###### 9.40. Statistical Utility Assessment Limitations ####

statistical_utility_result$assessment

statistical_utility_result$privacy


###### 9.41. EconR Analytical Utility Backend ####

AnonymiseR:::.anon_utility_econr_available()

AnonymiseR:::.anon_utility_analytical_models()

utils::packageVersion("EconR")


###### 9.42. Analytical Utility Configuration ####

analytical_utility_config =
    AnonymiseR:::.anon_utility_analytical_config(
        conf_level = 0.95,
        min_complete = 30,
        assess_prediction = TRUE
    )

analytical_utility_config


###### 9.43. Econometric Model Specifications ####

analytical_models = list(

    income_lm = list(
        formula = income ~ age + education + children,
        model = "lm"
    ),

    employment_logit = list(
        formula = employed ~ age + education + children,
        model = "logit"
    ),

    employment_probit = list(
        formula = employed ~ age + education + children,
        model = "probit"
    )
)

analytical_models


###### 9.44. Complete EconR Analytical Utility Assessment ####

analytical_utility_result =
    AnonymiseR:::.anon_assess_analytical_utility(
        original = example_data,
        synthetic = joint_missingness_result$data,
        models = analytical_models,
        config = analytical_utility_config
    )

analytical_utility_result$summary


###### 9.45. Linear Regression Coefficient Comparison ####

analytical_utility_result$
    models$
    income_lm$
    coefficients


###### 9.46. Logit Regression Coefficient Comparison ####

analytical_utility_result$
    models$
    employment_logit$
    coefficients


###### 9.47. Probit Regression Coefficient Comparison ####

analytical_utility_result$
    models$
    employment_probit$
    coefficients


###### 9.48. Regression Sample Size Comparison ####

analytical_utility_result$
    models$
    income_lm$
    sample


###### 9.49. Standard Error Comparison ####

analytical_utility_result$
    models$
    income_lm$
    coefficients %>%

    select(
        term,
        original_std_error,
        synthetic_std_error,
        synthetic_std_error_normalised
    )


###### 9.50. Confidence Interval Comparison ####

analytical_utility_result$
    models$
    income_lm$
    coefficients %>%

    select(
        term,
        original_conf_low,
        original_conf_high,
        synthetic_conf_low,
        synthetic_conf_high,
        intervals_intersect
    )


###### 9.51. Econometric Coefficient Visualisation ####

coefficient_comparison =

    analytical_utility_result$
        models$
        income_lm$
        coefficients

bind_rows(

    coefficient_comparison %>%

        transmute(
            term = term,
            estimate = original_estimate,
            lower = original_conf_low,
            upper = original_conf_high,
            Dataset = "Original"
        ),

    coefficient_comparison %>%

        transmute(
            term = term,
            estimate = synthetic_estimate,
            lower = synthetic_conf_low,
            upper = synthetic_conf_high,
            Dataset = "Synthetic"
        )
) %>%

    filter(
        term != "(Intercept)"
    ) %>%

    ggplot(

        aes(
            x = term,
            y = estimate,
            ymin = lower,
            ymax = upper,
            colour = Dataset
        )
    ) +

    geom_pointrange(
        position = position_dodge(
            width = 0.5
        )
    ) +

    geom_hline(
        yintercept = 0,
        linetype = "dashed"
    ) +

    coord_flip() +

    labs(
        title = "Original and Synthetic Regression Estimates",
        subtitle = "EconR linear regression",
        x = NULL,
        y = "Estimated coefficient"
    ) +

    theme_minimal()


###### 9.52. Linear Predictive Utility ####

analytical_utility_result$
    models$
    income_lm$
    prediction


###### 9.53. Binary Predictive Utility ####

analytical_utility_result$
    models$
    employment_logit$
    prediction

analytical_utility_result$
    models$
    employment_probit$
    prediction


###### 9.54. Complete Statistical and Analytical Utility ####

complete_analytical_utility =
    AnonymiseR:::.anon_assess_statistical_utility(
        original = example_data,
        synthetic = joint_missingness_result$data,
        models = analytical_models
    )

complete_analytical_utility$overall

complete_analytical_utility$analytical$summary

complete_analytical_utility$assessment


###### 9.55. Analytical Utility Privacy Limitations ####

complete_analytical_utility$analytical$privacy

complete_analytical_utility$analytical$assessment


###### 9.56. Automatic Public Statistical Utility Assessment ####

public_utility_result = anonymise(

    data = example_data,

    n = 500,

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

public_utility_result$utility$status

public_utility_result$utility$summary

public_utility_result$utility$overall


###### 9.57. Public Utility Component Scores ####

public_utility_result$utility$overall$components

public_utility_result$utility$diagnostics


###### 9.58. Custom Public Statistical Utility Weights ####

weighted_utility_result = anonymise(

    data = example_data,

    n = 500,

    utility_weights = c(

        distributional = 0.30,

        dependence = 0.50,

        missingness = 0.10,

        missing_dependence = 0.10

    ),

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

weighted_utility_result$utility$overall


###### 9.59. Selective Public Utility Assessment ####

selective_public_utility = anonymise(

    data = example_data,

    n = 500,

    utility_variables = c(

        "income",

        "education"

    ),

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

selective_public_utility$utility$diagnostics

selective_public_utility$utility$overall


###### 9.60. Disabled Public Utility Assessment ####

disabled_public_utility = anonymise(

    data = example_data,

    n = 500,

    assess_utility = FALSE,

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

disabled_public_utility$utility$status


###### 9.61. Automated Public Utility Integration Tests ####

devtools::test(

    filter = "^public-utility$"

)


###### 9.62. Public Econometric Model Specifications ####

public_analytical_models = list(

    income_lm = list(

        formula = income ~ age + education + children,

        model = "lm"

    ),

    employment_logit = list(

        formula = employed ~ age + education + children,

        model = "logit"

    ),

    employment_probit = list(

        formula = employed ~ age + education + children,

        model = "probit"

    )

)


###### 9.63. Automatic Public Econometric Utility ####

public_analytical_result = anonymise(

    data = example_data,

    n = 1000,

    utility_models = public_analytical_models,

    utility_analytical_config = list(

        conf_level = 0.95,

        min_complete = 30,

        assess_prediction = TRUE

    ),

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

public_analytical_result$utility$analytical$summary


###### 9.64. Public Econometric Coefficient Comparisons ####

public_analytical_result$utility$analytical$models$income_lm$coefficients

public_analytical_result$utility$analytical$models$employment_logit$coefficients

public_analytical_result$utility$analytical$models$employment_probit$coefficients


###### 9.65. Public Econometric Predictive Utility ####

public_analytical_result$utility$analytical$models$income_lm$prediction

public_analytical_result$utility$analytical$models$employment_logit$prediction

public_analytical_result$utility$analytical$models$employment_probit$prediction


###### 9.66. Statistical and Econometric Utility Comparison ####

public_analytical_result$utility$overall

public_analytical_result$utility$analytical$summary

public_analytical_result$utility$analytical$limitations


###### 9.67. Econometric Utility Privacy Boundaries ####

public_analytical_result$utility$analytical$privacy

public_analytical_result$metadata$export_eligible


###### 9.68. Automated Public Analytical Utility Tests ####

devtools::test(

    filter = "^public-utility$"

)


#### 10. Privacy Assessment ####

###### 10.1. Disclosure-Risk Configuration ####

disclosure_config = .anon_disclosure_config(
    min_coverage = 1,
    dcr_threshold = 0.05,
    nndr_threshold = 0.10,
    rare_max_count = 2,
    max_pairs = 1000000,
    quantiles = c(
        0.05,
        0.25,
        0.50,
        0.75,
        0.95
    )
)

disclosure_config


###### 10.2. Disclosure Variable Preparation ####

disclosure_variables = c(
    "age",
    "income",
    "height",
    "children",
    "gender",
    "education",
    "employed",
    "country",
    "year"
)

disclosure_prepared =
    .anon_disclosure_prepare(
        original = example_data,
        synthetic = joint_missingness_result$data,
        variables = disclosure_variables
    )

disclosure_prepared$diagnostics


###### 10.3. Numerical Gower Distance ####

reference_values = c(
    1000,
    2000,
    3000,
    4000,
    5000
)

reference_scaling =
    .anon_disclosure_numeric_scale(
        reference_values
    )

.anon_disclosure_numeric_distance(
    x = reference_values,
    y = 2500,
    scaling = reference_scaling
)


###### 10.4. Categorical Gower Distance ####

.anon_disclosure_categorical_distance(
    x = c(
        "Female",
        "Male",
        "Female",
        "Male"
    ),
    y = "Female"
)


###### 10.5. Complete Record-Level Disclosure Assessment ####

record_disclosure_result =
    .anon_assess_record_disclosure(
        original = example_data,
        synthetic = joint_missingness_result$data,
        variables = disclosure_variables,
        config = disclosure_config
    )

record_disclosure_result$status

record_disclosure_result$assessment

record_disclosure_result$variables


###### 10.6. Exact Record Matching ####

record_disclosure_result$exact_matches


###### 10.7. Original and Synthetic Duplicate Diagnostics ####

record_disclosure_result$duplicates$original

record_disclosure_result$duplicates$synthetic


###### 10.8. Distance to Closest Record ####

record_disclosure_result$dcr


###### 10.9. Nearest-Neighbour Distance Ratio ####

record_disclosure_result$nndr

record_disclosure_result$nndr_unavailable_despite_dcr


###### 10.10. Comparison Coverage ####

record_disclosure_result$coverage


###### 10.11. Partial Record Comparison ####

partial_disclosure_config =
    .anon_disclosure_config(
        min_coverage = 0.75
    )

partial_disclosure_result =
    .anon_assess_record_disclosure(
        original = example_data,
        synthetic = joint_missingness_result$data,
        variables = disclosure_variables,
        config = partial_disclosure_config
    )

partial_disclosure_result$status

partial_disclosure_result$dcr

partial_disclosure_result$nndr

partial_disclosure_result$coverage


###### 10.12. Controlled Exact Match experiment ####

# Local test fixture only.
# Intentionally reproduce original observations
# to verify the disclosure detection engine.
# This dataset must not be shared.

disclosure_control_data =
    head(
        example_data[
            complete.cases(
                example_data[, disclosure_variables]
            ),
            disclosure_variables,
            drop = FALSE
        ],
        50
    )

controlled_disclosure_result =
    .anon_assess_record_disclosure(
        original = example_data,
        synthetic = disclosure_control_data,
        variables = disclosure_variables
    )

controlled_disclosure_result$exact_matches

controlled_disclosure_result$dcr

controlled_disclosure_result$nndr


###### 10.13. Computational Limit Assessment ####

limited_disclosure_result =
    .anon_assess_record_disclosure(
        original = example_data,
        synthetic = joint_missingness_result$data,
        variables = disclosure_variables,
        config = .anon_disclosure_config(
            max_pairs = 100
        )
    )

limited_disclosure_result$status

limited_disclosure_result$assessment


###### 10.14. Disclosure Privacy Safeguards ####

record_disclosure_result$privacy


###### 10.15. Public Generation Disclosure Metadata ####

disclosure_plan = anonymise(
    data = example_data,
    n = 500,
    seed = 123,
    warn = FALSE
)

disclosure_plan$generation$disclosure


###### 10.16. Identity Disclosure Configuration ####

identity_config = .anon_identity_config(
    k = 5,
    l = 2,
    t = 0.20,
    dominance_threshold = 0.80,
    min_sensitive_coverage = 1
)

identity_config


###### 10.17. Quasi-Identifier and Sensitive Variable Selection ####

quasi_identifiers = c(
    "age",
    "gender",
    "education",
    "country"
)

sensitive_variables = c(
    "income",
    "employed",
    "children"
)

identity_roles = .anon_identity_roles(
    original = example_data,
    synthetic = joint_missingness_result$data,
    quasi_identifiers = quasi_identifiers,
    sensitive = sensitive_variables
)

identity_roles


###### 10.18. Quasi-Identifier Candidate Assessment ####

identity_candidate_result =
    .anon_assess_identity_disclosure(
        original = example_data,
        synthetic = joint_missingness_result$data
    )

identity_candidate_result$candidates


###### 10.19. Complete Identity and Attribute Disclosure Assessment ####

identity_disclosure_result =
    .anon_assess_identity_disclosure(
        original = example_data,
        synthetic = joint_missingness_result$data,
        quasi_identifiers = quasi_identifiers,
        sensitive = sensitive_variables,
        config = identity_config
    )

identity_disclosure_result$status

identity_disclosure_result$roles


###### 10.20. Original k-Anonymity Assessment ####

identity_disclosure_result$identity$original


###### 10.21. Synthetic k-Anonymity Assessment ####

identity_disclosure_result$identity$synthetic


###### 10.22. Original Reference Linkage ####

identity_disclosure_result$identity$reference_linkage


###### 10.23. Distinct l-Diversity ####

identity_disclosure_result$
    attributes$employed$
        original$distinct_l_diversity

identity_disclosure_result$
    attributes$employed$
        synthetic$distinct_l_diversity


###### 10.24. Entropy-Based l-Diversity ####

identity_disclosure_result$
    attributes$employed$
        original$entropy_l_diversity

identity_disclosure_result$
    attributes$employed$
        synthetic$entropy_l_diversity


###### 10.25. Categorical t-Closeness ####

identity_disclosure_result$
    attributes$employed$
        original$t_closeness

identity_disclosure_result$
    attributes$employed$
        synthetic$t_closeness


###### 10.26. Numerical t-Closeness ####

identity_disclosure_result$
    attributes$income$
        original$t_closeness

identity_disclosure_result$
    attributes$income$
        synthetic$t_closeness


###### 10.27. Sensitive Attribute Concentration ####

identity_disclosure_result$
    attributes$employed$
        original$concentration

identity_disclosure_result$
    attributes$employed$
        synthetic$concentration


###### 10.28. Linked Original Attribute Concentration ####

identity_disclosure_result$
    attributes$employed$
        original$linked_concentration


###### 10.29. Reduced Quasi-Identifier Specification ####

reduced_identity_result =
    .anon_assess_identity_disclosure(
        original = example_data,
        synthetic = joint_missingness_result$data,
        quasi_identifiers = c(
            "gender",
            "country"
        ),
        sensitive = c(
            "income",
            "employed"
        ),
        config = identity_config
    )

reduced_identity_result$identity$original

reduced_identity_result$identity$synthetic

reduced_identity_result$identity$reference_linkage


###### 10.30. Preserved Variable Disclosure Assessment ####

# Local controlled test fixture.
# Intentionally preserved original identifiers.
# Do not export or share this dataset.

preserved_disclosure_data =
    head(
        example_data,
        100
    )

preserved_disclosure_result =
    .anon_assess_identity_disclosure(
        original = example_data,
        synthetic = preserved_disclosure_data,
        quasi_identifiers = c(
            "gender",
            "country"
        ),
        sensitive = c(
            "income",
            "employed"
        ),
        preserved = c(
            "id",
            "age",
            "gender",
            "country"
        ),
        config = identity_config
    )

preserved_disclosure_result$preserved$variables

preserved_disclosure_result$preserved$joint_overlap


###### 10.31. Partial Sensitive Attribute Coverage ####

partial_identity_config =
    .anon_identity_config(
        k = 5,
        l = 2,
        t = 0.20,
        min_sensitive_coverage = 0.75
    )

partial_identity_result =
    .anon_assess_identity_disclosure(
        original = example_data,
        synthetic = joint_missingness_result$data,
        quasi_identifiers = c(
            "gender",
            "country"
        ),
        sensitive = c(
            "income",
            "employed"
        ),
        config = partial_identity_config
    )

partial_identity_result$
    attributes$income$original$coverage

partial_identity_result$
    attributes$income$synthetic$coverage


###### 10.32. Identity Disclosure Privacy Safeguards ####

identity_disclosure_result$privacy


###### 10.33. Public Identity Disclosure Capabilities ####

identity_plan = anonymise(
    data = example_data,
    n = 500,
    seed = 123,
    warn = FALSE
)

identity_plan$generation$disclosure

###### 10.34. Integrated Privacy Assessment Configuration ####

integrated_privacy_config =
    .anon_integrated_privacy_config(
        max_exact_match_rate = 0,
        max_rare_match_rate = 0,
        max_low_dcr_rate = 0.05,
        max_low_nndr_rate = 0.05,
        max_k_violation_rate = 0,
        max_unique_linkage_rate = 0,
        max_reference_k_violation_rate = 0,
        max_l_violation_rate = 0,
        max_t_violation_rate = 0.05,
        max_concentration_rate = 0.05,
        max_preserved_unique_match_rate = 0,
        min_assessment_coverage = 1,
        min_utility_score = 80
    )

integrated_privacy_config


###### 10.35. Preliminary Privacy Assessment Integration ####

integrated_selection =
    .anon_resolve_selection(
        data = example_data,
        exclude = "id",
        warn = FALSE
    )

integrated_types =
    .anon_detect_types(
        data = example_data
    )

integrated_preliminary =
    .anon_assess_preliminary_privacy(
        selection = integrated_selection,
        types = integrated_types,
        warn = FALSE
    )

integrated_preliminary$summary


###### 10.36. Complete Integrated Privacy Assessment ####

integrated_privacy_result =
    .anon_assess_integrated_privacy(
        original = example_data,

        synthetic =
            joint_missingness_result$data,

        quasi_identifiers = c(
            "age",
            "gender",
            "education",
            "country"
        ),

        sensitive = c(
            "income",
            "employed",
            "children"
        ),

        preserved =
            character(0),

        preliminary_warnings =
            integrated_preliminary$warnings,

        assess_utility = TRUE,

        record_config =
            disclosure_config,

        identity_config =
            identity_config,

        config =
            integrated_privacy_config
    )

integrated_privacy_result$status

integrated_privacy_result$risk_level

integrated_privacy_result$summary


###### 10.37. Integrated Privacy Findings ####

integrated_privacy_result$findings


###### 10.38. Flagged Privacy Findings ####

integrated_privacy_result$findings %>%

    filter(
        status == "flagged"
    )


###### 10.39. Critical and High Privacy Findings ####

integrated_privacy_result$findings %>%

    filter(
        status == "flagged",

        severity %in% c(
            "CRITICAL",
            "HIGH"
        )
    )


###### 10.40. Unavailable Privacy Assessments ####

integrated_privacy_result$findings %>%

    filter(
        status == "unavailable"
    )


###### 10.41. Privacy Findings by Assessment Domain ####

integrated_privacy_result$findings %>%

    count(
        domain,
        status
    )


###### 10.42. Independent Identifier Assessment ####

integrated_privacy_result$identifiers


###### 10.43. Synthetic Variable Assessment Scope ####

integrated_privacy_result$assessment$scope


###### 10.44. Statistical Utility Integration ####

integrated_privacy_result$utility


###### 10.45. Privacy-Utility Trade-Off ####

integrated_privacy_result$tradeoff


###### 10.46. Release Recommendation ####

integrated_privacy_result$release


###### 10.47. Prioritised Privacy Recommendations ####

integrated_privacy_result$recommendations


###### 10.48. Controlled Identifier Disclosure Experiment ####

# Local test fixture only.
# Deliberately retain original identifiers
# and original observations.

integrated_control_data =
    head(
        example_data,
        100
    )

integrated_control_result =
    .anon_assess_integrated_privacy(
        original = example_data,

        synthetic =
            integrated_control_data,

        quasi_identifiers = c(
            "gender",
            "country"
        ),

        sensitive = c(
            "income",
            "employed"
        ),

        preserved =
            names(integrated_control_data),

        preliminary_warnings =
            integrated_preliminary$warnings,

        assess_utility = FALSE
    )

integrated_control_result$identifiers

integrated_control_result$risk_level

integrated_control_result$release


###### 10.49. Alternative Assessment Coverage Requirements ####

alternative_privacy_config =
    .anon_integrated_privacy_config(
        min_assessment_coverage = 0.80
    )

alternative_privacy_result =
    .anon_assess_integrated_privacy(
        original = example_data,

        synthetic =
            joint_missingness_result$data,

        quasi_identifiers = c(
            "gender",
            "country"
        ),

        sensitive = c(
            "income",
            "employed"
        ),

        preserved =
            character(0),

        preliminary_warnings =
            integrated_preliminary$warnings,

        assess_utility = FALSE,

        record_config =
            .anon_disclosure_config(
                min_coverage = 0.80
            ),

        identity_config =
            .anon_identity_config(
                min_sensitive_coverage = 0.80
            ),

        config =
            alternative_privacy_config
    )

alternative_privacy_result$summary

alternative_privacy_result$release


###### 10.50. Integrated Privacy Assessment Limitations ####

integrated_privacy_result$privacy

integrated_privacy_result$limitations


###### 10.51. Public Integrated Privacy Capabilities ####

integrated_privacy_plan =
    anonymise(
        data = example_data,
        n = 500,
        seed = 123,
        warn = FALSE
    )

integrated_privacy_plan$generation$disclosure


###### 10.52. Automatic Public Integrated Privacy Assessment ####

public_privacy_result = anonymise(

    data = example_data,

    n = 500,

    quasi_identifiers = c(

        "age",

        "gender",

        "education",

        "country"

    ),

    sensitive = c(

        "income",

        "employed",

        "children"

    ),

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

public_privacy_result$privacy$status

public_privacy_result$privacy$integrated$summary


###### 10.53. Public Record-Level Disclosure Assessment ####

public_record = public_privacy_result$privacy$integrated$record

public_record$exact_matches

public_record$duplicates

public_record$dcr

public_record$nndr

public_record$coverage


###### 10.54. Public Identity Disclosure Assessment ####

public_identity = public_privacy_result$privacy$integrated$identity

public_identity$identity$original

public_identity$identity$synthetic

public_identity$identity$reference_linkage


###### 10.55. Public Attribute Disclosure Assessment ####

public_identity$attributes$income

public_identity$attributes$employed

public_identity$attributes$children


###### 10.56. Public Identifier Overlap Assessment ####

public_privacy_result$privacy$integrated$identifiers


###### 10.57. Configurable Public Privacy Thresholds ####

custom_privacy_result = anonymise(

    data = example_data,

    n = 500,

    quasi_identifiers = c(

        "gender",

        "country"

    ),

    sensitive = c(

        "income",

        "employed"

    ),

    privacy_record_config = list(

        min_coverage = 0.80,

        dcr_threshold = 0.05,

        nndr_threshold = 0.10

    ),

    privacy_identity_config = list(

        k = 10,

        l = 3,

        t = 0.15

    ),

    privacy_config = list(

        min_assessment_coverage = 0.80

    ),

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

custom_privacy_result$privacy$integrated$summary

custom_privacy_result$privacy$diagnostics


###### 10.58. Explicitly Disabled Integrated Privacy ####

disabled_privacy_result = anonymise(

    data = example_data,

    n = 500,

    assess_privacy = FALSE,

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

disabled_privacy_result$privacy$status

disabled_privacy_result$privacy$assessment_complete

disabled_privacy_result$metadata$export_eligible


###### 10.59. Public Privacy Assessment Boundaries ####

public_privacy_result$privacy$assessment_complete

public_privacy_result$privacy$release_authorised

public_privacy_result$metadata$export_eligible


###### 10.60. Automated Public Privacy Assessment Tests ####

devtools::test(

    filter = "^public-privacy$"

)


###### 10.61. Public Privacy-Utility Trade-Off ####

tradeoff_result = anonymise(

    data = example_data,

    n = 500,

    quasi_identifiers = c(

        "gender",

        "education",

        "country"

    ),

    sensitive = c(

        "income",

        "employed"

    ),

    privacy_config = list(

        min_utility_score = 80

    ),

    generate = TRUE,

    seed = 123,

    warn = FALSE

)


###### 10.62. Independent Utility and Privacy Classifications ####

tradeoff_result$utility$overall

tradeoff_result$privacy$risk_level

tradeoff_result$privacy$utility

tradeoff_result$privacy$tradeoff


###### 10.63. Public Release Recommendation ####

tradeoff_result$privacy$release

tradeoff_result$metadata$release_status

tradeoff_result$metadata$release_authorised

tradeoff_result$metadata$export_eligible


###### 10.64. Prioritised Public Privacy Recommendations ####

tradeoff_result$privacy$recommendations

tradeoff_result$privacy$public_recommendations


###### 10.65. Privacy-Utility Assessment Without Privacy Execution ####

incomplete_tradeoff_result = anonymise(

    data = example_data,

    n = 500,

    assess_privacy = FALSE,

    generate = TRUE,

    seed = 123,

    warn = FALSE

)

incomplete_tradeoff_result$utility$overall

incomplete_tradeoff_result$privacy$release


###### 10.66. Automated Public Privacy-Utility Tests ####

devtools::test(

    filter = "^public-privacy$"

)


#### 11. Public Result Architecture ####

###### 11.1. Standard Result Components ####

names(public_analytical_result)

AnonymiseR:::.anon_public_result_components()


###### 11.2. Result Architecture Metadata ####

public_analytical_result$metadata$result_architecture


###### 11.3. Result Component Manifest ####

public_analytical_result$metadata$result_architecture$components


###### 11.4. Diagnostic Retention Inspection ####

public_analytical_result$metadata$result_architecture$retention


###### 11.5. Local Diagnostic Boundaries ####

public_architecture =

    public_analytical_result$metadata$result_architecture

public_architecture$diagnostics_local_only

public_architecture$data_export_candidate

public_architecture$complete_object_shareable

public_architecture$export_authorised

public_architecture$formal_privacy_guarantee


###### 11.6. Result Serialisation ####

public_serialised_result = serialize(

    public_analytical_result,

    connection = NULL

)

public_restored_result = unserialize(

    public_serialised_result

)

identical(

    public_analytical_result,

    public_restored_result

)


###### 11.7. Automated Public Result Tests ####

devtools::test(filter = "public-result")


###### 11.8. Public Dataset Access ####

public_returned_data = anonymised_data(

    public_analytical_result

)

head(public_returned_data)

dim(public_returned_data)


###### 11.9. Public Result Reporting ####

public_result_report = anonymiser_report(

    public_analytical_result

)

names(public_result_report)


###### 11.10. Public Generation Report ####

public_result_report$generation


###### 11.11. Public Variable Handling Report ####

public_result_report$selection


###### 11.12. Public Statistical Utility Report ####

public_result_report$utility


###### 11.13. Public Analytical Utility Report ####

public_result_report$analytical


###### 11.14. Public Structural Constraint Report ####

public_result_report$constraints


###### 11.15. Public Privacy Report ####

public_result_report$privacy


###### 11.16. Public Disclosure Warning Report ####

public_result_report$warnings


###### 11.17. Integrated Public Printing ####

print(
    public_analytical_result
)


###### 11.18. Integrated Public Summary ####

public_integrated_summary = summary(

    public_analytical_result

)

public_integrated_summary


###### 11.19. Compact Integrated Summary ####

print(

    public_integrated_summary,

    details = FALSE

)


###### 11.20. Limited Disclosure Warning Display ####

print(

    public_integrated_summary,

    details = TRUE,

    max_warnings = 5L

)


###### 11.21. Public Summary Report Access ####

anonymiser_report(

    public_integrated_summary

)


###### 11.22. Public Report Consistency ####

identical(

    anonymiser_report(
        public_analytical_result
    ),

    anonymiser_report(
        public_integrated_summary
    )

)


###### 11.23. Automated Public Reporting Tests ####

devtools::test(filter = "public-reporting")


###### 11.24. Final Public Interface ####

formals(anonymise)

length(formals(anonymise))

names(formals(anonymise))


###### 11.25. Public Namespace ####

getNamespaceExports(

    "AnonymiseR"

)


###### 11.26. Public Accessor Interface ####

formals(anonymised_data)

formals(anonymiser_report)


###### 11.27. Public Function Documentation ####

help(

    "anonymise",

    package = "AnonymiseR"

)

help(

    "anonymised_data",

    package = "AnonymiseR"

)

help(

    "anonymiser_report",

    package = "AnonymiseR"

)


###### 11.28. Automated Public Interface Tests ####

devtools::test(filter = "anonymise")


###### 11.29. End-to-End Integration Dataset ####

integration_index = seq_len(180L)

integration_age = 20L + as.integer(

    (integration_index * 7L) %% 45L

)

integration_data = data.frame(

    age = integration_age,

    income = 1500.5 +

        65 * integration_age +

        ((integration_index * 137L) %% 800L) / 10,

    employed = integration_index %% 5L != 0L,

    hours = as.integer(

        ifelse(

            integration_index %% 5L != 0L,

            20L + (integration_index * 11L) %% 25L,

            0L

        )

    ),

    group = factor(

        rep(

            c("A", "B", "C"),

            length.out = length(integration_index)

        )

    )

)


###### 11.30. Complete Public Integration Workflow ####

integration_result = anonymise(

    data = integration_data,

    method = "auto",

    generate = TRUE,

    n = 250L,

    assess_utility = TRUE,

    assess_privacy = TRUE,

    quasi_identifiers = c(

        "age",

        "group"

    ),

    sensitive = "income",

    seed = 123,

    warn = FALSE

)


###### 11.31. Integrated Dataset Retrieval ####

integration_synthetic = anonymised_data(

    integration_result

)

head(integration_synthetic)

dim(integration_synthetic)


###### 11.32. Integrated Result Printing ####

print(integration_result)


###### 11.33. Integrated Structured Summary ####

integration_summary = summary(

    integration_result

)

integration_summary


###### 11.34. Integrated Processing Report ####

integration_report = anonymiser_report(

    integration_result

)

integration_report


###### 11.35. Integrated Result Architecture ####

integration_result$metadata$result_architecture


###### 11.36. Integrated Diagnostic Boundaries ####

integration_report$generation$complete

integration_report$utility$complete

integration_report$privacy$complete

integration_report$privacy$risk_level

integration_report$privacy$release_status

integration_report$export_authorised


###### 11.37. Automated End-to-End Integration Tests ####

devtools::test(filter = "anonymise")


#### 12. Privacy-Aware Export and Data Sharing ####

###### 12.1. Public Export Interface ####

formals(export_anonymised)


###### 12.2. Supported Export Formats ####

AnonymiseR:::.anon_supported_export_formats()


###### 12.3. CSV Export Preparation ####

public_export_directory = tempdir()

public_csv_destination = tempfile(

    pattern = "anonymiser_",

    tmpdir = public_export_directory,

    fileext = ".csv"

)

public_csv_plan = export_anonymised(

    object = integration_result,

    file = public_csv_destination,

    dry_run = TRUE

)

public_csv_plan


###### 12.4. RDS Export Preparation ####

public_rds_destination = tempfile(

    pattern = "anonymiser_",

    tmpdir = public_export_directory,

    fileext = ".rds"

)

public_rds_plan = export_anonymised(

    object = integration_result,

    file = public_rds_destination,

    dry_run = TRUE

)

public_rds_plan


###### 12.5. Export Validation Boundaries ####

public_csv_plan$generation_validated

public_csv_plan$destination_validated

public_csv_plan$privacy_validation_performed

public_csv_plan$export_eligible

public_csv_plan$export_authorised

public_csv_plan$file_created


###### 12.6. Export Side-Effect Verification ####

file.exists(public_csv_destination)

file.exists(public_rds_destination)


###### 12.7. Automated Public Export Tests ####

devtools::test(filter = "export-anonymised")


###### 12.8. Export Integrity Metadata ####

integration_result$metadata$export_integrity


###### 12.9. Export Integrity Assessment ####

AnonymiseR:::.anon_assess_export_integrity(

    integration_result

)


###### 12.10. Privacy-Aware Export Decision ####

public_privacy_export_plan = export_anonymised(

    object = integration_result,

    file = tempfile(

        fileext = ".csv"

    ),

    dry_run = TRUE

)

public_privacy_export_plan


###### 12.11. Export Blocking Conditions ####

public_privacy_export_plan$validation$blocking_reasons


###### 12.12. Export Acknowledgement ####

public_reviewed_export_plan = export_anonymised(

    object = integration_result,

    file = tempfile(

        fileext = ".csv"

    ),

    acknowledge = TRUE,

    dry_run = TRUE

)

public_reviewed_export_plan$status

public_reviewed_export_plan$export_eligible

public_reviewed_export_plan$export_authorised


###### 12.13. Modified Dataset Export Protection ####

public_modified_result = integration_result

public_modified_result$data$income[1L] =

    public_modified_result$data$income[1L] + 100

public_modified_export_plan = export_anonymised(

    object = public_modified_result,

    file = tempfile(

        fileext = ".csv"

    ),

    acknowledge = TRUE,

    dry_run = TRUE

)

public_modified_export_plan$validation$integrity

public_modified_export_plan$validation$blocking_reasons


###### 12.14. Automated Internal Export Validation Tests ####

devtools::test(filter = "public-export")


###### 12.15. Automated Public Export Validation Tests ####

devtools::test(filter = "export-anonymised")


###### 12.16. Export Decision Metadata ####

public_privacy_export_plan = export_anonymised(

    object = integration_result,

    file = tempfile(

        fileext = ".csv"

    ),

    dry_run = TRUE

)

public_export_metadata =

    public_privacy_export_plan$metadata

public_export_metadata


###### 12.17. Export Decision Status ####

public_export_metadata$decision_status

public_export_metadata$execution_status

public_export_metadata$file_creation_status


###### 12.18. Export Decision Validation ####

public_export_metadata$generation_validated

public_export_metadata$destination_validated

public_export_metadata$privacy_validation_performed

public_export_metadata$integrity_verified


###### 12.19. Export Decision Blocking Conditions ####

public_export_metadata$blocking

public_export_metadata$blocking_reasons

public_export_metadata$n_blocking_reasons


###### 12.20. Export Decision Privacy Boundaries ####

public_export_metadata$local_only

public_export_metadata$original_records_retained

public_export_metadata$dataset_fingerprints_retained

public_export_metadata$individual_diagnostics_retained

public_export_metadata$export_authorised


###### 12.21. Export Error Metadata ####

public_export_error = tryCatch(

    export_anonymised(

        object = integration_result,

        file = "",

        dry_run = TRUE

    ),

    anonymiser_error = function(condition) {

        condition

    }

)

public_export_error$export_metadata


###### 12.22. Automated Export Decision Metadata Tests ####

devtools::test(filter = "public-export")

devtools::test(filter = "export-anonymised")


###### 12.23. Available File Export Formats ####

AnonymiseR:::.anon_supported_export_formats()


###### 12.24. Stata Export Dependency ####

requireNamespace(

    "haven",

    quietly = TRUE

)


###### 12.25. Privacy-Validated Export Preparation ####

public_export_destination = tempfile(

    pattern = "anonymiser_",

    fileext = ".rds"

)

public_final_export_plan = export_anonymised(

    object = integration_result,

    file = public_export_destination,

    acknowledge = TRUE,

    dry_run = TRUE

)

public_final_export_plan$status

public_final_export_plan$metadata

public_final_export_plan$validation$blocking_reasons


###### 12.26. Conditional Local File Export ####

if (isTRUE(public_final_export_plan$export_eligible)) {

    public_export_result = export_anonymised(

        object = integration_result,

        file = public_export_destination,

        acknowledge = TRUE

    )

    public_export_result$metadata

    public_exported_dataset = readRDS(

        public_export_destination

    )

    head(public_exported_dataset)

}


###### 12.27. Export Format Tests ####

devtools::test(filter = "public-export")

devtools::test(filter = "export-anonymised")


#### 13. Package Validation ####

devtools::document()

devtools::load_all()
devtools::test()

devtools::check()
devtools::install()