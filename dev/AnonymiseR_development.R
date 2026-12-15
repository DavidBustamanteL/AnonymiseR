######################################### AnonymiseR #########################################
##############################################################################################

# Interactive execution, experimentation and manual validation


# let us begin as usual by setting our wd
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

#### 4. Variable Selection ####

#### 5. Variable-Type Detection ####

#### 6. Statistical Profiling ####

#### 7. Privacy Warnings ####

#### 8. Synthetic Data Generation ####

#### 9. Statistical Utility ####

#### 10. Privacy Assessment ####

#### 11. Package Testing ####

devtools::load_all()
devtools::test()
devtools::document()
devtools::check()
devtools::install()