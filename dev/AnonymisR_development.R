######################################### AnonymiseR #########################################
##############################################################################################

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


###### 6. Input Validation ####



###### 7. Variable Selection ####



###### 8. Variable-Type Detection ####



###### 9. Statistical Profiling ####



###### 10. Privacy Warnings ####



###### 11. Synthetic Data Generation ####



###### 12. Statistical Utility ####



###### 13. Privacy Assessment ####



###### 14. Package Testing ####

# devtools::test()


###### 15. Package Documentation ####

# devtools::document()


###### 16. Package Check ####

# devtools::check()


###### 17. Package Installation ####

# devtools::install()