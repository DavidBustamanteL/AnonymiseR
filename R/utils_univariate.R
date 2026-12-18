######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Univariate Generation Configuration ####

.anon_univariate_config = function(
    allow_constant = FALSE,
    on_failure = "omit"
) {

    .anon_validate_logical(
        value = allow_constant,
        argument = "allow_constant"
    )

    .anon_validate_choice(
        value = on_failure,
        choices = c("omit", "error"),
        argument = "on_failure"
    )

    list(
        allow_constant = allow_constant,
        on_failure = on_failure
    )
}


#### 2. Generation Input Validation ####

###### 2.1. Synthetic Sample Size ####

.anon_univariate_validate_n = function(n) {

    .anon_validate_numeric(
        value = n,
        argument = "n",
        minimum = 1,
        maximum = .Machine$integer.max,
        integer = TRUE
    )

    invisible(TRUE)
}


###### 2.2. Random Seed Management ####

.anon_univariate_with_seed = function(
    seed,
    fun
) {

    .anon_validate_seed(seed)

    if (is.null(seed)) {

        return(
            fun()
        )
    }

    seed_exists = exists(
        ".Random.seed",
        envir = .GlobalEnv,
        inherits = FALSE
    )

    if (seed_exists) {

        original_seed = get(
            ".Random.seed",
            envir = .GlobalEnv,
            inherits = FALSE
        )
    }

    on.exit({

        if (seed_exists) {

            assign(
                ".Random.seed",
                original_seed,
                envir = .GlobalEnv
            )

        } else if (
            exists(
                ".Random.seed",
                envir = .GlobalEnv,
                inherits = FALSE
            )
        ) {

            rm(
                list = ".Random.seed",
                envir = .GlobalEnv
            )
        }

    }, add = TRUE)

    set.seed(seed)

    fun()
}


#### 3. Distribution Parameter Validation ####

###### 3.1. Required Distribution Parameters ####

.anon_univariate_required_parameters = function(model) {

    switch(
        model,

        normal = c(
            "mean", "sd"
        ),

        lognormal = c(
            "meanlog", "sdlog"
        ),

        exponential = "rate",

        gamma = c(
            "shape", "scale"
        ),

        weibull = c(
            "shape", "scale"
        ),

        logistic = c(
            "location", "scale"
        ),

        beta = c(
            "shape1", "shape2"
        ),

        poisson = "lambda",

        negative_binomial = c(
            "size", "mu"
        ),

        geometric = "prob",

        binomial = c(
            "size", "prob"
        ),

        bernoulli = "prob",

        discretised_normal = c(
            "mean", "sd"
        ),

        constant = "value",

        character(0)
    )
}


###### 3.2. Parameter Structure Validation ####

.anon_univariate_parameter_structure = function(
    model,
    parameters
) {

    required =
        .anon_univariate_required_parameters(model)

    if (
        length(required) == 0L ||
        !is.list(parameters) ||
        is.null(names(parameters))
    ) {

        return(FALSE)
    }

    if (
        !identical(
            sort(names(parameters)),
            sort(required)
        )
    ) {

        return(FALSE)
    }

    all(
        vapply(
            parameters,

            function(value) {

                is.numeric(value) &&
                    length(value) == 1L &&
                    is.finite(value)
            },

            logical(1)
        )
    )
}


###### 3.3. Distribution-Specific Parameter Validation ####

.anon_univariate_validate_parameters = function(
    model,
    parameters
) {

    if (
        !.anon_univariate_parameter_structure(
            model = model,
            parameters = parameters
        )
    ) {

        return(FALSE)
    }

    p = parameters

    switch(
        model,

        normal = (
            p$sd > 0
        ),

        lognormal = (
            p$sdlog > 0
        ),

        exponential = (
            p$rate > 0
        ),

        gamma = (
            p$shape > 0 &&
                p$scale > 0
        ),

        weibull = (
            p$shape > 0 &&
                p$scale > 0
        ),

        logistic = (
            p$scale > 0
        ),

        beta = (
            p$shape1 > 0 &&
                p$shape2 > 0
        ),

        poisson = (
            p$lambda >= 0
        ),

        negative_binomial = (
            p$size > 0 &&
                p$mu >= 0
        ),

        geometric = (
            p$prob > 0 &&
                p$prob <= 1
        ),

        binomial = (
            p$size >= 1 &&
                p$size < 2^52 &&
                p$size == floor(p$size) &&
                p$prob >= 0 &&
                p$prob <= 1
        ),

        bernoulli = (
            p$prob >= 0 &&
                p$prob <= 1
        ),

        discretised_normal = (
            p$sd > 0
        ),

        constant = TRUE,

        FALSE
    )
}


#### 4. Distribution-Specific Generation ####

###### 4.1. Continuous Distribution Generation ####

.anon_univariate_generate_continuous = function(
    n,
    model,
    parameters
) {

    p = parameters

    switch(
        model,

        normal = stats::rnorm(
            n,
            mean = p$mean,
            sd = p$sd
        ),

        lognormal = stats::rlnorm(
            n,
            meanlog = p$meanlog,
            sdlog = p$sdlog
        ),

        exponential = stats::rexp(
            n,
            rate = p$rate
        ),

        gamma = stats::rgamma(
            n,
            shape = p$shape,
            scale = p$scale
        ),

        weibull = stats::rweibull(
            n,
            shape = p$shape,
            scale = p$scale
        ),

        logistic = stats::rlogis(
            n,
            location = p$location,
            scale = p$scale
        ),

        beta = stats::rbeta(
            n,
            shape1 = p$shape1,
            shape2 = p$shape2
        ),

        NULL
    )
}


###### 4.2. Discrete Distribution Generation ####

.anon_univariate_generate_discrete = function(
    n,
    model,
    parameters
) {

    p = parameters

    switch(
        model,

        poisson = stats::rpois(
            n,
            lambda = p$lambda
        ),

        negative_binomial = stats::rnbinom(
            n,
            size = p$size,
            mu = p$mu
        ),

        geometric = stats::rgeom(
            n,
            prob = p$prob
        ),

        binomial = stats::rbinom(
            n,
            size = p$size,
            prob = p$prob
        ),

        bernoulli = stats::rbinom(
            n,
            size = 1,
            prob = p$prob
        ),

        discretised_normal = floor(
            stats::rnorm(
                n,
                mean = p$mean,
                sd = p$sd
            ) + 0.5
        ),

        NULL
    )
}


###### 4.3. Constant Distribution Generation ####

.anon_univariate_generate_constant = function(
    n,
    parameters
) {

    rep(
        parameters$value,
        times = n
    )
}


###### 4.4. Distribution Generation Dispatch ####

.anon_univariate_draw = function(
    n,
    model,
    parameters
) {

    if (
        model %in%
            .anon_fitting_continuous_models()
    ) {

        return(
            .anon_univariate_generate_continuous(
                n = n,
                model = model,
                parameters = parameters
            )
        )
    }

    if (
        model %in%
            .anon_fitting_discrete_models()
    ) {

        return(
            .anon_univariate_generate_discrete(
                n = n,
                model = model,
                parameters = parameters
            )
        )
    }

    if (identical(model, "constant")) {

        return(
            .anon_univariate_generate_constant(
                n = n,
                parameters = parameters
            )
        )
    }

    NULL
}


#### 5. Generated Observation Validation ####

###### 5.1. Generated Distribution Support ####

.anon_univariate_validate_output = function(
    values,
    n,
    model,
    parameters
) {

    if (
        is.null(values) ||
        !is.numeric(values) ||
        length(values) != n ||
        any(!is.finite(values))
    ) {

        return(FALSE)
    }

    trials = if (
        identical(model, "binomial")
    ) {

        parameters$size

    } else {

        NULL
    }

    .anon_fitting_model_support(
        x = values,
        model = model,
        trials = trials
    )
}


###### 5.2. Empty Generation Result ####

.anon_univariate_empty_result = function(
    model,
    n
) {

    list(
        model = model,
        status = "not_generated",
        generated = FALSE,
        n_requested = n,
        n_generated = 0L,
        values = NULL
    )
}


#### 6. Individual Model Generation ####

.anon_generate_model = function(
    fit,
    n,
    seed = NULL,
    config = .anon_univariate_config()
) {

    .anon_univariate_validate_n(n)

    .anon_validate_seed(seed)

    config = do.call(
        .anon_univariate_config,
        config
    )

    if (
        !is.list(fit) ||
        !isTRUE(fit$fitted)
    ) {

        result = .anon_univariate_empty_result(
            model = NA_character_,
            n = n
        )

        result$status = "model_not_fitted"

        return(result)
    }

    model = fit$model

    parameters = fit$parameters

    result = .anon_univariate_empty_result(
        model = model,
        n = n
    )

    if (
        !.anon_univariate_validate_parameters(
            model = model,
            parameters = parameters
        )
    ) {

        result$status = "invalid_parameters"

        return(result)
    }

    if (
        identical(model, "constant") &&
        !config$allow_constant
    ) {

        result$status = "constant_protected"

        return(result)
    }

    values = .anon_univariate_with_seed(
        seed = seed,

        fun = function() {

            tryCatch(

                withCallingHandlers(

                    .anon_univariate_draw(
                        n = n,
                        model = model,
                        parameters = parameters
                    ),

                    warning = function(w) {

                        stop(
                            "Distribution generation failed.",
                            call. = FALSE
                        )
                    }
                ),

                error = function(e) NULL
            )
        }
    )

    if (is.null(values)) {

        result$status = "generation_failed"

        return(result)
    }

    if (
        !.anon_univariate_validate_output(
            values = values,
            n = n,
            model = model,
            parameters = parameters
        )
    ) {

        result$status = "invalid_generated_values"

        return(result)
    }

    result$values = values

    result$n_generated = length(values)

    result$status = "generated"

    result$generated = TRUE

    result
}


#### 7. Original Variable Class Restoration ####

###### 7.1. Numerical Storage Restoration ####

.anon_univariate_restore_numeric = function(
    values,
    template
) {

    values = as.numeric(values)

    if (
        is.integer(template) &&
        all(values == floor(values)) &&
        all(values >= -.Machine$integer.max) &&
        all(values <= .Machine$integer.max)
    ) {

        return(
            as.integer(values)
        )
    }

    values
}


###### 7.2. Binary Variable Restoration ####

.anon_univariate_restore_binary = function(
    values,
    template
) {

    if (
        !all(values %in% c(0, 1))
    ) {

        return(NULL)
    }

    if (is.logical(template)) {

        return(
            as.logical(values)
        )
    }

    if (is.factor(template)) {

        original_levels = levels(template)

        index = as.integer(values) + 1L

        if (
            any(index > length(original_levels))
        ) {

            return(NULL)
        }

        return(
            factor(
                original_levels[index],
                levels = original_levels,
                ordered = is.ordered(template)
            )
        )
    }

    if (is.numeric(template)) {

        original_levels = sort(
            unique(
                template[is.finite(template)]
            )
        )

    } else if (is.character(template)) {

        original_levels = sort(
            unique(
                template[!is.na(template)]
            ),
            method = "radix"
        )

    } else {

        return(NULL)
    }

    index = as.integer(values) + 1L

    if (
        any(index > length(original_levels))
    ) {

        return(NULL)
    }

    result = original_levels[index]

    if (is.numeric(template)) {

        result = .anon_univariate_restore_numeric(
            values = result,
            template = template
        )
    }

    unname(result)
}


###### 7.3. Date Restoration ####

.anon_univariate_restore_date = function(values) {

    as.Date(
        values,
        origin = "1970-01-01"
    )
}


###### 7.4. Datetime Restoration ####

.anon_univariate_restore_datetime = function(
    values,
    template
) {

    timezone = attr(
        template,
        "tzone"
    )

    if (
        is.null(timezone) ||
        length(timezone) == 0L ||
        is.na(timezone[1])
    ) {

        timezone = ""

    } else {

        timezone = timezone[1]
    }

    result = as.POSIXct(
        values,
        origin = "1970-01-01",
        tz = timezone
    )

    if (inherits(template, "POSIXlt")) {

        result = as.POSIXlt(
            result,
            tz = timezone
        )
    }

    result
}


###### 7.5. Duration Restoration ####

.anon_univariate_restore_duration = function(
    values,
    template
) {

    result = as.difftime(
        values,
        units = "secs"
    )

    original_units = attr(
        template,
        "units"
    )

    if (!is.null(original_units)) {

        units(result) = original_units
    }

    result
}


###### 7.6. Variable Restoration Dispatch ####

.anon_univariate_restore = function(
    values,
    template,
    type
) {

    if (identical(type, "binary")) {

        return(
            .anon_univariate_restore_binary(
                values = values,
                template = template
            )
        )
    }

    if (inherits(template, "Date")) {

        return(
            .anon_univariate_restore_date(
                values
            )
        )
    }

    if (inherits(template, "POSIXt")) {

        return(
            .anon_univariate_restore_datetime(
                values = values,
                template = template
            )
        )
    }

    if (inherits(template, "difftime")) {

        return(
            .anon_univariate_restore_duration(
                values = values,
                template = template
            )
        )
    }

    if (is.numeric(template)) {

        return(
            .anon_univariate_restore_numeric(
                values = values,
                template = template
            )
        )
    }

    NULL
}


#### 8. Individual Variable Generation ####

###### 8.1. Empty Variable Generation Result ####

.anon_univariate_empty_variable = function(
    variable,
    type,
    n
) {

    list(
        variable = variable,
        type = type,
        model = NA_character_,
        status = "not_generated",
        generated = FALSE,
        n_requested = n,
        n_generated = 0L,
        class_preserved = NA,
        storage_preserved = NA,
        values = NULL
    )
}


###### 8.2. Variable Generation ####

.anon_generate_variable = function(
    template,
    fitted,
    n,
    seed = NULL,
    config = .anon_univariate_config()
) {

    .anon_univariate_validate_n(n)

    .anon_validate_seed(seed)

    config = do.call(
        .anon_univariate_config,
        config
    )

    result = .anon_univariate_empty_variable(
        variable = fitted$variable,
        type = fitted$type,
        n = n
    )

    if (
        identical(
            fitted$status,
            "identifier_excluded"
        ) ||
        identical(
            fitted$type,
            "identifier"
        )
    ) {

        result$status = "identifier_excluded"

        return(result)
    }

    if (
        !isTRUE(fitted$fitted) ||
        is.null(fitted$selected)
    ) {

        result$status = fitted$status

        return(result)
    }

    generation = .anon_generate_model(
        fit = fitted$selected,
        n = n,
        seed = seed,
        config = config
    )

    result$model = generation$model

    if (!generation$generated) {

        result$status = generation$status

        return(result)
    }

    if (
        !.anon_fitting_variable_support(
            x = generation$values,
            type = fitted$type
        )
    ) {

        result$status = "invalid_variable_support"

        return(result)
    }

    restored = tryCatch(

        withCallingHandlers(

            .anon_univariate_restore(
                values = generation$values,
                template = template,
                type = fitted$type
            ),

            warning = function(w) {

                stop(
                    "Variable restoration failed.",
                    call. = FALSE
                )
            }
        ),

        error = function(e) NULL
    )

    if (
        is.null(restored) ||
        length(restored) != n ||
        anyNA(restored)
    ) {

        result$status = "restoration_failed"

        return(result)
    }

    result$class_preserved = identical(
        class(restored),
        class(template)
    )

    result$storage_preserved = identical(
        typeof(restored),
        typeof(template)
    )

    result$values = restored

    result$n_generated = length(restored)

    result$status = "generated"

    result$generated = TRUE

    result
}


#### 9. Dataset Variable Selection ####

.anon_univariate_selection = function(
    data,
    variables = NULL
) {

    available = names(data)

    if (is.null(variables)) {

        return(available)
    }

    if (
        is.character(variables) &&
        length(variables) == 0L
    ) {

        return(
            character(0)
        )
    }

    requested = .anon_validate_selection(
        selection = variables,
        available = available,
        argument = "variables"
    )

    available[
        available %in% requested
    ]
}


#### 10. Generation Summary ####

.anon_univariate_summary = function(results) {

    rows = lapply(
        results,

        function(result) {

            data.frame(
                variable = result$variable,
                type = result$type,
                model = result$model,
                status = result$status,
                generated = result$generated,
                n_requested = result$n_requested,
                n_generated = result$n_generated,
                class_preserved = result$class_preserved,
                storage_preserved = result$storage_preserved,
                stringsAsFactors = FALSE
            )
        }
    )

    result = do.call(
        rbind,
        rows
    )

    rownames(result) = NULL

    result
}


#### 11. Synthetic Dataset Assembly ####

.anon_univariate_assemble = function(
    results,
    n
) {

    successful = Filter(
        function(result) {

            isTRUE(result$generated)
        },
        results
    )

    if (length(successful) == 0L) {

        return(
            data.frame()
        )
    }

    synthetic = data.frame(
        row.names = seq_len(n)
    )

    for (variable in names(successful)) {

        synthetic[[variable]] =
            successful[[variable]]$values
    }

    synthetic
}


#### 12. Generation Status ####

.anon_univariate_status = function(
    n_requested,
    n_generated
) {

    if (n_requested == 0L) {

        return("not_requested")
    }

    if (n_generated == 0L) {

        return("not_generated")
    }

    if (n_generated < n_requested) {

        return("partially_generated")
    }

    "generated"
}


#### 13. Generation Failure Handling ####

.anon_univariate_handle_failures = function(
    summary,
    config
) {

    failures = summary[
        !summary$generated &
            summary$status != "not_requested",
        ,
        drop = FALSE
    ]

    if (
        nrow(failures) > 0L &&
        identical(config$on_failure, "error")
    ) {

        stop(
            paste0(
                "Synthetic generation failed for: ",
                paste(
                    failures$variable,
                    collapse = ", "
                ),
                "."
            ),
            call. = FALSE
        )
    }

    invisible(TRUE)
}


#### 14. Main Univariate Generation Function ####

.anon_generate_univariate = function(
    data,
    n = nrow(data),
    variables = NULL,
    types = NULL,
    trials = NULL,
    seed = NULL,
    config = .anon_univariate_config(),
    fitting_config = .anon_fitting_config()
) {

    .anon_validate_data(data)

    .anon_univariate_validate_n(n)

    .anon_validate_seed(seed)

    config = do.call(
        .anon_univariate_config,
        config
    )

    fitting_config = do.call(
        .anon_fitting_config,
        fitting_config
    )

    data = as.data.frame(data)

    requested = .anon_univariate_selection(
        data = data,
        variables = variables
    )

    trials = .anon_fitting_trials(
        trials = trials,
        variables = names(data)
    )

    classification = .anon_detect_types(
        data = data,
        types = types
    )

    fitted_models = list()

    if (length(requested) > 0L) {

        fitted = .anon_fit_data(
            data = data[
                ,
                requested,
                drop = FALSE
            ],

            classification = classification,

            trials = trials[
                names(trials) %in% requested
            ],

            config = fitting_config
        )

        fitted_models = fitted$models
    }

    results = .anon_univariate_with_seed(
        seed = seed,

        fun = function() {

            lapply(
                names(data),

                function(variable) {

                    detail =
                        classification$details[[variable]]

                    if (!variable %in% requested) {

                        result =
                            .anon_univariate_empty_variable(
                                variable = variable,
                                type = detail$type,
                                n = 0L
                            )

                        result$status = "not_requested"

                        return(result)
                    }

                    .anon_generate_variable(
                        template = data[[variable]],
                        fitted = fitted_models[[variable]],
                        n = n,
                        seed = NULL,
                        config = config
                    )
                }
            )
        }
    )

    names(results) = names(data)

    summary = .anon_univariate_summary(
        results
    )

    .anon_univariate_handle_failures(
        summary = summary,
        config = config
    )

    synthetic = .anon_univariate_assemble(
        results = results,
        n = n
    )

    n_generated = sum(
        summary$generated
    )

    status = .anon_univariate_status(
        n_requested = length(requested),
        n_generated = n_generated
    )

    structure(

        list(
            status = status,

            data = synthetic,

            summary = summary,

            counts = list(
                n_original = nrow(data),
                n_requested = n,
                n_generated = nrow(synthetic),
                n_variables = ncol(data),
                n_variables_requested = length(requested),
                n_variables_generated = n_generated,
                n_variables_failed =
                    length(requested) - n_generated,
                n_variables_not_requested =
                    ncol(data) - length(requested)
            ),

            configuration = list(
                generation = config,
                fitting = fitting_config
            ),

            generation = list(
                method = "univariate",
                structure = "independent",
                dependence_preserved = FALSE,
                missingness_generated = FALSE,
                constraints_enforced = FALSE,
                seed = seed
            ),

            privacy = list(
                local_only = TRUE,
                original_columns_copied = FALSE,
                empirical_resampling_used = FALSE,
                potential_identifiers_excluded = TRUE,
                constant_reproduction_allowed =
                    config$allow_constant,
                binary_labels_may_be_retained = TRUE,
                differential_privacy = FALSE,
                guaranteed_anonymous = FALSE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_univariate_generation"
    )
}