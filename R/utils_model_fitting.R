######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Model Fitting Configuration ####

.anon_fitting_config = function(
    criterion = "AIC",
    min_complete = 5L,
    maxit = 500L,
    tolerance = 1e-8
) {

    .anon_validate_choice(
        value = criterion,
        choices = c("AIC", "BIC"),
        argument = "criterion"
    )

    .anon_validate_numeric(
        value = min_complete,
        argument = "min_complete",
        minimum = 2,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = maxit,
        argument = "maxit",
        minimum = 1,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = tolerance,
        argument = "tolerance",
        minimum = .Machine$double.eps,
        maximum = 0.01
    )

    list(
        criterion = criterion,
        min_complete = min_complete,
        maxit = maxit,
        tolerance = tolerance
    )
}


#### 2. Supported Distribution Models ####

###### 2.1. Continuous Models ####

.anon_fitting_continuous_models = function() {

    c(
        "normal",
        "lognormal",
        "exponential",
        "gamma",
        "weibull",
        "logistic",
        "beta"
    )
}


###### 2.2. Discrete Models ####

.anon_fitting_discrete_models = function() {

    c(
        "poisson",
        "negative_binomial",
        "geometric",
        "binomial",
        "bernoulli",
        "discretised_normal"
    )
}


###### 2.3. Supported Models ####

.anon_fitting_supported_models = function() {

    c(
        .anon_fitting_continuous_models(),
        .anon_fitting_discrete_models(),
        "constant"
    )
}


###### 2.4. Model Measurement Scale ####

.anon_fitting_model_scale = function(model) {

    if (
        model %in%
            .anon_fitting_continuous_models()
    ) {

        return("continuous")
    }

    if (
        model %in%
            .anon_fitting_discrete_models()
    ) {

        return("discrete")
    }

    if (identical(model, "constant")) {

        return("degenerate")
    }

    NA_character_
}


#### 3. Data Preparation ####

###### 3.1. Numerical Data Preparation ####

.anon_fitting_prepare_data = function(
    x,
    type
) {

    if (identical(type, "binary")) {

        return(
            .anon_dependence_binary(x)
        )
    }

    if (
        !type %in%
            .anon_dependence_numeric_types()
    ) {

        return(NULL)
    }

    if (
        !is.numeric(x) &&
        !inherits(x, "Date") &&
        !inherits(x, "POSIXt") &&
        !inherits(x, "difftime")
    ) {

        return(NULL)
    }

    .anon_dependence_numeric(x)
}


###### 3.2. Integer Support ####

.anon_fitting_is_integer = function(x) {

    length(x) > 0L &&
        all(is.finite(x)) &&
        all(x == floor(x)) &&
        all(abs(x) < 2^52)
}


###### 3.3. Finite Observations ####

.anon_fitting_finite = function(x) {

    x[is.finite(x)]
}


###### 3.4. Maximum Likelihood Standard Deviation ####

.anon_fitting_sd_mle = function(x) {

    if (
        length(x) < 2L ||
        any(!is.finite(x))
    ) {

        return(NA_real_)
    }

    scale = max(abs(x))

    if (scale == 0) {

        return(0)
    }

    scaled = x / scale

    scale * sqrt(
        mean(
            (scaled - mean(scaled))^2
        )
    )
}


###### 3.5. Variable Support Validation ####

.anon_fitting_variable_support = function(
    x,
    type
) {

    if (length(x) == 0L) {

        return(FALSE)
    }

    if (identical(type, "count")) {

        return(
            .anon_fitting_is_integer(x) &&
                all(x >= 0)
        )
    }

    if (identical(type, "proportion")) {

        return(
            all(x >= 0 & x <= 1)
        )
    }

    if (identical(type, "binary")) {

        return(
            all(x %in% c(0, 1))
        )
    }

    if (type %in% c("discrete", "date")) {

        return(
            .anon_fitting_is_integer(x)
        )
    }

    all(is.finite(x))
}


#### 4. Distribution Candidate Selection ####

.anon_fitting_candidates = function(
    type,
    trials = NULL
) {

    if (identical(type, "binary")) {

        return("bernoulli")
    }

    if (identical(type, "proportion")) {

        return("beta")
    }

    if (identical(type, "count")) {

        models = c(
            "poisson",
            "negative_binomial",
            "geometric"
        )

        if (!is.null(trials)) {

            models = c(
                models,
                "binomial"
            )
        }

        return(models)
    }

    if (identical(type, "discrete")) {

        models = c(
            "discretised_normal",
            "poisson",
            "negative_binomial",
            "geometric"
        )

        if (!is.null(trials)) {

            models = c(
                models,
                "binomial"
            )
        }

        return(models)
    }

    if (identical(type, "date")) {

        return(
            "discretised_normal"
        )
    }

    if (
        type %in% c(
            "continuous",
            "datetime",
            "duration"
        )
    ) {

        return(
            c(
                "normal",
                "lognormal",
                "exponential",
                "gamma",
                "weibull",
                "logistic"
            )
        )
    }

    character(0)
}


#### 5. Distribution Support Validation ####

###### 5.1. Binomial Trial Validation ####

.anon_fitting_validate_trials = function(trials) {

    if (is.null(trials)) {

        return(invisible(TRUE))
    }

    .anon_validate_numeric(
        value = trials,
        argument = "trials",
        minimum = 1,
        maximum = 2^52 - 1,
        integer = TRUE
    )

    invisible(TRUE)
}


###### 5.2. Distribution-Specific Support ####

.anon_fitting_model_support = function(
    x,
    model,
    trials = NULL
) {

    if (
        length(x) == 0L ||
        any(!is.finite(x))
    ) {

        return(FALSE)
    }

    switch(
        model,

        normal = TRUE,

        logistic = TRUE,

        lognormal = all(x > 0),

        exponential = all(x >= 0),

        gamma = all(x > 0),

        weibull = all(x > 0),

        beta = all(x > 0 & x < 1),

        poisson = (
            .anon_fitting_is_integer(x) &&
                all(x >= 0)
        ),

        negative_binomial = (
            .anon_fitting_is_integer(x) &&
                all(x >= 0)
        ),

        geometric = (
            .anon_fitting_is_integer(x) &&
                all(x >= 0)
        ),

        binomial = (
            !is.null(trials) &&
                .anon_fitting_is_integer(x) &&
                all(x >= 0 & x <= trials)
        ),

        bernoulli = all(
            x %in% c(0, 1)
        ),

        discretised_normal =
            .anon_fitting_is_integer(x),

        constant =
            length(unique(x)) == 1L,

        FALSE
    )
}


#### 6. Discretised Normal Distribution ####

###### 6.1. Stable Logarithmic Difference ####

.anon_fitting_log_difference = function(
    log_a,
    log_b
) {

    result = rep(
        -Inf,
        length(log_a)
    )

    valid = is.finite(log_a) &
        !is.na(log_b) &
        log_b < log_a

    result[valid] = log_a[valid] +
        log(
            -expm1(
                log_b[valid] -
                    log_a[valid]
            )
        )

    result
}


###### 6.2. Discretised Normal Log Probability ####

.anon_fitting_d_discretised_normal = function(
    x,
    mean,
    sd
) {

    if (
        !is.finite(mean) ||
        !is.finite(sd) ||
        sd <= 0
    ) {

        return(
            rep(-Inf, length(x))
        )
    }

    midpoint = x - mean

    lower = (midpoint - 0.5) / sd

    upper = (midpoint + 0.5) / sd

    result = rep(
        -Inf,
        length(x)
    )

    left = midpoint < 0

    if (any(left)) {

        result[left] =
            .anon_fitting_log_difference(

                log_a = stats::pnorm(
                    upper[left],
                    log.p = TRUE
                ),

                log_b = stats::pnorm(
                    lower[left],
                    log.p = TRUE
                )
            )
    }

    if (any(!left)) {

        result[!left] =
            .anon_fitting_log_difference(

                log_a = stats::pnorm(
                    lower[!left],
                    lower.tail = FALSE,
                    log.p = TRUE
                ),

                log_b = stats::pnorm(
                    upper[!left],
                    lower.tail = FALSE,
                    log.p = TRUE
                )
            )
    }

    result
}


###### 6.3. Discretised Normal Cumulative Probability ####

.anon_fitting_p_discretised_normal = function(
    q,
    mean,
    sd
) {

    stats::pnorm(
        (
            (floor(q) - mean) + 0.5
        ) / sd
    )
}


#### 7. Distribution Likelihood Functions ####

###### 7.1. Log-Density and Log-Probability Functions ####

.anon_fitting_log_density = function(
    x,
    model,
    parameters
) {

    p = parameters

    suppressWarnings(

        switch(
            model,

            normal = stats::dnorm(
                x,
                mean = p$mean,
                sd = p$sd,
                log = TRUE
            ),

            lognormal = stats::dlnorm(
                x,
                meanlog = p$meanlog,
                sdlog = p$sdlog,
                log = TRUE
            ),

            exponential = stats::dexp(
                x,
                rate = p$rate,
                log = TRUE
            ),

            gamma = stats::dgamma(
                x,
                shape = p$shape,
                scale = p$scale,
                log = TRUE
            ),

            weibull = stats::dweibull(
                x,
                shape = p$shape,
                scale = p$scale,
                log = TRUE
            ),

            logistic = stats::dlogis(
                x,
                location = p$location,
                scale = p$scale,
                log = TRUE
            ),

            beta = stats::dbeta(
                x,
                shape1 = p$shape1,
                shape2 = p$shape2,
                log = TRUE
            ),

            poisson = stats::dpois(
                x,
                lambda = p$lambda,
                log = TRUE
            ),

            negative_binomial = stats::dnbinom(
                x,
                size = p$size,
                mu = p$mu,
                log = TRUE
            ),

            geometric = stats::dgeom(
                x,
                prob = p$prob,
                log = TRUE
            ),

            binomial = stats::dbinom(
                x,
                size = p$size,
                prob = p$prob,
                log = TRUE
            ),

            bernoulli = stats::dbinom(
                x,
                size = 1,
                prob = p$prob,
                log = TRUE
            ),

            discretised_normal =
                .anon_fitting_d_discretised_normal(
                    x = x,
                    mean = p$mean,
                    sd = p$sd
                ),

            constant = ifelse(
                x == p$value,
                0,
                -Inf
            ),

            rep(NA_real_, length(x))
        )
    )
}


###### 7.2. Log-Likelihood ####

.anon_fitting_loglik = function(
    x,
    model,
    parameters
) {

    values = .anon_fitting_log_density(
        x = x,
        model = model,
        parameters = parameters
    )

    if (
        length(values) != length(x) ||
        any(!is.finite(values))
    ) {

        return(-Inf)
    }

    result = sum(values)

    if (!is.finite(result)) {

        return(-Inf)
    }

    result
}


###### 7.3. Negative Log-Likelihood ####

.anon_fitting_negative_loglik = function(
    x,
    model,
    parameters
) {

    result = .anon_fitting_loglik(
        x = x,
        model = model,
        parameters = parameters
    )

    if (!is.finite(result)) {

        return(1e100)
    }

    -result
}


#### 8. Cumulative Distribution Functions ####

.anon_fitting_cdf = function(
    q,
    model,
    parameters
) {

    p = parameters

    suppressWarnings(

        switch(
            model,

            normal = stats::pnorm(
                q,
                p$mean,
                p$sd
            ),

            lognormal = stats::plnorm(
                q,
                p$meanlog,
                p$sdlog
            ),

            exponential = stats::pexp(
                q,
                p$rate
            ),

            gamma = stats::pgamma(
                q,
                shape = p$shape,
                scale = p$scale
            ),

            weibull = stats::pweibull(
                q,
                p$shape,
                p$scale
            ),

            logistic = stats::plogis(
                q,
                p$location,
                p$scale
            ),

            beta = stats::pbeta(
                q,
                p$shape1,
                p$shape2
            ),

            poisson = stats::ppois(
                q,
                p$lambda
            ),

            negative_binomial = stats::pnbinom(
                q,
                size = p$size,
                mu = p$mu
            ),

            geometric = stats::pgeom(
                q,
                p$prob
            ),

            binomial = stats::pbinom(
                q,
                p$size,
                p$prob
            ),

            bernoulli = stats::pbinom(
                q,
                size = 1,
                prob = p$prob
            ),

            discretised_normal =
                .anon_fitting_p_discretised_normal(
                    q,
                    p$mean,
                    p$sd
                ),

            constant = as.numeric(
                q >= p$value
            ),

            rep(NA_real_, length(q))
        )
    )
}


#### 9. Information Criteria ####

###### 9.1. Akaike Information Criterion ####

.anon_fitting_aic = function(
    loglik,
    k
) {

    -2 * loglik + 2 * k
}


###### 9.2. Bayesian Information Criterion ####

.anon_fitting_bic = function(
    loglik,
    k,
    n
) {

    -2 * loglik + log(n) * k
}


###### 9.3. Parameter Counting ####

.anon_fitting_parameter_count = function(model) {

    switch(
        model,

        normal = 2L,

        lognormal = 2L,

        exponential = 1L,

        gamma = 2L,

        weibull = 2L,

        logistic = 2L,

        beta = 2L,

        poisson = 1L,

        negative_binomial = 2L,

        geometric = 1L,

        binomial = 1L,

        bernoulli = 1L,

        discretised_normal = 2L,

        constant = 0L,

        NA_integer_
    )
}


#### 10. Goodness-of-Fit Diagnostics ####

###### 10.1. Empirical Cumulative Distribution ####

.anon_fitting_empirical_cdf = function(x) {

    observations = rle(
        sort(x)
    )

    right = cumsum(
        observations$lengths
    ) / length(x)

    left = c(
        0,
        head(right, -1L)
    )

    list(
        values = observations$values,
        left = left,
        right = right
    )
}


###### 10.2. Maximum CDF Distance ####

.anon_fitting_cdf_distance = function(
    x,
    model,
    parameters
) {

    if (length(x) == 0L) {

        return(NA_real_)
    }

    empirical = .anon_fitting_empirical_cdf(x)

    fitted_right = .anon_fitting_cdf(
        q = empirical$values,
        model = model,
        parameters = parameters
    )

    scale = .anon_fitting_model_scale(model)

    if (identical(scale, "discrete")) {

        fitted_left = .anon_fitting_cdf(
            q = empirical$values - 1,
            model = model,
            parameters = parameters
        )

    } else if (identical(scale, "degenerate")) {

        fitted_left = as.numeric(
            empirical$values > parameters$value
        )

    } else {

        fitted_left = fitted_right
    }

    if (
        any(!is.finite(fitted_left)) ||
        any(!is.finite(fitted_right))
    ) {

        return(NA_real_)
    }

    max(
        abs(empirical$left - fitted_left),
        abs(empirical$right - fitted_right)
    )
}


#### 11. Numerical Optimisation ####

.anon_fitting_optimise = function(
    initial,
    decode,
    x,
    model,
    config
) {

    objective = function(theta) {

        parameters = decode(theta)

        if (
            any(!is.finite(
                unlist(parameters)
            ))
        ) {

            return(1e100)
        }

        .anon_fitting_negative_loglik(
            x = x,
            model = model,
            parameters = parameters
        )
    }

    if (
        any(!is.finite(initial)) ||
        objective(initial) >= 1e100
    ) {

        return(
            list(
                status = "invalid_initial_parameters",
                parameters = NULL,
                convergence = NA_integer_
            )
        )
    }

    fit = tryCatch(

        suppressWarnings(

            stats::optim(
                par = initial,
                fn = objective,
                method = "BFGS",
                control = list(
                    maxit = config$maxit,
                    reltol = config$tolerance
                )
            )
        ),

        error = function(e) NULL
    )

    if (is.null(fit)) {

        return(
            list(
                status = "optimization_failed",
                parameters = NULL,
                convergence = NA_integer_
            )
        )
    }

    if (
        fit$convergence != 0L ||
        !is.finite(fit$value) ||
        fit$value >= 1e100
    ) {

        return(
            list(
                status = "optimization_failed",
                parameters = NULL,
                convergence = fit$convergence
            )
        )
    }

    parameters = decode(fit$par)

    if (
        any(!is.finite(
            unlist(parameters)
        ))
    ) {

        return(
            list(
                status = "invalid_parameters",
                parameters = NULL,
                convergence = fit$convergence
            )
        )
    }

    list(
        status = "fitted",
        parameters = parameters,
        convergence = fit$convergence
    )
}


#### 12. Closed-Form Parameter Estimation ####

.anon_fitting_closed_form = function(
    x,
    model,
    trials = NULL
) {

    parameters = switch(

        model,

        normal = list(
            mean = mean(x),
            sd = .anon_fitting_sd_mle(x)
        ),

        lognormal = list(
            meanlog = mean(log(x)),
            sdlog = .anon_fitting_sd_mle(log(x))
        ),

        exponential = list(
            rate = 1 / mean(x)
        ),

        poisson = list(
            lambda = mean(x)
        ),

        geometric = list(
            prob = 1 / (1 + mean(x))
        ),

        binomial = list(
            size = trials,
            prob = mean(x) / trials
        ),

        bernoulli = list(
            prob = mean(x)
        ),

        constant = list(
            value = x[1]
        ),

        NULL
    )

    if (is.null(parameters)) {

        return(NULL)
    }

    list(
        status = "fitted",
        parameters = parameters,
        convergence = 0L
    )
}


#### 13. Numerical Parameter Estimation ####

###### 13.1. Gamma Distribution ####

.anon_fitting_gamma = function(
    x,
    config
) {

    mean_x = mean(x)

    sd_x = .anon_fitting_sd_mle(x)

    shape = (mean_x / sd_x)^2

    if (
        !is.finite(shape) ||
        shape <= 0
    ) {

        shape = 1
    }

    shape = max(
        1e-4,
        min(1e6, shape)
    )

    scale = mean_x / shape

    .anon_fitting_optimise(
        initial = log(
            c(shape, scale)
        ),

        decode = function(theta) {

            list(
                shape = exp(theta[1]),
                scale = exp(theta[2])
            )
        },

        x = x,
        model = "gamma",
        config = config
    )
}


###### 13.2. Weibull Distribution ####

.anon_fitting_weibull = function(
    x,
    config
) {

    log_x = log(x)

    sd_log = .anon_fitting_sd_mle(log_x)

    shape = pi /
        (sqrt(6) * sd_log)

    if (
        !is.finite(shape) ||
        shape <= 0
    ) {

        shape = 1
    }

    shape = max(
        1e-4,
        min(1e6, shape)
    )

    log_scale = mean(log_x) +
        0.5772156649015329 / shape

    .anon_fitting_optimise(
        initial = c(
            log(shape),
            log_scale
        ),

        decode = function(theta) {

            list(
                shape = exp(theta[1]),
                scale = exp(theta[2])
            )
        },

        x = x,
        model = "weibull",
        config = config
    )
}


###### 13.3. Beta Distribution ####

.anon_fitting_beta = function(
    x,
    config
) {

    mean_x = mean(x)

    variance = .anon_fitting_sd_mle(x)^2

    concentration = (
        mean_x * (1 - mean_x) / variance
    ) - 1

    if (
        !is.finite(concentration) ||
        concentration <= 0
    ) {

        concentration = 2
    }

    concentration = max(
        1e-4,
        min(1e6, concentration)
    )

    shape1 = max(
        1e-6,
        mean_x * concentration
    )

    shape2 = max(
        1e-6,
        (1 - mean_x) * concentration
    )

    .anon_fitting_optimise(
        initial = log(
            c(shape1, shape2)
        ),

        decode = function(theta) {

            list(
                shape1 = exp(theta[1]),
                shape2 = exp(theta[2])
            )
        },

        x = x,
        model = "beta",
        config = config
    )
}


###### 13.4. Logistic Distribution ####

.anon_fitting_logistic = function(
    x,
    config
) {

    center = mean(x)

    spread = .anon_fitting_sd_mle(x)

    initial = c(
        0,
        log(sqrt(3) / pi)
    )

    .anon_fitting_optimise(
        initial = initial,

        decode = function(theta) {

            list(
                location = center +
                    spread * theta[1],

                scale = spread *
                    exp(theta[2])
            )
        },

        x = x,
        model = "logistic",
        config = config
    )
}


###### 13.5. Negative Binomial Distribution ####

.anon_fitting_negative_binomial = function(
    x,
    config
) {

    mu = mean(x)

    variance = .anon_fitting_sd_mle(x)^2

    # A finite dispersion estimate may not be
    # supported when the data are underdispersed.

    if (
        !is.finite(variance) ||
        variance <= mu
    ) {

        return(
            list(
                status = "dispersion_not_supported",
                parameters = NULL,
                convergence = NA_integer_
            )
        )
    }

    objective = function(log_size) {

        .anon_fitting_negative_loglik(
            x = x,
            model = "negative_binomial",
            parameters = list(
                size = exp(log_size),
                mu = mu
            )
        )
    }

    bounds = log(
        c(1e-6, 1e8)
    )

    fit = tryCatch(

        stats::optimize(
            f = objective,
            interval = bounds,
            tol = config$tolerance
        ),

        error = function(e) NULL
    )

    if (
        is.null(fit) ||
        !is.finite(fit$objective) ||
        fit$objective >= 1e100
    ) {

        return(
            list(
                status = "optimization_failed",
                parameters = NULL,
                convergence = NA_integer_
            )
        )
    }

    if (
        abs(fit$minimum - bounds[1]) < 1e-3 ||
        abs(fit$minimum - bounds[2]) < 1e-3
    ) {

        return(
            list(
                status = "boundary_solution",
                parameters = NULL,
                convergence = NA_integer_
            )
        )
    }

    list(
        status = "fitted",
        parameters = list(
            size = exp(fit$minimum),
            mu = mu
        ),
        convergence = NA_integer_
    )
}


###### 13.6. Discretised Normal Distribution ####

.anon_fitting_discretised_normal = function(
    x,
    config
) {

    center = mean(x)

    spread = .anon_fitting_sd_mle(x)

    .anon_fitting_optimise(
        initial = c(0, 0),

        decode = function(theta) {

            list(
                mean = center +
                    spread * theta[1],

                sd = spread *
                    exp(theta[2])
            )
        },

        x = x,
        model = "discretised_normal",
        config = config
    )
}


#### 14. Model Estimation Dispatch ####

.anon_fitting_estimate = function(
    x,
    model,
    trials = NULL,
    config = .anon_fitting_config()
) {

    closed_form = .anon_fitting_closed_form(
        x = x,
        model = model,
        trials = trials
    )

    if (!is.null(closed_form)) {

        return(closed_form)
    }

    switch(
        model,

        gamma = .anon_fitting_gamma(
            x,
            config
        ),

        weibull = .anon_fitting_weibull(
            x,
            config
        ),

        beta = .anon_fitting_beta(
            x,
            config
        ),

        logistic = .anon_fitting_logistic(
            x,
            config
        ),

        negative_binomial =
            .anon_fitting_negative_binomial(
                x,
                config
            ),

        discretised_normal =
            .anon_fitting_discretised_normal(
                x,
                config
            ),

        list(
            status = "unsupported_model",
            parameters = NULL,
            convergence = NA_integer_
        )
    )
}


#### 15. Individual Distribution Fitting ####

###### 15.1. Empty Model Result ####

.anon_fitting_empty_model = function(
    model,
    n
) {

    list(
        model = model,
        scale = .anon_fitting_model_scale(model),
        status = "not_fitted",
        parameters = NULL,
        n = n,
        k = .anon_fitting_parameter_count(model),
        loglik = NA_real_,
        aic = NA_real_,
        bic = NA_real_,
        cdf_distance = NA_real_,
        convergence = NA_integer_,
        fitted = FALSE
    )
}


###### 15.2. Fit Individual Model ####

.anon_fit_model = function(
    x,
    model,
    trials = NULL,
    config = .anon_fitting_config()
) {

    .anon_validate_choice(
        value = model,
        choices = .anon_fitting_supported_models(),
        argument = "model"
    )

    .anon_fitting_validate_trials(trials)

    x = .anon_fitting_finite(x)

    result = .anon_fitting_empty_model(
        model = model,
        n = length(x)
    )

    if (
        length(x) < config$min_complete
    ) {

        result$status =
            "insufficient_observations"

        return(result)
    }

    if (
        !.anon_fitting_model_support(
            x = x,
            model = model,
            trials = trials
        )
    ) {

        result$status =
            "incompatible_support"

        return(result)
    }

    if (
        length(unique(x)) == 1L &&
        model != "constant"
    ) {

        result$status =
            "constant_variable"

        return(result)
    }

    estimation = .anon_fitting_estimate(
        x = x,
        model = model,
        trials = trials,
        config = config
    )

    result$convergence =
        estimation$convergence

    if (
        estimation$status != "fitted"
    ) {

        result$status = estimation$status

        return(result)
    }

    parameters = estimation$parameters

    if (
        any(!is.finite(
            unlist(parameters)
        ))
    ) {

        result$status =
            "invalid_parameters"

        return(result)
    }

    loglik = .anon_fitting_loglik(
        x = x,
        model = model,
        parameters = parameters
    )

    if (!is.finite(loglik)) {

        result$status =
            "invalid_likelihood"

        return(result)
    }

    result$parameters = parameters

    result$loglik = loglik

    if (model != "constant") {

        result$aic = .anon_fitting_aic(
            loglik,
            result$k
        )

        result$bic = .anon_fitting_bic(
            loglik,
            result$k,
            result$n
        )

        if (
            !is.finite(result$aic) ||
            !is.finite(result$bic)
        ) {

            result$status =
                "invalid_information_criterion"

            return(result)
        }
    }

    result$cdf_distance =
        .anon_fitting_cdf_distance(
            x = x,
            model = model,
            parameters = parameters
        )

    result$status = "fitted"

    result$fitted = TRUE

    result
}


#### 16. Model Comparison ####

###### 16.1. Empty Comparison Table ####

.anon_fitting_empty_comparison = function() {

    data.frame(
        model = character(0),
        scale = character(0),
        status = character(0),
        n = integer(0),
        k = integer(0),
        loglik = numeric(0),
        aic = numeric(0),
        bic = numeric(0),
        cdf_distance = numeric(0),
        fitted = logical(0),
        selected = logical(0),
        stringsAsFactors = FALSE
    )
}


###### 16.2. Model Comparison Table ####

.anon_fitting_comparison = function(fits) {

    if (length(fits) == 0L) {

        return(
            .anon_fitting_empty_comparison()
        )
    }

    results = lapply(
        fits,
        function(fit) {

            data.frame(
                model = fit$model,
                scale = fit$scale,
                status = fit$status,
                n = fit$n,
                k = fit$k,
                loglik = fit$loglik,
                aic = fit$aic,
                bic = fit$bic,
                cdf_distance = fit$cdf_distance,
                fitted = fit$fitted,
                selected = FALSE,
                stringsAsFactors = FALSE
            )
        }
    )

    result = do.call(
        rbind,
        results
    )

    rownames(result) = NULL

    result
}


###### 16.3. Best Model Selection ####

.anon_fitting_select_model = function(
    fits,
    criterion = "AIC"
) {

    if (length(fits) == 0L) {

        return(NULL)
    }

    successful = Filter(
        function(fit) isTRUE(fit$fitted),
        fits
    )

    if (length(successful) == 0L) {

        return(NULL)
    }

    scales = unique(
        vapply(
            successful,
            function(fit) fit$scale,
            character(1)
        )
    )

    sample_sizes = unique(
        vapply(
            successful,
            function(fit) as.numeric(fit$n),
            numeric(1)
        )
    )

    # Only compare likelihoods based on the
    # same measurement scale and sample size.

    if (
        length(scales) != 1L ||
        length(sample_sizes) != 1L
    ) {

        return(NULL)
    }

    if (
        identical(scales, "degenerate") &&
        length(successful) == 1L
    ) {

        return(successful[[1L]])
    }

    criterion = tolower(criterion)

    values = vapply(
        successful,
        function(fit) fit[[criterion]],
        numeric(1)
    )

    values[!is.finite(values)] = Inf

    if (all(is.infinite(values))) {

        return(NULL)
    }

    successful[[which.min(values)]]
}


#### 17. Individual Variable Fitting ####

###### 17.1. Empty Variable Model ####

.anon_fitting_empty_variable = function(
    variable,
    type,
    n_total
) {

    list(
        variable = variable,
        type = type,
        status = "not_fitted",
        n_total = n_total,
        n_used = NA_integer_,
        n_excluded = NA_integer_,
        candidates = character(0),
        fits = list(),
        comparison = .anon_fitting_empty_comparison(),
        selected = NULL,
        fitted = FALSE
    )
}


###### 17.2. Variable Fitting ####

.anon_fit_variable = function(
    x,
    variable,
    type,
    potential_identifier = FALSE,
    trials = NULL,
    config = .anon_fitting_config()
) {

    result = .anon_fitting_empty_variable(
        variable = variable,
        type = type,
        n_total = length(x)
    )

    .anon_fitting_validate_trials(trials)

    if (
        isTRUE(potential_identifier) ||
        identical(type, "identifier")
    ) {

        result$status =
            "identifier_excluded"

        return(result)
    }

    if (
        type %in% c("nominal", "ordinal")
    ) {

        result$status =
            "categorical_model_deferred"

        return(result)
    }

    prepared = .anon_fitting_prepare_data(
        x = x,
        type = type
    )

    if (is.null(prepared)) {

        result$status =
            "unsupported_type_or_encoding"

        return(result)
    }

    x = .anon_fitting_finite(prepared)

    result$n_used = length(x)

    result$n_excluded =
        result$n_total - result$n_used

    if (
        length(x) < config$min_complete
    ) {

        result$status =
            "insufficient_observations"

        return(result)
    }

    if (
        !.anon_fitting_variable_support(
            x = x,
            type = type
        )
    ) {

        result$status =
            "invalid_variable_support"

        return(result)
    }

    if (
        length(unique(x)) == 1L
    ) {

        candidates = "constant"

    } else {

        candidates =
            .anon_fitting_candidates(
                type = type,
                trials = trials
            )
    }

    result$candidates = candidates

    fits = lapply(
        candidates,
        function(model) {

            .anon_fit_model(
                x = x,
                model = model,
                trials = trials,
                config = config
            )
        }
    )

    names(fits) = candidates

    result$fits = fits

    result$comparison =
        .anon_fitting_comparison(fits)

    result$selected =
        .anon_fitting_select_model(
            fits = fits,
            criterion = config$criterion
        )

    if (is.null(result$selected)) {

        result$status =
            "no_suitable_model"

        return(result)
    }

    result$comparison$selected =
        result$comparison$model ==
            result$selected$model

    result$status = "fitted"

    result$fitted = TRUE

    result
}


#### 18. Dataset-Level Model Fitting ####

###### 18.1. Model Fitting Summary ####

.anon_fitting_summary = function(models) {

    results = lapply(
        models,
        function(model) {

            selected = model$selected

            data.frame(
                variable = model$variable,
                type = model$type,
                status = model$status,
                n_total = model$n_total,
                n_used = model$n_used,
                n_excluded = model$n_excluded,

                selected_model = if (
                    is.null(selected)
                ) {

                    NA_character_

                } else {

                    selected$model
                },

                aic = if (
                    is.null(selected)
                ) {

                    NA_real_

                } else {

                    selected$aic
                },

                bic = if (
                    is.null(selected)
                ) {

                    NA_real_

                } else {

                    selected$bic
                },

                fitted = model$fitted,

                stringsAsFactors = FALSE
            )
        }
    )

    result = do.call(
        rbind,
        results
    )

    rownames(result) = NULL

    result
}


###### 18.2. Known Binomial Trials ####

.anon_fitting_trials = function(
    trials,
    variables
) {

    if (is.null(trials)) {

        return(
            stats::setNames(
                numeric(0),
                character(0)
            )
        )
    }

    if (!is.numeric(trials)) {

        stop(
            "trials must be a named numerical vector.",
            call. = FALSE
        )
    }

    if (
        is.null(names(trials)) ||
        anyNA(names(trials)) ||
        any(names(trials) == "") ||
        anyDuplicated(names(trials)) ||
        !all(names(trials) %in% variables)
    ) {

        stop(
            "trials must contain valid and unique variable names.",
            call. = FALSE
        )
    }

    for (value in trials) {

        .anon_fitting_validate_trials(value)
    }

    trials
}


###### 18.3. Main Dataset Fitting Function ####

.anon_fit_data = function(
    data,
    types = NULL,
    classification = NULL,
    trials = NULL,
    config = .anon_fitting_config()
) {

    .anon_validate_data(data)

    config = do.call(
        .anon_fitting_config,
        config
    )

    trials = .anon_fitting_trials(
        trials = trials,
        variables = names(data)
    )

    if (is.null(classification)) {

        classification = .anon_detect_types(
            data = data,
            types = types
        )
    }

    variables = names(data)

    models = lapply(
        variables,
        function(variable) {

            detail =
                classification$details[[variable]]

            variable_trials = NULL

            if (variable %in% names(trials)) {

                variable_trials =
                    trials[[variable]]
            }

            .anon_fit_variable(
                x = data[[variable]],
                variable = variable,
                type = detail$type,
                potential_identifier =
                    detail$potential_identifier,
                trials = variable_trials,
                config = config
            )
        }
    )

    names(models) = variables

    summary = .anon_fitting_summary(models)

    structure(
        list(
            status = "model_fitting_completed",

            models = models,

            summary = summary,

            counts = list(
                n_variables = ncol(data),
                n_fitted = sum(summary$fitted),
                n_not_fitted = sum(!summary$fitted)
            ),

            configuration = config,

            privacy = list(
                local_only = TRUE,
                aggregate_only = TRUE,
                raw_observations_retained = FALSE,
                potential_identifiers_excluded = TRUE,
                empirical_resampling_used = FALSE,
                differential_privacy = FALSE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_model_fitting"
    )
}