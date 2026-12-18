######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Dependence Configuration ####

.anon_dependence_config = function(
    min_complete = 3L,
    max_categories = 50L,
    max_kendall_n = 5000L,
    matrix_use = "pairwise.complete.obs",
    tolerance = 1e-8
) {

    .anon_validate_numeric(
        value = min_complete,
        argument = "min_complete",
        minimum = 2,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = max_categories,
        argument = "max_categories",
        minimum = 2,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = max_kendall_n,
        argument = "max_kendall_n",
        minimum = 2,
        integer = TRUE
    )

    .anon_validate_choice(
        value = matrix_use,
        choices = c(
            "pairwise.complete.obs",
            "complete.obs"
        ),
        argument = "matrix_use"
    )

    .anon_validate_numeric(
        value = tolerance,
        argument = "tolerance",
        minimum = .Machine$double.eps,
        maximum = 1
    )

    list(
        min_complete = min_complete,
        max_categories = max_categories,
        max_kendall_n = max_kendall_n,
        matrix_use = matrix_use,
        tolerance = tolerance
    )
}


#### 2. Supported Variable Types ####

###### 2.1. Numerical Types ####

.anon_dependence_numeric_types = function() {

    c(
        "continuous",
        "discrete",
        "count",
        "proportion",
        "date",
        "datetime",
        "duration"
    )
}


###### 2.2. Categorical Types ####

.anon_dependence_categorical_types = function() {

    c(
        "binary",
        "nominal",
        "ordinal"
    )
}


###### 2.3. Supported Types ####

.anon_dependence_supported_types = function() {

    c(
        .anon_dependence_numeric_types(),
        .anon_dependence_categorical_types()
    )
}


#### 3. Internal Variable Preparation ####

###### 3.1. Numerical Conversion ####

.anon_dependence_numeric = function(x) {

    if (inherits(x, "difftime")) {

        result = as.numeric(
            x,
            units = "secs"
        )

    } else {

        result = as.numeric(x)
    }

    result[!is.finite(result)] = NA_real_

    result
}


###### 3.2. Binary Encoding ####

.anon_dependence_binary = function(x) {

    if (is.logical(x)) {

        return(
            as.numeric(x)
        )
    }

    if (is.factor(x)) {

        if (nlevels(x) > 2L) {
            return(NULL)
        }

        return(
            as.numeric(x) - 1
        )
    }

    if (is.numeric(x)) {

        x = .anon_dependence_numeric(x)

        levels = sort(
            unique(x[!is.na(x)])
        )

    } else if (is.character(x)) {

        levels = sort(
            unique(x[!is.na(x)]),
            method = "radix"
        )

    } else {

        return(NULL)
    }

    if (length(levels) > 2L) {
        return(NULL)
    }

    as.numeric(
        match(x, levels)
    ) - 1
}


###### 3.3. Nominal Encoding ####

.anon_dependence_nominal = function(x) {

    valid = !is.na(x)

    if (
        is.numeric(x) ||
        inherits(x, "Date") ||
        inherits(x, "POSIXt") ||
        inherits(x, "difftime")
    ) {

        valid = valid & is.finite(
            as.numeric(x)
        )
    }

    result = rep(
        NA_real_,
        length(x)
    )

    levels = unique(
        x[valid]
    )

    result[valid] = match(
        x[valid],
        levels
    )

    result
}


###### 3.4. Ordinal Encoding ####

.anon_dependence_ordinal = function(x) {

    if (is.factor(x)) {

        return(
            as.numeric(x)
        )
    }

    if (
        is.numeric(x) ||
        is.logical(x)
    ) {

        return(
            .anon_dependence_numeric(x)
        )
    }

    # Character variables have no inherent ordinal ordering.

    NULL
}


###### 3.5. Variable Preparation ####

.anon_dependence_prepare_variable = function(
    x,
    type
) {

    if (type %in% .anon_dependence_numeric_types()) {

        return(
            .anon_dependence_numeric(x)
        )
    }

    if (identical(type, "binary")) {

        return(
            .anon_dependence_binary(x)
        )
    }

    if (identical(type, "nominal")) {

        return(
            .anon_dependence_nominal(x)
        )
    }

    if (identical(type, "ordinal")) {

        return(
            .anon_dependence_ordinal(x)
        )
    }

    NULL
}


#### 4. Pairwise Complete Observations ####

###### 4.1. Complete Observation Indicator ####

.anon_dependence_pairwise_complete = function(
    x,
    y
) {

    is.finite(x) & is.finite(y)
}


###### 4.2. Pairwise Data Extraction ####

.anon_dependence_pair_data = function(
    x,
    y
) {

    if (
        is.null(x) ||
        is.null(y)
    ) {

        return(NULL)
    }

    complete = .anon_dependence_pairwise_complete(
        x = x,
        y = y
    )

    list(
        x = x[complete],
        y = y[complete],
        n_total = length(x),
        n_complete = sum(complete),
        n_incomplete = sum(!complete)
    )
}


###### 4.3. Constant Variable Detection ####

.anon_dependence_constant = function(x) {

    x = x[is.finite(x)]

    length(unique(x)) <= 1L
}


###### 4.4. Association Measure Validation ####

.anon_dependence_valid_pair = function(
    x,
    y,
    min_complete = 3L
) {

    if (length(x) != length(y)) {
        return(FALSE)
    }

    if (length(x) < min_complete) {
        return(FALSE)
    }

    if (
        any(!is.finite(x)) ||
        any(!is.finite(y))
    ) {
        return(FALSE)
    }

    if (
        .anon_dependence_constant(x) ||
        .anon_dependence_constant(y)
    ) {
        return(FALSE)
    }

    TRUE
}


#### 5. Numerical Association Measures ####

###### 5.1. Safe Correlation ####

.anon_dependence_cor = function(
    x,
    y,
    method = "pearson",
    min_complete = 3L
) {

    if (
        !.anon_dependence_valid_pair(
            x = x,
            y = y,
            min_complete = min_complete
        )
    ) {

        return(NA_real_)
    }

    # Scaling protects Pearson correlation against
    # overflow and underflow for extreme numerical values.

    if (identical(method, "pearson")) {

        x = x / max(abs(x))

        y = y / max(abs(y))
    }

    result = suppressWarnings(
        stats::cor(
            x = x,
            y = y,
            method = method
        )
    )

    if (!is.finite(result)) {

        return(NA_real_)
    }

    max(
        -1,
        min(1, result)
    )
}


###### 5.2. Pearson Correlation ####

.anon_dependence_pearson = function(
    x,
    y,
    min_complete = 3L
) {

    .anon_dependence_cor(
        x = x,
        y = y,
        method = "pearson",
        min_complete = min_complete
    )
}


###### 5.3. Spearman Correlation ####

.anon_dependence_spearman = function(
    x,
    y,
    min_complete = 3L
) {

    .anon_dependence_cor(
        x = x,
        y = y,
        method = "spearman",
        min_complete = min_complete
    )
}


###### 5.4. Kendall Correlation ####

.anon_dependence_kendall = function(
    x,
    y,
    min_complete = 3L,
    max_n = 5000L
) {

    # Kendall correlation can be computationally expensive.

    if (length(x) > max_n) {

        return(NA_real_)
    }

    .anon_dependence_cor(
        x = x,
        y = y,
        method = "kendall",
        min_complete = min_complete
    )
}


###### 5.5. Covariance ####

.anon_dependence_covariance = function(
    x,
    y,
    min_complete = 3L
) {

    if (
        length(x) != length(y) ||
        length(x) < min_complete ||
        any(!is.finite(x)) ||
        any(!is.finite(y))
    ) {

        return(NA_real_)
    }

    result = suppressWarnings(
        stats::cov(x, y)
    )

    if (!is.finite(result)) {

        return(NA_real_)
    }

    result
}


#### 6. Binary Association Measures ####

###### 6.1. Phi Coefficient ####

.anon_dependence_phi = function(
    x,
    y,
    min_complete = 3L
) {

    if (
        !all(x %in% c(0, 1)) ||
        !all(y %in% c(0, 1))
    ) {

        return(NA_real_)
    }

    .anon_dependence_pearson(
        x = x,
        y = y,
        min_complete = min_complete
    )
}


###### 6.2. Point-Biserial Correlation ####

.anon_dependence_point_biserial = function(
    binary,
    numeric,
    min_complete = 3L
) {

    if (!all(binary %in% c(0, 1))) {

        return(NA_real_)
    }

    .anon_dependence_pearson(
        x = binary,
        y = numeric,
        min_complete = min_complete
    )
}


#### 7. Categorical Association Measures ####

###### 7.1. Contingency Table Preparation ####

.anon_dependence_contingency = function(
    x,
    y,
    min_complete = 3L,
    max_categories = 50L
) {

    if (
        !.anon_dependence_valid_pair(
            x = x,
            y = y,
            min_complete = min_complete
        )
    ) {

        return(NULL)
    }

    if (
        length(unique(x)) > max_categories ||
        length(unique(y)) > max_categories
    ) {

        return(NULL)
    }

    observed = table(x, y)

    n = sum(observed)

    expected = outer(
        rowSums(observed),
        colSums(observed)
    ) / n

    chi_squared = sum(
        (observed - expected)^2 /
            expected
    )

    list(
        n = n,
        rows = nrow(observed),
        columns = ncol(observed),
        chi_squared = chi_squared,
        phi_squared = chi_squared / n
    )
}


###### 7.2. Cramer's V ####

.anon_dependence_cramers_v = function(
    x,
    y,
    min_complete = 3L,
    max_categories = 50L
) {

    contingency = .anon_dependence_contingency(
        x = x,
        y = y,
        min_complete = min_complete,
        max_categories = max_categories
    )

    if (is.null(contingency)) {

        return(NA_real_)
    }

    denominator = min(
        contingency$rows - 1,
        contingency$columns - 1
    )

    if (denominator <= 0) {

        return(NA_real_)
    }

    result = sqrt(
        contingency$phi_squared /
            denominator
    )

    max(
        0,
        min(1, result)
    )
}


###### 7.3. Bias-Corrected Cramer's V ####

.anon_dependence_cramers_v_corrected = function(
    x,
    y,
    min_complete = 3L,
    max_categories = 50L
) {

    contingency = .anon_dependence_contingency(
        x = x,
        y = y,
        min_complete = min_complete,
        max_categories = max_categories
    )

    if (is.null(contingency)) {

        return(NA_real_)
    }

    n = contingency$n

    r = contingency$rows

    c = contingency$columns

    # Bergsma's finite-sample bias correction.

    phi_squared_corrected = max(
        0,
        contingency$phi_squared -
            ((r - 1) * (c - 1)) / (n - 1)
    )

    rows_corrected = r -
        (r - 1)^2 / (n - 1)

    columns_corrected = c -
        (c - 1)^2 / (n - 1)

    denominator = min(
        rows_corrected - 1,
        columns_corrected - 1
    )

    if (denominator <= 0) {

        return(NA_real_)
    }

    result = sqrt(
        phi_squared_corrected /
            denominator
    )

    max(
        0,
        min(1, result)
    )
}


#### 8. Mixed Association Measures ####

###### 8.1. Squared Correlation Ratio ####

.anon_dependence_eta_squared = function(
    categorical,
    numeric,
    min_complete = 3L,
    max_categories = 50L
) {

    if (
        !.anon_dependence_valid_pair(
            x = categorical,
            y = numeric,
            min_complete = min_complete
        )
    ) {

        return(NA_real_)
    }

    if (
        length(unique(categorical)) >
            max_categories
    ) {

        return(NA_real_)
    }

    numeric = numeric /
        max(abs(numeric))

    overall_mean = mean(numeric)

    groups = split(
        numeric,
        categorical
    )

    group_sizes = lengths(groups)

    group_means = vapply(
        groups,
        mean,
        numeric(1)
    )

    between = sum(
        group_sizes *
            (group_means - overall_mean)^2
    )

    total = sum(
        (numeric - overall_mean)^2
    )

    if (
        !is.finite(total) ||
        total <= 0
    ) {

        return(NA_real_)
    }

    result = between / total

    max(
        0,
        min(1, result)
    )
}


###### 8.2. Correlation Ratio ####

.anon_dependence_eta = function(
    categorical,
    numeric,
    min_complete = 3L,
    max_categories = 50L
) {

    sqrt(
        .anon_dependence_eta_squared(
            categorical = categorical,
            numeric = numeric,
            min_complete = min_complete,
            max_categories = max_categories
        )
    )
}


#### 9. Individual Variable-Pair Profiling ####

###### 9.1. Empty Pairwise Result ####

.anon_dependence_empty_pair = function(
    variable_x,
    variable_y,
    type_x,
    type_y
) {

    data.frame(
        variable_x = variable_x,
        variable_y = variable_y,
        type_x = type_x,
        type_y = type_y,
        n_complete = NA_integer_,
        n_incomplete = NA_integer_,
        pearson = NA_real_,
        spearman = NA_real_,
        kendall = NA_real_,
        phi = NA_real_,
        point_biserial = NA_real_,
        cramers_v = NA_real_,
        cramers_v_corrected = NA_real_,
        eta = NA_real_,
        eta_squared = NA_real_,
        primary_measure = NA_character_,
        primary_value = NA_real_,
        status = "not_assessed",
        stringsAsFactors = FALSE
    )
}


###### 9.2. Association Method Selection ####

.anon_dependence_pair_method = function(
    type_x,
    type_y
) {

    numeric_types = .anon_dependence_numeric_types()

    x_numeric = type_x %in% numeric_types

    y_numeric = type_y %in% numeric_types

    if (x_numeric && y_numeric) {

        return("pearson")
    }

    if (
        type_x == "binary" &&
        type_y == "binary"
    ) {

        return("phi")
    }

    if (
        (type_x == "binary" && y_numeric) ||
        (type_y == "binary" && x_numeric)
    ) {

        return("point_biserial")
    }

    if (
        (type_x == "nominal" && y_numeric) ||
        (type_y == "nominal" && x_numeric)
    ) {

        return("eta")
    }

    if (
        type_x == "nominal" ||
        type_y == "nominal"
    ) {

        return("cramers_v")
    }

    if (
        type_x == "ordinal" ||
        type_y == "ordinal"
    ) {

        return("spearman")
    }

    NA_character_
}


###### 9.3. Individual Pairwise Profiling ####

.anon_dependence_variable_pair = function(
    x,
    y,
    variable_x,
    variable_y,
    type_x,
    type_y,
    config = .anon_dependence_config()
) {

    result = .anon_dependence_empty_pair(
        variable_x = variable_x,
        variable_y = variable_y,
        type_x = type_x,
        type_y = type_y
    )

    method = .anon_dependence_pair_method(
        type_x = type_x,
        type_y = type_y
    )

    result$primary_measure = method

    pair = .anon_dependence_pair_data(
        x = x,
        y = y
    )

    if (is.null(pair)) {

        result$status = "unsupported_encoding"

        return(result)
    }

    result$n_complete = pair$n_complete

    result$n_incomplete = pair$n_incomplete

    if (
        pair$n_complete <
            config$min_complete
    ) {

        result$status = "insufficient_observations"

        return(result)
    }

    x = pair$x

    y = pair$y

    if (
        .anon_dependence_constant(x) ||
        .anon_dependence_constant(y)
    ) {

        result$status = "constant_variable"

        return(result)
    }

    if (is.na(method)) {

        result$status = "unsupported_pair"

        return(result)
    }

    if (method == "pearson") {

        result$pearson = .anon_dependence_pearson(
            x,
            y,
            config$min_complete
        )

        result$spearman = .anon_dependence_spearman(
            x,
            y,
            config$min_complete
        )

        result$kendall = .anon_dependence_kendall(
            x,
            y,
            config$min_complete,
            config$max_kendall_n
        )
    }

    if (method == "spearman") {

        result$spearman = .anon_dependence_spearman(
            x,
            y,
            config$min_complete
        )

        result$kendall = .anon_dependence_kendall(
            x,
            y,
            config$min_complete,
            config$max_kendall_n
        )
    }

    if (method == "phi") {

        result$phi = .anon_dependence_phi(
            x,
            y,
            config$min_complete
        )
    }

    if (method == "point_biserial") {

        binary = if (type_x == "binary") x else y

        numeric = if (type_x == "binary") y else x

        result$point_biserial =
            .anon_dependence_point_biserial(
                binary = binary,
                numeric = numeric,
                min_complete = config$min_complete
            )
    }

    if (method == "cramers_v") {

        if (
            length(unique(x)) > config$max_categories ||
            length(unique(y)) > config$max_categories
        ) {

            result$status = "too_many_categories"

            return(result)
        }

        result$cramers_v = .anon_dependence_cramers_v(
            x,
            y,
            config$min_complete,
            config$max_categories
        )

        result$cramers_v_corrected =
            .anon_dependence_cramers_v_corrected(
                x,
                y,
                config$min_complete,
                config$max_categories
            )
    }

    if (method == "eta") {

        categorical = if (type_x == "nominal") x else y

        numeric = if (type_x == "nominal") y else x

        if (
            length(unique(categorical)) >
                config$max_categories
        ) {

            result$status = "too_many_categories"

            return(result)
        }

        result$eta_squared = .anon_dependence_eta_squared(
            categorical = categorical,
            numeric = numeric,
            min_complete = config$min_complete,
            max_categories = config$max_categories
        )

        result$eta = sqrt(
            result$eta_squared
        )
    }

    result$primary_value = result[[method]]

    result$status = if (
        is.finite(result$primary_value)
    ) {

        "assessed"

    } else {

        "undefined"
    }

    result
}


#### 10. Multivariate Pairwise Profiling ####

.anon_dependence_pairwise = function(
    prepared,
    variable_types,
    config = .anon_dependence_config()
) {

    variables = names(prepared)

    if (length(variables) < 2L) {

        return(
            .anon_dependence_empty_pair(
                NA_character_,
                NA_character_,
                NA_character_,
                NA_character_
            )[0, , drop = FALSE]
        )
    }

    pairs = utils::combn(
        variables,
        2L,
        simplify = FALSE
    )

    results = lapply(
        pairs,
        function(pair) {

            .anon_dependence_variable_pair(
                x = prepared[[pair[1]]],
                y = prepared[[pair[2]]],
                variable_x = pair[1],
                variable_y = pair[2],
                type_x = variable_types[[pair[1]]],
                type_y = variable_types[[pair[2]]],
                config = config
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


#### 11. Numerical Dependence Matrices ####

###### 11.1. Empty Dependence Matrix ####

.anon_dependence_empty_matrix = function(
    variables,
    value = NA_real_
) {

    matrix(
        value,
        nrow = length(variables),
        ncol = length(variables),
        dimnames = list(
            variables,
            variables
        )
    )
}


###### 11.2. Numerical Matrix Preparation ####

.anon_dependence_matrix_data = function(
    prepared,
    variable_types,
    config = .anon_dependence_config()
) {

    variables = names(prepared)

    variables = variables[
        variable_types[variables] %in%
            .anon_dependence_numeric_types()
    ]

    numeric_data = prepared[variables]

    numeric_data = Filter(
        function(x) !is.null(x),
        numeric_data
    )

    if (length(numeric_data) == 0L) {

        return(
            list(
                data = numeric_data,
                n_complete = NA_integer_
            )
        )
    }

    complete = Reduce(
        `&`,
        lapply(
            numeric_data,
            is.finite
        )
    )

    n_complete = sum(complete)

    if (
        config$matrix_use ==
            "complete.obs"
    ) {

        numeric_data = lapply(
            numeric_data,
            function(x) x[complete]
        )
    }

    list(
        data = numeric_data,
        n_complete = n_complete
    )
}


###### 11.3. Correlation and Covariance Matrices ####

.anon_dependence_matrices = function(
    prepared,
    variable_types,
    config = .anon_dependence_config()
) {

    matrix_data = .anon_dependence_matrix_data(
        prepared = prepared,
        variable_types = variable_types,
        config = config
    )

    data = matrix_data$data

    variables = names(data)

    p = length(variables)

    covariance = .anon_dependence_empty_matrix(
        variables
    )

    pearson = .anon_dependence_empty_matrix(
        variables
    )

    spearman = .anon_dependence_empty_matrix(
        variables
    )

    kendall = .anon_dependence_empty_matrix(
        variables
    )

    sample_sizes = .anon_dependence_empty_matrix(
        variables,
        value = NA_integer_
    )

    if (p > 0L) {

        for (i in seq_len(p)) {

            for (j in seq.int(i, p)) {

                pair = .anon_dependence_pair_data(
                    x = data[[i]],
                    y = data[[j]]
                )

                x = pair$x

                y = pair$y

                sample_sizes[i, j] =
                    sample_sizes[j, i] =
                    pair$n_complete

                covariance[i, j] =
                    covariance[j, i] =
                    .anon_dependence_covariance(
                        x,
                        y,
                        config$min_complete
                    )

                pearson[i, j] =
                    pearson[j, i] =
                    .anon_dependence_pearson(
                        x,
                        y,
                        config$min_complete
                    )

                spearman[i, j] =
                    spearman[j, i] =
                    .anon_dependence_spearman(
                        x,
                        y,
                        config$min_complete
                    )

                kendall[i, j] =
                    kendall[j, i] =
                    .anon_dependence_kendall(
                        x,
                        y,
                        config$min_complete,
                        config$max_kendall_n
                    )
            }
        }
    }

    list(
        variables = variables,
        use = config$matrix_use,
        n_complete = matrix_data$n_complete,
        sample_sizes = sample_sizes,
        covariance = covariance,
        pearson = pearson,
        spearman = spearman,
        kendall = kendall
    )
}


#### 12. Matrix Diagnostics ####

###### 12.1. Matrix Diagnostic Structure ####

.anon_dependence_empty_diagnostics = function(
    dimension
) {

    list(
        dimension = dimension,
        assessed = FALSE,
        symmetric = NA,
        positive_semidefinite = NA,
        positive_definite = NA,
        rank = NA_integer_,
        singular = NA,
        minimum_eigenvalue = NA_real_,
        maximum_eigenvalue = NA_real_,
        condition_number = NA_real_,
        status = "not_assessed"
    )
}


###### 12.2. Eigenvalue and Matrix Diagnostics ####

.anon_dependence_matrix_diagnostics = function(
    x,
    tolerance = 1e-8
) {

    result = .anon_dependence_empty_diagnostics(
        dimension = nrow(x)
    )

    if (
        nrow(x) == 0L ||
        ncol(x) == 0L
    ) {

        result$status = "empty_matrix"

        return(result)
    }

    if (
        nrow(x) != ncol(x)
    ) {

        result$status = "non_square_matrix"

        return(result)
    }

    if (
        any(!is.finite(x))
    ) {

        result$status = "non_finite_entries"

        return(result)
    }

    result$symmetric = isSymmetric(
        x,
        tol = tolerance
    )

    if (!result$symmetric) {

        result$status = "non_symmetric_matrix"

        return(result)
    }

    eigenvalues = tryCatch(
        eigen(
            x,
            symmetric = TRUE,
            only.values = TRUE
        )$values,
        error = function(e) NULL
    )

    if (
        is.null(eigenvalues) ||
        any(!is.finite(eigenvalues))
    ) {

        result$status = "eigen_decomposition_failed"

        return(result)
    }

    scale = max(
        abs(eigenvalues)
    )

    threshold = tolerance * scale

    rank = sum(
        abs(eigenvalues) > threshold
    )

    result$assessed = TRUE

    result$minimum_eigenvalue =
        min(eigenvalues)

    result$maximum_eigenvalue =
        max(eigenvalues)

    result$positive_semidefinite =
        all(eigenvalues >= -threshold)

    result$positive_definite =
        all(eigenvalues > threshold)

    result$rank = rank

    result$singular = rank < nrow(x)

    result$condition_number = if (
        result$singular
    ) {

        Inf

    } else {

        max(abs(eigenvalues)) /
            min(abs(eigenvalues))
    }

    result$status = if (
        result$positive_semidefinite
    ) {

        "assessed"

    } else {

        "not_positive_semidefinite"
    }

    result
}


###### 12.3. Combined Matrix Diagnostics ####

.anon_dependence_diagnostics = function(
    matrices,
    config = .anon_dependence_config()
) {

    list(
        covariance = .anon_dependence_matrix_diagnostics(
            matrices$covariance,
            config$tolerance
        ),

        pearson = .anon_dependence_matrix_diagnostics(
            matrices$pearson,
            config$tolerance
        ),

        spearman = .anon_dependence_matrix_diagnostics(
            matrices$spearman,
            config$tolerance
        ),

        kendall = .anon_dependence_matrix_diagnostics(
            matrices$kendall,
            config$tolerance
        )
    )
}


#### 13. Privacy-Aware Variable Selection ####

.anon_dependence_selection = function(
    data,
    classification
) {

    variables = names(data)

    results = lapply(
        variables,
        function(variable) {

            detail = classification$details[[variable]]

            type = detail$type

            potential_identifier = isTRUE(
                detail$potential_identifier
            )

            supported = type %in%
                .anon_dependence_supported_types()

            included = supported &&
                !potential_identifier

            reason = if (potential_identifier) {

                "potential_identifier"

            } else if (
                identical(type, "identifier")
            ) {

                "identifier"

            } else if (!supported) {

                "unsupported_type"

            } else {

                "eligible"
            }

            data.frame(
                variable = variable,
                type = type,
                potential_identifier = potential_identifier,
                included = included,
                reason = reason,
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


#### 14. Dependence Profile Summary ####

.anon_dependence_summary = function(
    selection,
    pairwise,
    matrices
) {

    list(
        n_variables = nrow(selection),
        n_included = sum(selection$included),
        n_excluded = sum(!selection$included),
        n_numeric = length(matrices$variables),
        n_pairs = nrow(pairwise),
        n_assessed = sum(
            pairwise$status == "assessed"
        ),
        n_not_assessed = sum(
            pairwise$status != "assessed"
        ),
        n_complete_numeric = matrices$n_complete
    )
}


#### 15. Main Dependence Profiling Function ####

.anon_profile_dependence = function(
    data,
    types = NULL,
    classification = NULL,
    config = .anon_dependence_config()
) {

    .anon_validate_data(data)

    config = do.call(
        .anon_dependence_config,
        config
    )

    if (is.null(classification)) {

        classification = .anon_detect_types(
            data = data,
            types = types
        )
    }

    selection = .anon_dependence_selection(
        data = data,
        classification = classification
    )

    included = selection$variable[
        selection$included
    ]

    variable_types = stats::setNames(
        selection$type,
        selection$variable
    )

    prepared = lapply(
        included,
        function(variable) {

            .anon_dependence_prepare_variable(
                x = data[[variable]],
                type = variable_types[[variable]]
            )
        }
    )

    names(prepared) = included

    pairwise = .anon_dependence_pairwise(
        prepared = prepared,
        variable_types = variable_types,
        config = config
    )

    matrices = .anon_dependence_matrices(
        prepared = prepared,
        variable_types = variable_types,
        config = config
    )

    diagnostics = .anon_dependence_diagnostics(
        matrices = matrices,
        config = config
    )

    structure(
        list(
            status = "profiled",
            selection = selection,
            pairwise = pairwise,
            matrices = matrices,
            diagnostics = diagnostics,
            summary = .anon_dependence_summary(
                selection = selection,
                pairwise = pairwise,
                matrices = matrices
            ),
            configuration = config,
            encoding = list(
                binary = paste(
                    "Logical FALSE/TRUE;",
                    "factor level order;",
                    "ascending numeric or character values."
                ),
                ordinal = paste(
                    "Factor level order or",
                    "original numeric ordering."
                ),
                duration = "seconds"
            ),
            privacy = list(
                local_only = TRUE,
                aggregate_only = TRUE,
                raw_observations_retained = FALSE,
                category_labels_retained = FALSE,
                potential_identifiers_excluded = TRUE,
                differential_privacy = FALSE,
                safe_for_external_release = FALSE
            )
        ),
        class = "anonymiser_dependence_profile"
    )
}