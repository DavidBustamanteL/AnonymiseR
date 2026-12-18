######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Supported Dependence Comparisons ####

.anon_dependence_utility_measures = function(
    primary_measure
) {

    if (is.na(primary_measure)) {

        return(character(0))
    }

    switch(
        primary_measure,

        pearson = c(
            "pearson",
            "spearman",
            "kendall"
        ),

        spearman = c(
            "spearman",
            "kendall"
        ),

        phi = "phi",

        point_biserial = "point_biserial",

        cramers_v = c(
            "cramers_v",
            "cramers_v_corrected"
        ),

        eta = c(
            "eta",
            "eta_squared"
        ),

        character(0)
    )
}


#### 2. Empty Dependence Comparison ####

.anon_dependence_utility_empty = function() {

    data.frame(
        variable_x = character(0),
        variable_y = character(0),
        measure = character(0),
        primary = logical(0),
        original = numeric(0),
        synthetic = numeric(0),
        difference = numeric(0),
        absolute_difference = numeric(0),
        n_original = integer(0),
        n_synthetic = integer(0),
        status = character(0),
        stringsAsFactors = FALSE
    )
}


#### 3. Individual Association Comparison ####

.anon_dependence_utility_pair = function(
    original,
    synthetic
) {

    measures = .anon_dependence_utility_measures(
        original$primary_measure
    )

    if (length(measures) == 0L) {

        return(
            .anon_dependence_utility_empty()
        )
    }

    rows = lapply(
        measures,

        function(measure) {

            original_value =
                original[[measure]]

            synthetic_value =
                synthetic[[measure]]

            assessed = is.finite(
                original_value
            ) &&
                is.finite(
                    synthetic_value
                )

            difference = if (assessed) {

                synthetic_value -
                    original_value

            } else {

                NA_real_
            }

            data.frame(
                variable_x = original$variable_x,
                variable_y = original$variable_y,
                measure = measure,

                primary =
                    measure ==
                    original$primary_measure,

                original = original_value,
                synthetic = synthetic_value,
                difference = difference,

                absolute_difference =
                    abs(difference),

                n_original =
                    original$n_complete,

                n_synthetic =
                    synthetic$n_complete,

                status = if (assessed) {

                    "compared"

                } else {

                    "unavailable"
                },

                stringsAsFactors = FALSE
            )
        }
    )

    do.call(
        rbind,
        rows
    )
}


#### 4. Pairwise Dependence Comparison ####

.anon_dependence_utility_compare = function(
    original,
    synthetic
) {

    if (
        nrow(original) == 0L ||
        nrow(synthetic) == 0L
    ) {

        return(
            .anon_dependence_utility_empty()
        )
    }

    results = lapply(
        seq_len(nrow(original)),

        function(i) {

            row = original[
                i,
                ,
                drop = FALSE
            ]

            matched = which(

                synthetic$variable_x ==
                    row$variable_x &

                synthetic$variable_y ==
                    row$variable_y
            )

            if (length(matched) != 1L) {

                return(
                    .anon_dependence_utility_empty()
                )
            }

            .anon_dependence_utility_pair(
                original = row,

                synthetic = synthetic[
                    matched,
                    ,
                    drop = FALSE
                ]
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


#### 5. Dependence Preservation Error Metrics ####

.anon_dependence_utility_metrics = function(
    differences
) {

    differences = differences[
        is.finite(differences)
    ]

    if (length(differences) == 0L) {

        return(
            list(
                n_compared = 0L,
                bias = NA_real_,
                mae = NA_real_,
                rmse = NA_real_,
                maximum_error = NA_real_
            )
        )
    }

    list(
        n_compared = length(differences),

        bias = mean(
            differences
        ),

        mae = mean(
            abs(differences)
        ),

        rmse = sqrt(
            mean(differences^2)
        ),

        maximum_error = max(
            abs(differences)
        )
    )
}


#### 6. Measure-Specific Utility Summary ####

.anon_dependence_utility_by_measure = function(
    comparison
) {

    measures = unique(
        comparison$measure
    )

    if (length(measures) == 0L) {

        return(
            data.frame(
                measure = character(0),
                n_compared = integer(0),
                n_unavailable = integer(0),
                bias = numeric(0),
                mae = numeric(0),
                rmse = numeric(0),
                maximum_error = numeric(0)
            )
        )
    }

    rows = lapply(
        measures,

        function(measure) {

            selected = comparison[
                comparison$measure == measure,
                ,
                drop = FALSE
            ]

            metrics =
                .anon_dependence_utility_metrics(
                    selected$difference
                )

            data.frame(
                measure = measure,

                n_compared =
                    metrics$n_compared,

                n_unavailable = sum(
                    selected$status == "unavailable"
                ),

                bias = metrics$bias,

                mae = metrics$mae,

                rmse = metrics$rmse,

                maximum_error =
                    metrics$maximum_error,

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


#### 7. Overall Dependence Utility Summary ####

.anon_dependence_utility_summary = function(
    comparison
) {

    primary = comparison[
        comparison$primary,
        ,
        drop = FALSE
    ]

    metrics = .anon_dependence_utility_metrics(
        primary$difference
    )

    list(
        n_associations = nrow(comparison),

        n_primary_associations = nrow(primary),

        n_primary_compared =
            metrics$n_compared,

        n_primary_unavailable = sum(
            primary$status == "unavailable"
        ),

        primary_bias =
            metrics$bias,

        primary_mae =
            metrics$mae,

        primary_rmse =
            metrics$rmse,

        primary_maximum_error =
            metrics$maximum_error
    )
}


#### 8. Main Dependence Utility Assessment ####

.anon_assess_dependence_utility = function(
    original,
    synthetic,
    types = NULL,
    classification = NULL,
    config = .anon_dependence_config()
) {

    .anon_validate_data(original)

    original = as.data.frame(original)

    synthetic = as.data.frame(synthetic)

    if (is.null(classification)) {

        classification = .anon_detect_types(
            data = original,
            types = types
        )
    }

    common = intersect(
        names(original),
        names(synthetic)
    )

    comparison =
        .anon_dependence_utility_empty()

    if (
        length(common) >= 2L &&
        nrow(synthetic) > 0L
    ) {

        original_profile =
            .anon_profile_dependence(
                data = original[
                    ,
                    common,
                    drop = FALSE
                ],

                classification = classification,

                config = config
            )

        synthetic_profile =
            .anon_profile_dependence(
                data = synthetic[
                    ,
                    common,
                    drop = FALSE
                ],

                classification = classification,

                config = config
            )

        comparison =
            .anon_dependence_utility_compare(
                original =
                    original_profile$pairwise,

                synthetic =
                    synthetic_profile$pairwise
            )
    }

    summary =
        .anon_dependence_utility_summary(
            comparison
        )

    status = if (
        summary$n_primary_compared > 0L
    ) {

        "assessed"

    } else {

        "not_assessable"
    }

    structure(

        list(
            status = status,

            assessed =
                identical(status, "assessed"),

            variables = common,

            comparison = comparison,

            by_measure =
                .anon_dependence_utility_by_measure(
                    comparison
                ),

            summary = summary,

            privacy = list(
                local_only = TRUE,
                aggregate_only = TRUE,
                raw_observations_retained = FALSE,
                disclosure_risk_assessed = FALSE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_dependence_utility"
    )
}