#### 1. Anonymisation Specification ####

.anon_create_specification = function(
    arguments,
    selection,
    types
) {

    list(

        n = arguments$n,

        method = arguments$method,

        structure = arguments$structure,

        missing = arguments$missing,

        privacy = arguments$privacy,

        epsilon = arguments$epsilon,

        delta = arguments$delta,

        seed = arguments$seed,

        warn = arguments$warn,

        variables = selection$anonymise,

        preserve = selection$preserve,

        exclude = selection$exclude,

        transform = selection$transform,

        types = types$overrides,

        methods = selection$methods,

        transformations = selection$transforms,

        constraints = arguments$constraints
    )
}


#### 2. Generation Information ####

.anon_create_generation = function(arguments) {

    list(

        status = "not_implemented",

        performed = FALSE,

        method = arguments$method,

        structure = arguments$structure,

        n_requested = arguments$n,

        n_generated = 0L,

        profiling = list(
            available = TRUE,
            performed = FALSE,
            status = "not_performed",
            local_only = TRUE
        ),

        distribution_diagnostics = list(
            available = TRUE,
            performed = FALSE,
            status = "not_performed",
            local_only = TRUE,
            model_selected = FALSE,
            distribution_fitted = FALSE
        ),

        missingness = list(
            available = TRUE,
            performed = FALSE,
            status = "not_performed",
            local_only = TRUE,
            strategy = arguments$missing,
            mechanism_identified = FALSE,
            model_fitted = FALSE,
            missingness_generated = FALSE
        ),

        missing_generation = list(
            available = TRUE,
            performed = FALSE,
            status = "not_performed",
            local_only = TRUE,
            independent_available = TRUE,
            joint_available = TRUE,
            conditional_available = TRUE,
            composition_groups_available = TRUE,
            constraint_reassessment_available = TRUE,
            dependence_utility_available = TRUE,
            model_fitted = FALSE,
            missingness_generated = FALSE,
            mechanism_identified = FALSE,
            utility_assessed = FALSE,
            constraints_reassessed = FALSE,
            diagnostics = NULL
        ),

        dependence = list(
            available = TRUE,
            performed = FALSE,
            status = "not_performed",
            local_only = TRUE,
            model_fitted = FALSE,
            dependence_preserved = FALSE
        ),

        model_fitting = list(
            available = TRUE,
            performed = FALSE,
            status = "not_performed",
            local_only = TRUE,
            criterion = "AIC",
            distributions_fitted = FALSE,
            models_selected = FALSE
        ),

        univariate = list(
            available = TRUE,
            performed = FALSE,
            status = "not_performed",
            local_only = TRUE,
            observations_generated = FALSE,
            dependence_preserved = FALSE,
            missingness_generated = FALSE,
            constraints_enforced = FALSE
        ),

        categorical = list(
            available = TRUE,
            performed = FALSE,
            status = "not_performed",
            local_only = TRUE,
            method = "dirichlet_categorical",
            prior_specified = FALSE,
            posterior_estimated = FALSE,
            observations_generated = FALSE
        ),

        compositional = list(
            available = TRUE,
            performed = FALSE,
            status = "not_performed",
            local_only = TRUE,
            method = "dirichlet",
            groups_specified = FALSE,
            model_fitted = FALSE,
            observations_generated = FALSE,
            composition_totals_preserved = FALSE
        ),

        multivariate = list(
            available = TRUE,
            performed = FALSE,
            status = "not_performed",
            local_only = TRUE,
            method = "gaussian_copula",
            copula_fitted = FALSE,
            observations_generated = FALSE,
            dependence_modelled = FALSE,
            dependence_preservation_assessed = FALSE,
            conditional_nominal_available = TRUE,
            conditional_nominal_performed = FALSE,
            compositional_integration_available = TRUE,
            compositional_integration_performed = FALSE,
            dependence_diagnostics_available = TRUE
        ),

        constraints = list(
            available = TRUE,
            performed = FALSE,
            status = "not_performed",
            local_only = TRUE,
            constraints_validated = FALSE,
            violations_assessed = FALSE,
            deterministic_repair_performed = FALSE,
            rejection_performed = FALSE,
            regeneration_performed = FALSE,
            constraints_satisfied = FALSE
        ),

        utility = list(
            available = TRUE,
            performed = FALSE,
            status = "not_performed",
            local_only = TRUE,
            univariate_available = TRUE,
            distributional_available = TRUE,
            multivariate_available = TRUE,
            analytical_available = .anon_utility_econr_available(),
            univariate_assessed = FALSE,
            distributional_assessed = FALSE,
            multivariate_assessed = FALSE,
            analytical_assessed = FALSE,
            overall_score_available = TRUE,
            diagnostics = NULL
        ),

        disclosure = .anon_disclosure_metadata(),
        
        models = NULL,

        diagnostics = NULL
    )
}


#### 3. Utility Assessment Information ####

.anon_create_utility = function() {

    list(

        status = "not_assessed",

        requested = FALSE,

        performed = FALSE,

        assessment_complete = FALSE,

        univariate = NULL,

        distributional = NULL,

        multivariate = NULL,

        dependence = NULL,

        missingness = NULL,

        missing_dependence = NULL,

        analytical = NULL,

        overall = NULL,

        summary = NULL,

        assessment = NULL,

        configuration = NULL,

        diagnostics = NULL,

        privacy = NULL

    )
}


#### 4. Anonymisation Metadata ####

.anon_create_metadata = function(
    arguments,
    selection
) {

    list(

        n_original = arguments$n_original,

        p_original = arguments$p_original,

        n_requested = arguments$n,

        n_generated = 0L,

        p_requested = length(
            selection$output
        ),

        p_generated = 0L,

        variables = arguments$variables,

        output_variables = selection$output,

        anonymised_variables = selection$anonymise,

        preserved_variables = selection$preserve,

        excluded_variables = selection$exclude,

        transformed_variables = selection$transform,

        fully_synthetic_requested = (
            length(selection$preserve) == 0L &&
            length(selection$transform) == 0L &&
            length(selection$anonymise) > 0L
        ),

        original_values_requested = (
            length(selection$preserve) > 0L
        ),

        generation_performed = FALSE,

        privacy_assessment_complete = FALSE,

        utility_assessment_complete = FALSE,

        export_eligible = FALSE,

        status = "planned"
    )
}


###### 4.1. Update Generation Metadata ####

.anon_update_generation_metadata = function(
    metadata,
    generation,
    data
) {

    completion = generation$diagnostics$completion

    selection = generation$diagnostics$
        selection_integration

    metadata$n_generated = generation$n_generated

    metadata$p_generated = if (is.null(data)) {

        0L

    } else {

        ncol(data)

    }

    metadata$p_synthetic = selection$p_synthetic

    metadata$p_preserved = selection$p_preserved

    metadata$p_transformed = selection$p_transformed

    metadata$p_replaced = selection$p_replaced

    metadata$p_original_derived = selection$p_original_derived

    metadata$generation_performed = generation$performed

    metadata$status = generation$status

    metadata$generation_complete =

        isTRUE(completion$complete) &&

        isTRUE(selection$complete)

    metadata$returned_variables = selection$returned

    metadata$synthetic_variables = selection$synthetic

    metadata$returned_preserved_variables =

        selection$preserved

    metadata$returned_transformed_variables =

        selection$transformed

    metadata$returned_replaced_variables =

        selection$replaced

    metadata$original_derived_transformed_variables =

        selection$original_derived_transformed

    metadata$omitted_output_variables = selection$omitted

    metadata$variable_coverage =

        selection$variable_coverage

    metadata$synthetic_variable_coverage =

        completion$variable_coverage

    metadata["requested_method"] = list(

        completion$requested_method

    )

    metadata["attempted_method"] = list(

        completion$attempted_method

    )

    metadata["executed_method"] = list(

        completion$executed_method

    )

    metadata["requested_structure"] = list(

        completion$requested_structure

    )

    metadata["returned_structure"] = list(

        completion$returned_structure

    )

    metadata$fully_synthetic_generated =

        metadata$generation_complete &&

        isTRUE(metadata$fully_synthetic_requested) &&

        isTRUE(selection$fully_synthetic_output)

    metadata$fully_synthetic_output =

        selection$fully_synthetic_output

    metadata$partially_synthetic_generated =

        selection$partially_synthetic_output

    metadata$synthetic_with_replacements =

        selection$synthetic_with_replacements

    metadata$original_values_retained =

        selection$original_values_retained

    metadata$original_derived_values_retained =

        selection$original_derived_values_retained

    metadata$original_information_retained =

        selection$original_information_retained

    metadata$preservation_disclosure_assessment_required =

        selection$preservation_disclosure_assessment_required

    metadata$transformation_disclosure_assessment_required =

        selection$transformation_disclosure_assessment_required

    metadata$replacement_disclosure_assessment_required =

        selection$replacement_disclosure_assessment_required

    metadata$transformation_privacy_verified = FALSE

    metadata$replacement_privacy_verified = FALSE

    metadata$preserved_relationships_aligned =

        isTRUE(

            selection$preserved_relationships_aligned

        )

    metadata$preserved_values_verified =

        isTRUE(

            selection$preserved_values_verified

        )

    metadata$preserved_missingness_verified =

        isTRUE(

            selection$preserved_missingness_verified

        )

    metadata$preservation_linkage_possible =

        isTRUE(

            selection$preserved_row_linkage_possible

        )

    metadata$preservation_sampling_method =

        selection$preservation_sampling_method

    metadata$preservation_sampling_fraction =

        generation$diagnostics$
            preserved_alignment$sampling_fraction

    metadata$cross_component_dependence_modelled =

        isTRUE(

            selection$cross_component_dependence_modelled

        )

    metadata$cross_component_dependence_status =

        selection$cross_component_dependence_status

    metadata$preserved_conditioned_variables =

        generation$diagnostics$
            preserved_conditioning$conditioned

    metadata$transformed_relationships_aligned =

        isTRUE(

            selection$transformed_relationships_aligned

        )

    metadata$transformation_classes_preserved =

        isTRUE(

            selection$transformation_classes_preserved

        )

    metadata$transformation_missingness_preserved =

        isTRUE(

            selection$transformation_missingness_preserved

        )

    metadata$synthetic_identifier_variables =

        generation$diagnostics$
            identifier_text_protection$synthetic_identifiers

    metadata$text_placeholder_variables =

        generation$diagnostics$
            identifier_text_protection$text_placeholders

    metadata$replacement_collision_checked =

        isTRUE(

            generation$diagnostics$
                identifier_text_protection$collision_checked

        )

    metadata$original_replacement_values_reproduced =

        generation$diagnostics$
            identifier_text_protection$original_values_reproduced
    
        missingness = generation$diagnostics$missing_generation

    metadata$missingness_method_requested =

        missingness$method_requested

    metadata$missingness_method_used =

        missingness$method_used

    metadata$missingness_generation_status =

        missingness$status

    metadata$missingness_generation_performed =

        isTRUE(missingness$performed)

    metadata$missingness_generation_complete =

        isTRUE(missingness$complete)

    metadata$missingness_generated =

        isTRUE(missingness$missingness_generated)

    metadata$missingness_fallback =

        isTRUE(missingness$fallback)
    
        constraints = generation$diagnostics$constraint_generation

    metadata$constraint_generation_status =

        constraints$status

    metadata$constraint_assessment_performed =

        isTRUE(constraints$performed)

    metadata$constraint_assessment_complete =

        isTRUE(constraints$complete)

    metadata$constraints_satisfied =

        isTRUE(constraints$constraints_satisfied)

    metadata$constraints_accepted_under_policy =

        isTRUE(constraints$accepted_under_policy)

    metadata$constraint_unknown_checks =

        constraints$unknown_checks

    metadata$constraint_violated_checks =

        constraints$violated_checks

    metadata$constraint_cell_repairs =

        constraints$n_cell_repairs

    metadata$constraint_regeneration_performed =

        isTRUE(constraints$regeneration_performed)

    metadata$constraints_reassessed_after_missingness =

        isTRUE(constraints$missingness_reassessed)
    
        final_structure =

        generation$diagnostics$final_structure

    metadata$final_structure_status =

        final_structure$status

    metadata$final_structure_validated =

        isTRUE(final_structure$valid)

    metadata$final_structure_complete =

        isTRUE(final_structure$complete)

    metadata$final_sample_size_valid =

        isTRUE(final_structure$sample_size_valid)

    metadata$final_column_order_valid =

        isTRUE(final_structure$column_order_valid)

    metadata$final_variable_structure_valid =

        isTRUE(final_structure$variable_structure_valid)

    metadata$final_selection_valid =

        isTRUE(final_structure$selection_valid)

    metadata$final_exclusion_protection_satisfied =

        isTRUE(final_structure$excluded_protection_satisfied)

    metadata$final_preservation_verified =

        isTRUE(final_structure$preserved_components_verified)

    metadata$final_transformation_verified =

        isTRUE(final_structure$transformed_components_verified)

    metadata$final_replacement_verified =

        isTRUE(final_structure$replaced_components_verified)

    metadata$final_compositional_structure_valid =

        isTRUE(final_structure$compositional_structure_valid)

    metadata$final_constraint_policy_satisfied =

        isTRUE(final_structure$constraint_policy_satisfied)

    metadata$generation_complete =

        isTRUE(metadata$generation_complete) &&

        isTRUE(final_structure$complete)

    metadata$export_eligible = FALSE

    metadata
}

#### 5. S3 Result Construction ####

###### 5.1. Construct Anonymiser Object ####

.anon_new_anonymiser = function(
    data,
    specification,
    selection,
    types,
    generation,
    utility,
    privacy,
    warnings,
    metadata,
    original = NULL
) {

    result = structure(

        list(

            data = data,

            specification = specification,

            selection = selection,

            types = types,

            generation = generation,

            utility = utility,

            privacy = privacy,

            warnings = warnings,

            metadata = metadata,

            version = as.character(
                utils::packageVersion(
                    "AnonymiseR"
                )
            )

        ),

        class = "anonymiser"

    )

    .anon_validate_anonymiser(result)

    result = .anon_finalise_public_result_architecture(

        object = result,

        original = original

    )

    result
}


###### 5.2. Validate Anonymiser Object ####

.anon_validate_anonymiser = function(
    object
) {

    required = c(

        "data",

        "specification",

        "selection",

        "types",

        "generation",

        "utility",

        "privacy",

        "warnings",

        "metadata",

        "version"
    )

    if (
        !inherits(object, "anonymiser") ||
        !is.list(object) ||
        is.null(names(object)) ||
        anyDuplicated(names(object)) > 0L ||
        !all(required %in% names(object))
    ) {

        .anon_error(
            message = "Invalid AnonymiseR result object.",
            code = "ANON-G014"
        )

    }

    components = c(
        "specification",
        "selection",
        "types",
        "generation",
        "utility",
        "metadata"
    )

    if (
        !all(
            vapply(
                object[components],
                is.list,
                logical(1)
            )
        )
    ) {

        .anon_error(
            message = paste0(
                "AnonymiseR result contains ",
                "invalid components."
            ),
            code = "ANON-G014"
        )

    }

    if (
        !inherits(
            object$privacy,
            "anonymiser_privacy_assessment"
        )
    ) {

        .anon_error(
            message = "Invalid privacy assessment component.",
            code = "ANON-G014"
        )

    }

    .anon_validate_warning_collection(
        object$warnings
    )

    if (
        !is.character(object$version) ||
        length(object$version) != 1L ||
        is.na(object$version) ||
        !nzchar(object$version)
    ) {

        .anon_error(
            message = "Invalid AnonymiseR version metadata.",
            code = "ANON-G014"
        )

    }

    invisible(TRUE)
}


#### 6. Result Integrity Validation ####

###### 6.1. Planned Result Validation ####

.anon_validate_planned_result = function(
    object
) {

    .anon_validate_anonymiser(
        object
    )

    if (!is.null(object$data)) {

        .anon_error(
            message = paste0(
                "A planned anonymisation result ",
                "must not contain data records."
            ),
            code = "ANON-G015"
        )

    }

    if (
        !identical(
            object$generation$performed,
            FALSE
        ) ||
        !identical(
            object$metadata$generation_performed,
            FALSE
        )
    ) {

        .anon_error(
            message = paste0(
                "Planned anonymisation results cannot ",
                "indicate completed generation."
            ),
            code = "ANON-G015"
        )

    }

    if (
        !identical(
            object$metadata$export_eligible,
            FALSE
        )
    ) {

        .anon_error(
            message = paste0(
                "Planned anonymisation results ",
                "cannot be eligible for export."
            ),
            code = "ANON-G015"
        )

    }

    if (
        !identical(
            object$privacy$assessment_complete,
            FALSE
        )
    ) {

        .anon_error(
            message = paste0(
                "Planned anonymisation results cannot ",
                "contain completed privacy assessments."
            ),
            code = "ANON-G015"
        )

    }

    if (
        !identical(
            object$utility$assessment_complete,
            FALSE
        )
    ) {

        .anon_error(
            message = paste0(
                "Planned anonymisation results cannot ",
                "contain completed utility assessments."
            ),
            code = "ANON-G015"
        )

    }

    invisible(TRUE)
}


###### 6.2. Generated Result Validation ####

.anon_validate_generated_result = function(
    object
) {

    .anon_validate_anonymiser(
        object
    )

    valid = TRUE

    status = object$generation$status

    data = object$data

    if (
        !status %in% c(
            "generated",
            "partially_generated",
            "not_generated",
            "failed"
        )
    ) {

        valid = FALSE
    }

    if (is.null(data)) {

        valid = valid &&
            status %in% c(
                "not_generated",
                "failed"
            ) &&
            !object$generation$performed &&
            !object$metadata$generation_performed &&
            object$metadata$n_generated == 0L &&
            object$metadata$p_generated == 0L &&
            object$generation$n_generated == 0L

    } else {

        valid = valid &&
            .anon_validate_generated_dataset(
                data = data,
                requested =
                    object$metadata$output_variables,
                n =
                    object$metadata$n_requested
            ) &&
            object$generation$performed &&
            object$metadata$generation_performed &&
            object$generation$n_generated ==
                nrow(data) &&
            object$metadata$n_generated ==
                nrow(data) &&
            object$metadata$p_generated ==
                ncol(data) &&
            status %in% c(
                "generated",
                "partially_generated"
            )

        if (identical(status, "generated")) {

            valid = valid &&
                identical(
                    names(data),
                    object$metadata$output_variables
                ) &&
                nrow(data) ==
                    object$metadata$n_requested
        }
    }

    valid = valid &&
        identical(
            object$metadata$status,
            status
        ) &&
        identical(
            object$metadata$export_eligible,
            FALSE
        ) &&
        .anon_validate_public_privacy_result(

            object

        ) &&

        .anon_validate_public_tradeoff_result(

            object

        ) &&
        .anon_validate_public_utility_result(

            object

        ) &&

        .anon_validate_public_analytical_result(

            object

        )
    
    final_structure =

        object$generation$diagnostics$final_structure

    if (is.data.frame(data)) {

        valid = valid &&

            isTRUE(final_structure$performed) &&

            isTRUE(final_structure$valid) &&

            isTRUE(final_structure$generation_status_consistent) &&

            isTRUE(object$metadata$final_structure_validated)

        if (identical(status, "generated")) {

            valid = valid &&

                isTRUE(final_structure$complete) &&

                isTRUE(object$metadata$final_structure_complete)

        }

    } else {

        valid = valid &&

            !isTRUE(final_structure$available) &&

            isTRUE(final_structure$generation_status_consistent)

    }

    if (!isTRUE(valid)) {

        .anon_error(
            message = paste0(
                "Invalid public synthetic ",
                "generation result."
            ),
            code = "ANON-G015"
        )
    }

    invisible(TRUE)
}


#### 7. Public Anonymisation Function ####

#' Anonymise a Dataset
#'
#' Prepare a dataset for privacy-preserving synthetic data
#' generation through input validation, selective variable
#' handling, statistical type detection and preliminary
#' privacy diagnostics.
#'
#' @param data A data frame containing the original data.
#'
#' @param n Positive integer specifying the requested number
#'   of synthetic observations. If NULL, the original sample
#'   size is used.
#'
#' @param variables Character vector containing variables
#'   selected for anonymisation.
#'
#' @param preserve Character vector containing variables
#'   whose original values are intended to be preserved.
#'
#' @param exclude Character vector containing variables
#'   to exclude from the output.
#'
#' @param transform Named list containing variable-specific
#'   transformation specifications. Supported methods include:
#'   \itemize{
#'     \item \code{"generalise"}: Groups numerical or temporal
#'       values into intervals using \code{width} and an
#'       optional \code{origin}.
#'     \item \code{"round"}: Reduces numerical precision using
#'       \code{digits}.
#'     \item \code{"clip"}: Restricts numerical values using
#'       \code{lower} and/or \code{upper} bounds.
#'     \item \code{"redact"}: Replaces categorical or textual
#'       values using an optional \code{replacement}.
#'     \item \code{"synthetic_id"}: Generates unique character
#'       identifiers without reproducing original identifiers.
#'     \item \code{"text_placeholder"}: Replaces textual or
#'       categorical values with a standard placeholder that
#'       does not reproduce original values.
#'   }
#'   Generalisation, rounding, clipping and redaction operate
#'   on original-derived information. Synthetic identifiers
#'   and text placeholders are generated without sampling
#'   original observations and do not preserve original
#'   missingness patterns. Transformations and replacements
#'   are not classified as statistically synthetic variables
#'   and do not independently establish disclosure protection.
#'
#' @param types Named list containing manual statistical
#'   type overrides.
#'
#' @param methods Named list containing variable-specific
#'   statistical generation specifications.
#'
#' @param method Character string specifying the requested
#'   global synthetic generation strategy.
#'
#' @param structure Character string specifying the dataset
#'   structure.
#'
#' @param missing Character string specifying the requested
#'   missing-value handling strategy.
#'
#' @param missing_method Character string specifying the synthetic
#'   missingness generation method. Supported methods are
#'   \code{"independent"}, \code{"joint"}, \code{"conditional"}
#'   and \code{"none"}. The default is \code{"independent"}.
#'   Missingness generation operates on statistically synthetic
#'   variables without modifying explicitly preserved or
#'   transformed components.
#' @param missing_predictors Optional named list specifying
#'   predictors for conditional missingness generation.
#'   Each list element identifies a synthetic target variable
#'   and its corresponding synthetic predictor variables. 
#' 
#' @param constraints Named list containing variable-specific
#'   structural constraints. Supported restrictions include
#'   minimum values, maximum values, integer requirements and
#'   allowed values.
#' @param constraint_rules Named list containing cross-variable
#'   structural rules, including relational constraints,
#'   accounting identities, conditional constraints and
#'   compositional totals. Deterministic repair must be
#'   explicitly requested and may only modify statistically
#'   synthetic variables.
#' @param constraint_config Optional named list configuring
#'   constraint enforcement. Supported arguments include
#'   \code{max_batches}, \code{batch_factor}, \code{tolerance},
#'   \code{missing} and \code{on_failure}.
#'   The missing-value policy may be \code{"fail"} or
#'   \code{"ignore"}. Failure behaviour may be \code{"error"}
#'   or \code{"failed"}. The latter returns a failed generation
#'   result without releasing an invalid dataset.
#'
#' @param privacy Character string specifying the requested
#'   privacy framework.
#'
#' @param epsilon Positive numerical privacy-budget parameter
#'   for differential privacy. Differential privacy is not
#'   yet implemented.
#'
#' @param delta Numerical differential privacy parameter
#'   satisfying zero less than or equal to delta and delta
#'   strictly less than one.
#'
#' @param seed Optional non-negative integer random seed.
#'
#' @param warn Logical indicating whether preliminary
#'   privacy diagnostics should be emitted.
#' 
#' @param generate Logical indicating whether synthetic data
#'   generation should be executed. If FALSE, the function
#'   returns an anonymisation planning result.
#'
#' @param compositions Named list specifying groups of
#'   compositional variables for joint Dirichlet generation.
#'
#' @param totals Positive numerical value or supported
#'   group-specific specification of compositional totals.
#'
#' @param assess_utility Logical indicating whether statistical
#'   utility should be assessed automatically after synthetic
#'   data generation. Defaults to \code{TRUE}. Statistical
#'   utility assessment does not establish disclosure protection
#'   or authorise external data sharing.
#'
#' @param utility_variables Optional character vector specifying
#'   the variables included in statistical utility assessment.
#'   By default, all variables selected for synthetic generation
#'   are assessed. Preserved variables may be included explicitly.
#'   Excluded and transformed variables, including replacement
#'   identifiers, are not eligible for this assessment.
#'
#' @param utility_weights Optional named numerical vector
#'   specifying the relative weights of statistical utility
#'   components: \code{distributional}, \code{dependence},
#'   \code{missingness} and \code{missing_dependence}.
#'   If NULL, the default statistical utility weights are used.
#'
#' @param utility_allow_partial Logical indicating whether an
#'   overall statistical utility score may be calculated when
#'   some requested components or variables are unavailable.
#'   Defaults to \code{TRUE}. Partial scores are explicitly
#'   identified and must not be interpreted as complete
#'   utility assessments.
#' 
#' @param utility_models Optional named list containing
#'   econometric model specifications for analytical utility
#'   assessment. Each specification contains a \code{formula}
#'   and a \code{model} argument. Supported models are
#'   \code{"lm"}, \code{"logit"} and \code{"probit"}.
#'   Model variables must be selected synthetic or preserved
#'   variables. Formulas must identify model variables explicitly.
#'   Analytical utility requires the optional EconR package.
#'
#' @param utility_analytical_config Optional named list
#'   configuring analytical utility assessment. Supported
#'   arguments are \code{conf_level}, \code{min_complete}
#'   and \code{assess_prediction}. Econometric utility
#'   is assessed only when model specifications are supplied.
#' 
#' @param assess_privacy Logical indicating whether integrated
#'   disclosure-risk assessment should be performed automatically
#'   following synthetic generation. Defaults to \code{TRUE}.
#'   Disabling integrated assessment does not disable preliminary
#'   privacy warnings or authorise external disclosure.
#'
#' @param quasi_identifiers Optional character vector identifying
#'   variables that may contribute to indirect identification.
#'   Quasi-identifiers are used for identity disclosure,
#'   equivalence-class and original-reference linkage assessment.
#'
#' @param sensitive Optional character vector identifying sensitive
#'   attributes. Sensitive attributes are used for attribute
#'   disclosure diagnostics, including l-diversity, t-closeness
#'   and attribute concentration.
#'
#' @param privacy_record_config Optional named list configuring
#'   record-level disclosure assessment. Supported arguments
#'   include \code{min_coverage}, \code{dcr_threshold},
#'   \code{nndr_threshold}, \code{rare_max_count},
#'   \code{max_pairs} and \code{quantiles}.
#'
#' @param privacy_identity_config Optional named list configuring
#'   identity and attribute disclosure assessment. Supported
#'   arguments include \code{k}, \code{l}, \code{t},
#'   \code{dominance_threshold} and
#'   \code{min_sensitive_coverage}.
#'
#' @param privacy_config Optional named list specifying integrated
#'   privacy assessment thresholds, including allowable disclosure
#'   rates and minimum assessment coverage requirements.
#'   If omitted, the default integrated privacy configuration
#'   is used. These thresholds do not constitute formal privacy
#'   guarantees.
#'
#' @details
#' AnonymiseR validates the requested anonymisation specification,
#' identifies statistical variable types and constructs a
#' preliminary privacy assessment.
#'
#' Synthetic generation is available through independent,
#' Gaussian copula, conditional and complete multivariate
#' generation methods where supported.
#'
#' If generate is FALSE, the function returns a planning
#' result and the data component is NULL.
#'
#' If variables is NULL, all variables are selected for
#' anonymisation unless explicitly preserved, excluded or
#' transformed.
#'
#' If variables is supplied, unspecified variables are
#' implicitly preserved unless another explicit action
#' is assigned.
#'
#' Selective generation supports preserved-variable alignment,
#' conditional generation, variable transformations, replacement
#' identifiers and text placeholders.
#'
#' Synthetic missingness generation supports independent,
#' joint and conditional missingness mechanisms, including
#' coordinated missingness within compositional groups.
#'
#' Structural constraints are assessed and enforced according
#' to the requested constraint specification. Invalid datasets
#' are not returned as successful generation results.
#'
#' The final assembled dataset is validated for structural
#' integrity, variable compatibility, sample size, selection
#' completeness, preservation, transformation and applicable
#' compositional and structural constraints.
#'
#' Statistical utility is assessed automatically following
#' complete or partial synthetic generation unless explicitly
#' disabled. Assessment includes univariate statistical
#' comparisons, distributional utility, multivariate dependence,
#' missingness utility and missingness dependence.
#'
#' Overall statistical utility scores range from zero to 100.
#' Complete and partial utility assessments are distinguished,
#' and unavailable components are explicitly reported.
#'
#' Incomplete, unavailable and failed generation outcomes
#' are explicitly identified.
#'
#' Optional econometric utility assessment compares linear,
#' logit and probit models estimated on the original and
#' synthetic datasets using the EconR package.
#'
#' Analytical comparisons include estimated coefficients,
#' coefficient directions, standard errors, confidence intervals,
#' estimation sample sizes and predictive utility diagnostics.
#'
#' Econometric model failures are handled independently.
#' Unavailable models do not prevent successful synthetic
#' generation or assessment of other supported models.
#'
#' Statistical and econometric utility assessments are reported
#' separately. Explicitly supplied econometric models may be
#' assessed even when automatic statistical utility is disabled.
#'
#' Fitted original and synthetic econometric model objects
#' are not retained in the public result.
#'
#' Inference using synthetic data does not replace statistical
#' inference using the original dataset.
#'
#' Integrated disclosure-risk assessment is performed automatically
#' after synthetic generation unless explicitly disabled.
#'
#' Record-level assessment includes exact and rare record matching,
#' duplicate detection, distance to closest record and
#' nearest-neighbour distance ratios.
#'
#' Identity and attribute disclosure assessment includes
#' k-anonymity, l-diversity, t-closeness, original-reference
#' linkage, attribute concentration and preserved-variable
#' disclosure diagnostics.
#'
#' Independent identifier overlap is evaluated through the
#' integrated privacy assessment engine.
#'
#' Privacy assessment completeness depends on assessment coverage,
#' available output variables and explicit privacy role
#' specifications. Missing or unavailable assessments are not
#' interpreted as favourable privacy outcomes.
#'
#' Integrated privacy diagnostics are retained for local review
#' and do not automatically authorise external data sharing.
#'
#' Statistical utility, preliminary privacy warnings and
#' successful synthetic generation do not constitute a formal
#' anonymity guarantee or approval for external disclosure.
#' Returned diagnostic objects should remain local.
#' 
#' Statistical utility and privacy risk are assessed independently.
#' Previously calculated statistical utility results are integrated
#' into the privacy-utility assessment without recalculating the
#' underlying statistical comparisons.
#'
#' Complete statistical utility scores may be evaluated against
#' the configured minimum utility threshold. Partial and unavailable
#' scores are not interpreted as satisfying that threshold.
#'
#' Privacy risk takes precedence over statistical utility.
#' High statistical utility cannot compensate for disclosure-risk
#' threshold exceedances or incomplete privacy assessments.
#' No combined privacy-utility score is calculated.
#'
#' Release recommendations distinguish unacceptable disclosure
#' risk, incomplete assessment, additional review requirements
#' and mandatory independent manual review.
#'
#' Release recommendations do not constitute formal anonymity
#' guarantees, legal compliance assessments or authorisation
#' to share data externally.
#'
#' @return An object of class anonymiser containing the
#'   returned dataset, validated specification, variable
#'   selection, statistical type classifications, generation
#'   diagnostics, statistical and analytical utility assessments,
#'   privacy assessments, structured warnings, processing
#'   metadata and package version.
#'
#'   The result architecture identifies the roles of the
#'   individual components and distinguishes the returned
#'   dataset from local diagnostic information.
#'
#'   Result construction includes retention checks intended
#'   to prevent unnecessary storage of original datasets,
#'   fitted statistical models, individual distances and
#'   matching indices.
#'
#'   The complete anonymiser object is intended for local use.
#'   The returned dataset is only a potential candidate for
#'   external disclosure. Neither successful generation nor
#'   completed utility and privacy assessments independently
#'   constitute authorisation for external data sharing.
#'
#' @details
#' The current development version validates an anonymisation
#' specification and constructs a preliminary privacy
#' assessment.
#'
#' Synthetic generation is available through the independent,
#' Gaussian copula and complete multivariate generation
#' engines when generate is TRUE.
#'
#' If generate is FALSE, the data component of the returned
#' object is NULL.
#'
#' Incomplete generation is explicitly identified. Generated
#' data do not constitute a formal guarantee of anonymity.
#'
#' Automatic missingness generation, structural constraint
#' enforcement, selective preservation and automatic utility
#' and disclosure-risk assessment are not yet integrated into
#' the public execution pipeline.
#'
#' If variables is NULL, all variables are selected for
#' anonymisation unless explicitly preserved, excluded or
#' transformed.
#'
#' If variables is supplied, unspecified variables are
#' implicitly preserved unless another explicit action
#' is assigned.
#'
#' Recognised generation strategies and transformation names
#' are specifications only and do not imply that the
#' corresponding statistical engines are available.
#'
#' Preliminary privacy warnings do not constitute a formal
#' anonymity guarantee or approval for external disclosure.
#' Returned diagnostic objects should remain local.
#'
#' @return An object of class anonymiser containing the
#'   validated specification, variable selection,
#'   statistical type classifications, generation status,
#'   utility assessment status, preliminary privacy
#'   assessment, structured warnings and processing metadata.
#'
#' @examples
#' data = data.frame(
#'     age = c(25, 30, 45),
#'     income = c(20000, 30000, 45000),
#'     country = c("Germany", "France", "Spain")
#' )
#'
#' result = anonymise(
#'     data = data,
#'     n = 100,
#'     preserve = "country",
#'     types = list(income = "continuous"),
#'     seed = 123,
#'     warn = FALSE
#' )
#'
#' result$selection$selection
#' result$privacy$summary
#' result$generation$status
#'
#' @export

anonymise = function(
    data,
    n = NULL,
    variables = NULL,
    preserve = NULL,
    exclude = NULL,
    transform = NULL,
    types = NULL,
    methods = NULL,
    method = "auto",
    structure = "auto",
    missing = "preserve",
    constraints = NULL,
    privacy = "standard",
    epsilon = NULL,
    delta = NULL,
    seed = NULL,
    warn = TRUE,
    generate = FALSE,
    compositions = list(),
    totals = 1,
    missing_method = "independent",
    missing_predictors = NULL,
    constraint_rules = list(),
    constraint_config = list(),
    assess_utility = TRUE,
    utility_variables = NULL,
    utility_weights = NULL,
    utility_allow_partial = TRUE,
    utility_models = NULL,
    utility_analytical_config = list(),
    assess_privacy = TRUE,
    quasi_identifiers = NULL,
    sensitive = NULL,
    privacy_record_config = list(),
    privacy_identity_config = list(),
    privacy_config = list()
) {

    ###### 7.1. Input Validation ####

    validated_constraints = .anon_validate_constraints(

        constraints

    )

    arguments = .anon_validate_public_arguments(

        data = data,

        n = n,

        method = method,

        structure = structure,

        missing = missing,

        constraints = NULL,

        privacy = privacy,

        epsilon = epsilon,

        delta = delta,

        seed = seed,

        warn = warn

    )

    arguments["constraints"] = list(

        validated_constraints

    )

    .anon_validate_logical(

        value = generate,

        argument = "generate"

    )

    missing_configuration =

        .anon_validate_public_missingness(

            method = missing_method,

            predictors = missing_predictors

        )

    arguments$missing_method =

        missing_configuration$method

    arguments$missing_predictors =

        missing_configuration$predictors
    
    utility_configuration =

        .anon_validate_public_utility(

            assess_utility = assess_utility,

            variables = utility_variables,

            weights = utility_weights,

            allow_partial = utility_allow_partial

        )
    
    analytical_configuration =

        .anon_validate_public_analytical_utility(

            models = utility_models,

            config = utility_analytical_config

        )
    
    privacy_configuration =

        .anon_validate_public_privacy(

            assess_privacy = assess_privacy,

            quasi_identifiers = quasi_identifiers,

            sensitive = sensitive,

            record_config = privacy_record_config,

            identity_config = privacy_identity_config,

            config = privacy_config

        )


    ###### 7.2. Variable Selection ####

    selection = .anon_resolve_selection(

        data = data,

        variables = variables,

        preserve = preserve,

        exclude = exclude,

        transform = transform,

        methods = methods,

        warn = FALSE
    )

    .anon_validate_public_missingness_selection(

        configuration = missing_configuration,

        selection = selection

    )

    arguments$constraint_configuration =

        .anon_public_constraint_configuration(

            data = data,

            selection = selection,

            constraints = validated_constraints,

            rules = constraint_rules,

            config = constraint_config,

            compositions = compositions,

            totals = totals

        )
    
    utility_configuration =

        .anon_validate_public_utility_scope(

            configuration = utility_configuration,

            selection = selection

        )
    
    analytical_configuration =

        .anon_validate_public_analytical_scope(

            configuration = analytical_configuration,

            selection = selection

        )
    
    privacy_configuration =

        .anon_validate_public_privacy_selection(

            configuration = privacy_configuration,

            selection = selection

        )


    ###### 7.3. Statistical Type Detection ####

    type_classification = .anon_detect_types(

        data = data,

        types = types
    )


    ###### 7.4. Preliminary Privacy Assessment ####

    privacy_assessment =
        .anon_assess_preliminary_privacy(

            selection = selection,

            types = type_classification,

            warn = FALSE
        )


    ###### 7.5. Construct Anonymisation Specification ####

    specification = .anon_create_specification(

        arguments = arguments,

        selection = selection,

        types = type_classification
    )

    specification$generate = generate

    specification$compositions = compositions

    specification$totals = totals

    specification$missing_method =

        arguments$missing_method

    specification$missing_predictors =

        arguments$missing_predictors
    
    specification$constraint_rules =

        arguments$constraint_configuration$rules

    specification$constraint_config =

        arguments$constraint_configuration$config

    specification$constraint_config$on_failure =

        arguments$constraint_configuration$on_failure
    
    specification$assess_utility = assess_utility

    specification$utility_variables = utility_variables

    specification$utility_weights = utility_configuration$weights

    specification$utility_allow_partial = utility_allow_partial

    specification$utility_models =

        .anon_public_analytical_specifications(

            analytical_configuration$models

        )

    specification$utility_analytical_config =

        analytical_configuration$config
    
    specification$assess_privacy = assess_privacy

    specification["quasi_identifiers"] = list(

        quasi_identifiers

    )

    specification["sensitive"] = list(

        sensitive

    )

    specification$privacy_record_config =

        privacy_configuration$record_config

    specification$privacy_identity_config =

        privacy_configuration$identity_config

    specification$privacy_config =

        privacy_configuration$config


    ###### 7.6. Generation Execution ####

    synthetic = NULL

    if (generate) {

        execution =
            .anon_execute_public_generation(
                data = data,

                arguments = arguments,

                selection = selection,

                types = types,

                compositions = compositions,

                totals = totals
            )

        synthetic = execution$data

        generation = execution$generation

    } else {

        generation = .anon_create_generation(
            arguments = arguments
        )
    }


    ###### 7.7. Statistical and Analytical Utility Assessment ####

    utility = .anon_create_utility()

    if (generate) {

        utility =

            .anon_execute_public_statistical_utility(

                original = data,

                synthetic = synthetic,

                configuration = utility_configuration,

                types = types,

                seed = arguments$seed

            )

        generation =

            .anon_integrate_public_utility_generation(

                generation = generation,

                utility = utility

            )

        utility["analytical"] = list(

            .anon_execute_public_analytical_utility(

                original = data,

                synthetic = synthetic,

                configuration = analytical_configuration,

                seed = arguments$seed

            )

        )

        generation =

            .anon_integrate_public_analytical_generation(

                generation = generation,

                analytical = utility$analytical

            )

    }


    ###### 7.7.1. Integrated Privacy Assessment ####

    if (generate) {

        privacy_assessment =

            .anon_execute_public_privacy(

                original = data,

                synthetic = synthetic,

                preliminary = privacy_assessment,

                selection = selection,

                configuration = privacy_configuration,

                types = types,

                seed = arguments$seed,

                utility = utility

            )

        privacy_assessment =

            .anon_integrate_public_privacy_tradeoff(

                privacy = privacy_assessment,

                utility = utility

            )

        generation =

            .anon_integrate_public_privacy_generation(

                generation = generation,

                privacy = privacy_assessment

            )

        generation =

            .anon_integrate_public_tradeoff_generation(

                generation = generation,

                privacy = privacy_assessment

            )

    }


    ###### 7.8. Processing Metadata ####

    metadata = .anon_create_metadata(

        arguments = arguments,

        selection = selection
    )

    if (generate) {

        metadata =
            .anon_update_generation_metadata(
                metadata = metadata,
                generation = generation,
                data = synthetic
            )
    }

    if (generate) {

        metadata =

            .anon_update_public_utility_metadata(

                metadata = metadata,

                utility = utility

            )

        metadata =

            .anon_update_public_analytical_metadata(

                metadata = metadata,

                analytical = utility$analytical

            )

        metadata =

            .anon_update_public_privacy_metadata(

                metadata = metadata,

                privacy = privacy_assessment

            )

        metadata =

            .anon_update_public_tradeoff_metadata(

                metadata = metadata,

                privacy = privacy_assessment

            )

    }


    ###### 7.9. Construct Result Object ####

    result = .anon_new_anonymiser(

        data = synthetic,

        specification = specification,

        selection = selection,

        types = type_classification,

        generation = generation,

        utility = utility,

        privacy = privacy_assessment,

        warnings = privacy_assessment$warnings,

        metadata = metadata,

        original = data

    )


    ###### 7.10. Validate Result Integrity ####

    if (generate) {

        .anon_validate_generated_result(
            result
        )

    } else {

        .anon_validate_planned_result(
            result
        )
    }


    ###### 7.11. Emit Consolidated Diagnostics ####

    .anon_emit_warnings(

        warnings = result$warnings,

        emit = arguments$warn
    )


    ###### 7.12. Return Result ####

    result
}