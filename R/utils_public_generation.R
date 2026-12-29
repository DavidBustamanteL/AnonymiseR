#### 1. Public Generation Validation ####

###### 1.1. Execution Configuration ####

.anon_validate_generation_execution = function(
    selection,
    methods,
    method,
    compositions
) {

    if (length(selection$implicit_preserve) > 0L) {

        .anon_error(

            message = paste(

                "Public generation requires explicit",

                "selection of preserved variables."

            ),

            code = "ANON-G013"

        )

    }

    if (
        length(selection$preserve) > 0L &&
        !method %in% c(
            "auto",
            "independent",
            "conditional"
        )
    ) {

        .anon_error(

            message = paste(

                "The requested generation method",

                "does not support preserved variables."

            ),

            code = "ANON-G013"

        )

    }

    if (length(selection$anonymise) == 0L) {

        .anon_error(

            message = paste(

                "Public generation requires at least",

                "one variable selected for anonymisation."

            ),

            code = "ANON-G013"

        )

    }

    if (!is.list(compositions)) {

        .anon_error(

            message = "Invalid composition specification.",

            code = "ANON-G013"

        )

    }

    if (
        identical(method, "copula") &&
        length(compositions) > 0L
    ) {

        .anon_error(

            message = paste(

                "Standalone copula generation does not",

                "support compositional variables."

            ),

            code = "ANON-G013"

        )

    }

    .anon_validate_public_distribution_methods(

        methods = methods,

        method = method,

        compositions = compositions

    )

    invisible(TRUE)
}


#### 2. Generation Strategy Selection ####

###### 2.1. Resolve Generation Method ####

.anon_resolve_generation_method = function(
    method
) {

    switch(
        method,

        auto = "conditional",

        independent = "independent",

        conditional = "conditional",

        copula = "copula",

        .anon_error(
            message = "Unknown public generation method.",
            code = "ANON-G013"
        )
    )
}


###### 2.2. Resolve Generation Engine ####

.anon_resolve_generation_engine = function(
    method
) {

    switch(
        method,

        independent =
            .anon_generate_independent,

        conditional =
            .anon_generate_multivariate_complete,

        copula =
            .anon_generate_multivariate,

        .anon_error(
            message = "Unknown public generation engine.",
            code = "ANON-G013"
        )
    )
}


#### 3. Generation Execution ####

###### 3.1. Construct Engine Arguments ####

.anon_generation_engine_arguments = function(
    engine,
    data,
    n,
    types,
    method,
    compositions,
    totals,
    seed
) {

    type_inputs = .anon_prepare_public_type_inputs(

        data = data,

        types = types

    )

    data = type_inputs$data

    types = type_inputs$types

    arguments = list(
        data = data,
        n = n,
        seed = seed
    )

    supported = names(
        formals(engine)
    )

    if (!is.null(types)) {

        if (!"types" %in% supported) {

            .anon_error(
                message = paste0(
                    "The selected generation engine ",
                    "does not support manual type overrides."
                ),
                code = "ANON-G013"
            )
        }

        arguments$types = types
    }

    if (
        method %in% c(
            "independent",
            "conditional"
        )
    ) {

        arguments$compositions = compositions

        arguments$totals = totals
    }

    if ("assess_dependence" %in% supported) {

        arguments$assess_dependence = FALSE
    }

    arguments
}


###### 3.2. Execute Generation Engine ####

.anon_execute_generation_engine = function(
    engine,
    arguments
) {

    if (
        is.data.frame(arguments$data) &&
        ncol(arguments$data) == 0L
    ) {

        return(

            list(

                status = "not_generated",

                data = NULL,

                summary = data.frame(

                    variable = character(0),

                    status = character(0),

                    stringsAsFactors = FALSE

                ),

                error_class = NULL

            )

        )

    }

    result = tryCatch(

        do.call(

            what = engine,

            args = arguments

        ),

        error = function(e) {

            list(

                status = "failed",

                data = NULL,

                error_class = class(e)

            )

        }

    )

    .anon_complete_special_generation(

        result = result,

        arguments = arguments

    )
}


#### 4. Synthetic Dataset Assembly ####

###### 4.1. Validate Generated Dataset ####

.anon_validate_generated_dataset = function(
    data,
    requested,
    n
) {

    if (!is.data.frame(data)) {

        return(FALSE)
    }

    if (
        ncol(data) == 0L ||
        nrow(data) == 0L ||
        nrow(data) > n
    ) {

        return(FALSE)
    }

    if (
        anyDuplicated(names(data)) > 0L ||
        !all(names(data) %in% requested)
    ) {

        return(FALSE)
    }

    valid_lengths = vapply(
        data,
        function(x) {

            length(x) == nrow(data)

        },
        logical(1)
    )

    all(valid_lengths)
}


###### 4.2. Assemble Synthetic Dataset ####

.anon_assemble_generated_dataset = function(
    data,
    requested,
    n
) {

    if (
        !.anon_validate_generated_dataset(
            data = data,
            requested = requested,
            n = n
        )
    ) {

        return(NULL)
    }

    generated = requested[
        requested %in% names(data)
    ]

    synthetic = as.data.frame(
        data[
            ,
            generated,
            drop = FALSE
        ]
    )

    rownames(synthetic) = NULL

    synthetic
}


#### 5. Generation Completion ####

###### 5.1. Determine Generation Status ####

.anon_public_generation_status = function(
    data,
    requested,
    n,
    engine_status
) {

    if (identical(engine_status, "failed")) {

        return("failed")
    }

    if (is.null(data)) {

        return("not_generated")
    }

    if (
        identical(names(data), requested) &&
        nrow(data) == n &&
        identical(engine_status, "generated")
    ) {

        return("generated")
    }

    "partially_generated"
}


###### 5.2. Construct Execution Diagnostics ####

.anon_generation_execution_diagnostics = function(
    data,
    requested,
    engine_status,
    error_class = NULL
) {

    generated = if (is.null(data)) {

        character(0)

    } else {

        names(data)
    }

    omitted = setdiff(
        requested,
        generated
    )

    list(

        engine_status = engine_status,

        requested = requested,

        generated = generated,

        omitted = omitted,

        summary = data.frame(

            variable = requested,

            status = ifelse(
                requested %in% generated,
                "generated",
                "not_generated"
            ),

            stringsAsFactors = FALSE
        ),

        error_class = error_class,

        original_records_retained = FALSE,

        fitted_models_retained = FALSE,

        missingness_generated = FALSE,

        constraints_enforced = FALSE,

        assessment_complete = FALSE,

        local_only = TRUE
    )
}


#### 6. Complete Public Generation ####

.anon_execute_public_generation_core = function(
    data,
    arguments,
    selection,
    types = NULL,
    compositions = list(),
    totals = 1
) {

    ###### 6.1. Validate Execution ####

    .anon_validate_generation_execution(
        selection = selection,
        methods = selection$methods,
        method = arguments$method,
        compositions = compositions
    )

    composition_plan = .anon_create_public_composition_plan(
        data = data,
        requested = selection$anonymise,
        types = types,
        compositions = compositions,
        totals = totals
    )

    if (length(compositions) > 0L) {
        totals = composition_plan$totals
    }


    ###### 6.2. Initialise Generation Metadata ####

    generation = .anon_create_generation(
        arguments = arguments
    )

    requested = selection$anonymise


    ###### 6.3. Select Generation Strategy ####

    actual_method =
        .anon_resolve_generation_method(
            method = arguments$method
        )

    engine =
        .anon_resolve_generation_engine(
            method = actual_method
        )


    ###### 6.4. Construct Execution Arguments ####

    engine_arguments =
        .anon_generation_engine_arguments(
            engine = engine,

            data = data[
                ,
                requested,
                drop = FALSE
            ],

            n = arguments$n,

            types = types,

            method = actual_method,

            compositions = compositions,

            totals = totals,

            seed = arguments$seed
        )


    ###### 6.5. Execute Statistical Generation ####

    generated =
        .anon_execute_generation_engine(
            engine = engine,
            arguments = engine_arguments
        )


    ###### 6.6. Assemble Generated Dataset ####

    synthetic =
        .anon_assemble_generated_dataset(
            data = generated$data,
            requested = requested,
            n = arguments$n
        )


    ###### 6.7. Determine Completion Status ####

    status =
        .anon_public_generation_status(
            data = synthetic,
            requested = requested,
            n = arguments$n,
            engine_status = generated$status
        )

    if (identical(status, "failed")) {

        synthetic = NULL
    }

    performed = !is.null(synthetic)


    ###### 6.8. Update Generation Metadata ####

    generation$status = status

    generation$performed = performed

    generation$requested_method =
        arguments$method

    generation$actual_method =
        actual_method

    generation$n_generated =
        if (performed) {

            nrow(synthetic)

        } else {

            0L
        }

    generation$diagnostics =
        .anon_generation_execution_diagnostics(
            data = synthetic,
            requested = requested,
            engine_status = generated$status,
            error_class = generated$error_class
        )


    ###### 6.9. Final Generation Result ####

    type_inputs = .anon_prepare_public_type_inputs(

        data = data[
            ,
            selection$anonymise,
            drop = FALSE
        ],

        types = types

    )

    type_plan = type_inputs$plan

    if (

        !identical(generation$status, "failed") &&

        !identical(

            generation$diagnostics$engine_status,

            "failed"

        )

    ) {

        completed = .anon_complete_special_generation(

            result = list(

                status = generation$status,

                data = synthetic,

                summary = generation$diagnostics$summary

            ),

            arguments = list(

                data = type_inputs$data,

                types = type_inputs$types,

                n = arguments$n,

                compositions = compositions

            )

        )

        if (length(completed$special_generated) > 0L) {

            synthetic = completed$data

            generation$diagnostics$statistical_engine_status =

                generation$diagnostics$engine_status

            generation$status = completed$status

            generation$diagnostics$engine_status =

                completed$status

            generation$diagnostics$summary =

                completed$summary

            generation$diagnostics$special_generated =

                completed$special_generated

        }

    }

    distribution_result =

        .anon_integrate_public_distributions(

            data = type_inputs$data,

            synthetic = synthetic,

            generation = generation,

            type_plan = type_plan,

            methods = selection$methods,

            n = arguments$n,

            seed = arguments$seed,

            compositions = compositions

        )

    synthetic = distribution_result$data

    generation = distribution_result$generation

    composition_result =

        .anon_finalise_public_compositions(

            data = synthetic,

            generation = generation,

            plan = composition_plan,

            n = arguments$n

        )

    synthetic = composition_result$data

    generation = composition_result$generation

    generation$diagnostics$categorical_generation =

        .anon_public_categorical_diagnostics(

            type_plan = type_plan,

            data = synthetic,

            methods = selection$methods,

            distribution_diagnostics =

                generation$diagnostics$
                    distribution_selection$variables

        )

    generation$categorical$performed = any(

        generation$diagnostics$
            categorical_generation$variables$generated

    )

    generation$categorical$posterior_estimated = any(

        generation$diagnostics$
            categorical_generation$variables$
                posterior_estimated,

        na.rm = TRUE

    )

    generation$categorical$observations_generated =

        generation$categorical$performed

    type_outcomes = .anon_assess_public_type_outcomes(

        plan = type_plan,

        data = synthetic

    )

    if (!type_outcomes$identifier_protection_satisfied) {

        generation$status = "failed"

    }

    assembly = .anon_assemble_public_output(

        data = synthetic,

        original = type_inputs$data,

        requested = selection$anonymise,

        n = arguments$n,

        type_plan = type_plan,

        compositions = compositions

    )

    if (identical(assembly$diagnostics$status, "failed")) {

        generation$diagnostics$pre_assembly_engine_status =

            generation$diagnostics$engine_status

        generation$status = "failed"

        generation$diagnostics$engine_status = "failed"

    }

    synthetic = assembly$data

    result = .anon_finalise_public_generation(

        data = synthetic,

        generation = generation,

        requested = selection$anonymise,

        n = arguments$n

    )

    result$generation$diagnostics$dataset_assembly =

        assembly$diagnostics

    if (isTRUE(assembly$diagnostics$output_discarded)) {

        result$generation$diagnostics$execution$
            output_discarded = TRUE

    }

    result$generation$diagnostics$dataset_assembly$
        output_returned =

        !is.null(result$data)

    result$generation$diagnostics$type_integration =

        .anon_assess_public_type_outcomes(

            plan = type_plan,

            data = result$data

        )

    result$generation$diagnostics$type_integration$
        identifier_protection_satisfied =

        type_outcomes$identifier_protection_satisfied

    result$generation$diagnostics$type_integration$
        unexpected_ineligible =

        type_outcomes$unexpected_ineligible

    result$generation =

        .anon_integrate_public_dependence(

            original = type_inputs$data,

            synthetic = result$data,

            generation = result$generation,

            engine_result = generated

        )

    result
}


#### 7. Generation Execution Integrity ####

###### 7.1. Assess Generated Output Integrity ####

.anon_assess_generation_integrity = function(
    data,
    requested,
    n
) {

    available = !is.null(data)

    valid_structure = is.data.frame(data)

    generated = if (valid_structure) {
        names(data)
    } else {
        character(0)
    }

    n_generated = if (valid_structure) {
        nrow(data)
    } else {
        0L
    }

    omitted = setdiff(
        requested,
        generated
    )

    unexpected = setdiff(
        generated,
        requested
    )

    duplicate_names = anyDuplicated(generated) > 0L

    valid_names = (
        !anyNA(generated) &&
        all(nzchar(generated))
    )

    valid_sample_size = (
        valid_structure &&
        n_generated == n
    )

    valid_variables = (
        valid_structure &&
        length(generated) > 0L &&
        length(unexpected) == 0L &&
        !duplicate_names &&
        valid_names
    )

    valid = (
        available &&
        valid_structure &&
        valid_sample_size &&
        valid_variables
    )

    complete = (
        valid &&
        length(omitted) == 0L
    )

    list(

        available = available,

        valid = valid,

        complete = complete,

        valid_structure = valid_structure,

        valid_sample_size = valid_sample_size,

        valid_variables = valid_variables,

        duplicate_names = duplicate_names,

        valid_names = valid_names,

        n_requested = as.integer(n),

        n_generated = as.integer(n_generated),

        p_requested = length(requested),

        p_generated = length(generated),

        requested = requested,

        generated = generated,

        omitted = omitted,

        unexpected = unexpected

    )
}


###### 7.2. Resolve Final Execution Status ####

.anon_resolve_execution_status = function(
    status,
    engine_status,
    integrity
) {

    if (
        identical(status, "failed") ||
        identical(engine_status, "failed")
    ) {

        return("failed")

    }

    if (
        integrity$available &&
        !integrity$valid
    ) {

        return("failed")

    }

    if (!integrity$available) {

        if (
            status %in% c(
                "generated",
                "partially_generated"
            )
        ) {

            return("failed")

        }

        return("unavailable")

    }

    if (
        integrity$complete &&
        identical(status, "generated") &&
        identical(engine_status, "generated")
    ) {

        return("generated")

    }

    if (integrity$valid) {

        return("partially_generated")

    }

    "failed"
}


###### 7.3. Construct Execution Integrity Diagnostics ####

.anon_create_execution_integrity = function(
    generation,
    integrity,
    execution_status
) {

    usable = execution_status %in% c(
        "generated",
        "partially_generated"
    )

    requested_method = generation$requested_method

    attempted_method = generation$actual_method

    executed_method = if (usable) {
        attempted_method
    } else {
        NULL
    }

    n_returned = if (usable) {
        integrity$n_generated
    } else {
        0L
    }

    p_returned = if (usable) {
        integrity$p_generated
    } else {
        0L
    }

    coverage = if (integrity$p_requested > 0L) {

        p_returned / integrity$p_requested

    } else {

        NA_real_

    }

    list(

        status = execution_status,

        requested_method = requested_method,

        attempted_method = attempted_method,

        executed_method = executed_method,

        n_requested = integrity$n_requested,

        n_returned = n_returned,

        p_requested = integrity$p_requested,

        p_returned = p_returned,

        variable_coverage = coverage,

        output_valid = (
            usable &&
            integrity$valid
        ),

        output_complete = identical(
            execution_status,
            "generated"
        ),

        output_discarded = (
            integrity$available &&
            !usable
        ),

        integrity = integrity,

        local_only = TRUE,

        original_records_retained = FALSE,

        fitted_models_retained = FALSE

    )
}


###### 7.4. Finalise Public Generation Result ####

.anon_finalise_public_generation = function(
    data,
    generation,
    requested,
    n
) {

    integrity = .anon_assess_generation_integrity(

        data = data,

        requested = requested,

        n = n

    )

    if (is.null(generation$diagnostics)) {

        generation$diagnostics = list()

    }

    engine_status = generation$diagnostics$engine_status

    execution_status = .anon_resolve_execution_status(

        status = generation$status,

        engine_status = engine_status,

        integrity = integrity

    )

    execution = .anon_create_execution_integrity(

        generation = generation,

        integrity = integrity,

        execution_status = execution_status

    )

    usable = execution_status %in% c(
        "generated",
        "partially_generated"
    )

    if (!usable) {

        data = NULL

    } else {

        ordered = requested[
            requested %in% names(data)
        ]

        data = data[
            ,
            ordered,
            drop = FALSE
        ]

    }

    generation$status = switch(

        execution_status,

        generated = "generated",

        partially_generated = "partially_generated",

        unavailable = "not_generated",

        failed = "failed"

    )

    generation$performed = usable

    generation$n_requested = as.integer(n)

    generation$n_generated = if (usable) {
        as.integer(nrow(data))
    } else {
        0L
    }

    returned = if (usable) {
        names(data)
    } else {
        character(0)
    }

    generation$diagnostics$requested = requested

    generation$diagnostics$generated = returned

    generation$diagnostics$omitted = setdiff(
        requested,
        returned
    )

    generation$diagnostics$execution = execution

    list(

        data = data,

        generation = generation

    )
}


#### 8. Public Variable-Type Integration ####

###### 8.1. Resolve Selected Type Overrides ####

.anon_public_type_overrides = function(
    types,
    variables
) {

    if (
        is.null(types) ||
        length(types) == 0L
    ) {

        return(NULL)

    }

    selected = intersect(
        names(types),
        variables
    )

    if (length(selected) == 0L) {

        return(NULL)

    }

    types[selected]
}


###### 8.2. Resolve Statistical Generation Family ####

.anon_public_type_family = function(
    type,
    potential_identifier = FALSE,
    constant = FALSE,
    all_missing = FALSE
) {

    if (identical(type, "identifier")) {

        return("identifier")

    }

    if (isTRUE(potential_identifier)) {

        return("potential_identifier")

    }

    if (isTRUE(all_missing)) {

        return("all_missing")

    }

    if (isTRUE(constant)) {

        return("constant")

    }

    if (
        type %in% c(
            "continuous",
            "discrete",
            "count",
            "proportion"
        )
    ) {

        return("numerical")

    }

    if (
        type %in% c(
            "binary",
            "nominal",
            "ordinal",
            "logical"
        )
    ) {

        return("categorical")

    }

    if (
        type %in% c(
            "date",
            "datetime",
            "duration"
        )
    ) {

        return("temporal")

    }

    "unsupported"
}


###### 8.3. Construct Public Variable-Type Plan ####

.anon_create_public_type_plan = function(
    data,
    types = NULL
) {

    overrides = .anon_public_type_overrides(

        types = types,

        variables = names(data)

    )

    if (ncol(data) == 0L) {

        information = data.frame(

            variable = character(0),

            type = character(0),

            source = character(0),

            storage_class = character(0),

            family = character(0),

            constant = logical(0),

            all_missing = logical(0),

            bounded_01 = logical(0),

            potential_identifier = logical(0),

            eligible = logical(0),

            stringsAsFactors = FALSE

        )

    } else {

        classification = .anon_detect_types(

            data = data,

            types = overrides

        )

        detected = classification$types

        families = vapply(

            seq_len(nrow(detected)),

            function(i) {

                .anon_public_type_family(

                    type = detected$type[i],

                    potential_identifier =
                        detected$potential_identifier[i],

                    constant =
                        detected$constant[i],

                    all_missing =
                        detected$all_missing[i]

                )

            },

            character(1)

        )

        eligible = !families %in% c(

            "identifier",

            "potential_identifier",

            "unsupported"

        )

        information = data.frame(

            variable = detected$variable,

            type = detected$type,

            source = detected$source,

            storage_class = detected$storage_class,

            family = families,

            constant = detected$constant,

            all_missing = detected$all_missing,

            bounded_01 = detected$bounded_01,

            potential_identifier =
                detected$potential_identifier,

            eligible = eligible,

            stringsAsFactors = FALSE

        )

    }

    list(

        variables = information,

        overrides = overrides,

        eligible = information$variable[
            information$eligible
        ],

        ineligible = information$variable[
            !information$eligible
        ],

        identifiers = information$variable[
            information$family == "identifier"
        ],

        potential_identifiers =
            information$variable[
                information$family ==
                    "potential_identifier"
            ],

        unsupported = information$variable[
            information$family == "unsupported"
        ],

        summary = list(

            total = nrow(information),

            eligible = sum(information$eligible),

            ineligible = sum(!information$eligible),

            automatic = sum(
                information$source == "automatic"
            ),

            manual = sum(
                information$source == "manual"
            ),

            constant = sum(information$constant),

            all_missing = sum(information$all_missing)

        ),

        local_only = TRUE,

        original_records_retained = FALSE

    )
}


###### 8.4. Prepare Type-Compatible Generation Inputs ####

.anon_prepare_public_type_inputs = function(
    data,
    types = NULL
) {

    plan = .anon_create_public_type_plan(

        data = data,

        types = types

    )

    generation_data = data[
        ,
        plan$eligible,
        drop = FALSE
    ]

    generation_types = .anon_public_type_overrides(

        types = plan$overrides,

        variables = plan$eligible

    )

    list(

        data = generation_data,

        types = generation_types,

        plan = plan

    )
}


###### 8.5. Assess Public Type Generation Outcomes ####

.anon_assess_public_type_outcomes = function(
    plan,
    data
) {

    generated = if (is.data.frame(data)) {

        names(data)

    } else {

        character(0)

    }

    information = plan$variables

    information$generated =
        information$variable %in% generated

    information$status = ifelse(

        information$generated,

        "generated",

        ifelse(

            information$eligible,

            "not_generated",

            "ineligible"

        )

    )

    unexpected_ineligible = intersect(

        generated,

        plan$ineligible

    )

    list(

        variables = information,

        eligible = plan$eligible,

        ineligible = plan$ineligible,

        generated = generated,

        omitted = setdiff(

            information$variable,

            generated

        ),

        identifiers = plan$identifiers,

        potential_identifiers =
            plan$potential_identifiers,

        unsupported = plan$unsupported,

        unexpected_ineligible =
            unexpected_ineligible,

        summary = list(

            requested = nrow(information),

            eligible = sum(information$eligible),

            ineligible = sum(!information$eligible),

            generated = sum(information$generated),

            omitted = sum(!information$generated),

            automatic = plan$summary$automatic,

            manual = plan$summary$manual,

            identifiers = length(plan$identifiers),

            potential_identifiers =
                length(plan$potential_identifiers),

            unsupported = length(plan$unsupported)

        ),

        identifier_protection_satisfied =

            length(unexpected_ineligible) == 0L,

        local_only = TRUE,

        original_records_retained = FALSE,

        fitted_models_retained = FALSE

    )
}


###### 8.6. Generate Special Variable Values ####

.anon_generate_special_values = function(
    x,
    family,
    n
) {

    if (identical(family, "all_missing")) {

        return(

            rep(

                x[NA_integer_],

                n

            )

        )

    }

    if (identical(family, "constant")) {

        observed = which(!is.na(x))

        if (length(observed) == 0L) {

            return(NULL)

        }

        return(

            rep(

                x[observed[1L]],

                n

            )

        )

    }

    NULL
}


###### 8.7. Update Special Generation Summary ####

.anon_update_special_generation_summary = function(
    summary,
    generated
) {

    if (length(generated) == 0L) {

        return(summary)

    }

    if (
        is.null(summary) ||
        !is.data.frame(summary)
    ) {

        return(

            data.frame(

                variable = generated,

                status = rep(
                    "generated",
                    length(generated)
                ),

                stringsAsFactors = FALSE

            )

        )

    }

    if (
        !all(
            c("variable", "status") %in%
                names(summary)
        )
    ) {

        return(summary)

    }

    summary$variable = as.character(
        summary$variable
    )

    summary$status = as.character(
        summary$status
    )

    existing = summary$variable %in% generated

    summary$status[existing] = "generated"

    additional = setdiff(

        generated,

        summary$variable

    )

    if (length(additional) > 0L) {

        rows = summary[
            rep(NA_integer_, length(additional)),
            ,
            drop = FALSE
        ]

        rows$variable = additional

        rows$status = "generated"

        summary = rbind(

            summary,

            rows

        )

    }

    rownames(summary) = NULL

    summary
}


###### 8.8. Complete Special Variable Generation ####

.anon_complete_special_generation = function(
    result,
    arguments
) {

    if (
        identical(result$status, "failed") ||
        !is.data.frame(arguments$data)
    ) {

        return(result)

    }

    data = arguments$data

    n = arguments$n

    if (ncol(data) == 0L) {

        return(result)

    }

    plan = .anon_create_public_type_plan(

        data = data,

        types = arguments$types

    )

    information = plan$variables

    special = information$variable[

        information$eligible &

        (

            information$family == "all_missing" |

            (

                information$family == "constant" &

                !information$type %in% c(

                    "binary",

                    "logical",

                    "nominal",

                    "ordinal",

                    "text"

                )

            )

        )

    ]

    composition_variables = unique(

        unlist(

            arguments$compositions,

            use.names = FALSE

        )

    )

    special = setdiff(

        special,

        composition_variables

    )

    if (length(special) == 0L) {

        return(result)

    }

    synthetic = result$data

    if (
        !is.null(synthetic) &&
        (
            !is.data.frame(synthetic) ||
            nrow(synthetic) != n
        )
    ) {

        return(result)

    }

    generated = if (is.data.frame(synthetic)) {

        names(synthetic)

    } else {

        character(0)

    }

    pending = setdiff(

        special,

        generated

    )

    if (length(pending) == 0L) {

        return(result)

    }

    if (is.null(synthetic)) {

        synthetic = data.frame(

            row.names = seq_len(n)

        )

    }

    completed = character(0)

    for (variable in pending) {

        family = information$family[

            match(

                variable,

                information$variable

            )

        ]

        values = .anon_generate_special_values(

            x = data[[variable]],

            family = family,

            n = n

        )

        if (
            !is.null(values) &&
            length(values) == n
        ) {

            synthetic[[variable]] = values

            completed = c(

                completed,

                variable

            )

        }

    }

    if (length(completed) == 0L) {

        return(result)

    }

    ordered = names(data)[

        names(data) %in% names(synthetic)

    ]

    unexpected = setdiff(

        names(synthetic),

        ordered

    )

    synthetic = synthetic[
        ,
        c(ordered, unexpected),
        drop = FALSE
    ]

    result$data = synthetic

    result$summary =

        .anon_update_special_generation_summary(

            summary = result$summary,

            generated = completed

        )

    complete = (

        nrow(synthetic) == n &&

        setequal(

            names(synthetic),

            names(data)

        )

    )

    result$status = if (complete) {

        "generated"

    } else {

        "partially_generated"

    }

    result$special_generated = completed

    result
}


#### 9. Public Distribution Selection ####

###### 9.1. Supported Explicit Distribution Models ####

.anon_public_distribution_models = function() {

    list(

        continuous = c(

            "normal",

            "lognormal",

            "exponential",

            "gamma",

            "weibull",

            "logistic"

        ),

        discrete = c(

            "discretised_normal"

        ),

        count = c(

            "poisson",

            "negative_binomial",

            "geometric",

            "binomial"

        ),

        proportion = c(

            "beta"

        ),

        binary = c(

            "bernoulli"

        )

    )
}


###### 9.2. Resolve Explicit Distribution Specifications ####

.anon_public_distribution_specs = function(
    methods
) {

    if (

        is.null(methods) ||

        length(methods) == 0L

    ) {

        return(list())

    }

    result = list()

    for (variable in names(methods)) {

        specification = methods[[variable]]

        model = if (is.character(specification)) {

            specification

        } else {

            specification$method

        }

        if (identical(model, "auto")) {

            next

        }

        arguments = if (is.list(specification)) {

            specification$arguments

        } else {

            NULL

        }

        if (

            is.null(arguments) &&

            is.list(specification)

        ) {

            arguments = specification[

                setdiff(

                    names(specification),

                    c("method", "arguments")

                )

            ]

        }

        if (is.null(arguments)) {

            arguments = list()

        }

        fallback = arguments$fallback

        if (is.null(fallback)) {

            fallback = "none"

        }

        arguments$fallback = NULL

        result[[variable]] = list(

            model = model,

            arguments = arguments,

            fallback = fallback

        )

    }

    result
}


###### 9.3. Validate Explicit Distribution Specifications ####

.anon_validate_public_distribution_methods = function(
    methods,
    method,
    compositions = list()
) {

    specifications =

        .anon_public_distribution_specs(methods)

    if (length(specifications) == 0L) {

        return(invisible(TRUE))

    }

    if (

        !identical(

            .anon_resolve_generation_method(method),

            "independent"

        )

    ) {

        .anon_error(

            message = paste0(

                "Explicit statistical method overrides ",
                "currently require independent generation."

            ),

            code = "ANON-G013"

        )

    }

    numerical = unique(

        unlist(

            .anon_public_distribution_models(),

            use.names = FALSE

        )

    )

    categorical = .anon_public_categorical_methods()

    supported = unique(

        c(

            numerical,

            categorical

        )

    )

    composition_variables = unique(

        unlist(

            compositions,

            use.names = FALSE

        )

    )

    for (variable in names(specifications)) {

        specification = specifications[[variable]]

        if (!specification$model %in% supported) {

            .anon_error(

                message = paste0(

                    "Unsupported public statistical method ",
                    "for variable: ",
                    variable,
                    "."

                ),

                code = "ANON-G013"

            )

        }

        if (

            !specification$fallback %in%

                c("none", "auto")

        ) {

            .anon_error(

                message = paste0(

                    "Invalid distribution fallback ",
                    "specification for variable: ",
                    variable,
                    "."

                ),

                code = "ANON-G013"

            )

        }

        if (variable %in% composition_variables) {

            .anon_error(

                message = paste0(

                    "Individual statistical overrides ",
                    "cannot be applied to composition ",
                    "components: ",
                    variable,
                    "."

                ),

                code = "ANON-G013"

            )

        }

        if (specification$model %in% categorical) {

            if (

                !identical(

                    specification$fallback,

                    "none"

                )

            ) {

                .anon_error(

                    message = paste0(

                        "Automatic fallback is not available ",
                        "for explicit Bayesian categorical ",
                        "generation."

                    ),

                    code = "ANON-G013"

                )

            }

            .anon_public_categorical_config(

                arguments = specification$arguments

            )

        } else {

            supplied = names(

                specification$arguments

            )

            available = setdiff(

                names(formals(.anon_fit_model)),

                c("x", "model", "...")

            )

            if (!all(supplied %in% available)) {

                .anon_error(

                    message = paste0(

                        "Unsupported distribution fitting ",
                        "arguments for variable: ",
                        variable,
                        "."

                    ),

                    code = "ANON-G013"

                )

            }

        }

    }

    invisible(TRUE)
}


###### 9.4. Distribution and Statistical Type Compatibility ####

.anon_public_distribution_compatible = function(
    model,
    type
) {

    supported = .anon_public_distribution_models()

    if (!type %in% names(supported)) {

        return(FALSE)

    }

    model %in% supported[[type]]
}


###### 9.5. Automatic Distribution Fitting Diagnostics ####

.anon_public_distribution_fit_diagnostics = function(
    data,
    types = NULL
) {

    empty = data.frame(

        variable = character(0),

        selected_model = character(0),

        fitted = logical(0),

        stringsAsFactors = FALSE

    )

    if (
        !is.data.frame(data) ||
        ncol(data) == 0L
    ) {

        return(empty)

    }

    arguments = list(

        data = data

    )

    if ("types" %in% names(formals(.anon_fit_data))) {

        arguments$types =

            .anon_public_type_overrides(

                types = types,

                variables = names(data)

            )

    }

    fitted = tryCatch(

        do.call(

            what = .anon_fit_data,

            args = arguments

        ),

        error = function(e) NULL

    )

    if (
        is.null(fitted) ||
        !is.data.frame(fitted$summary)
    ) {

        return(empty)

    }

    summary = fitted$summary

    required = c(

        "variable",

        "selected_model",

        "fitted"

    )

    if (!all(required %in% names(summary))) {

        return(empty)

    }

    summary[
        ,
        required,
        drop = FALSE
    ]
}


###### 9.6. Distribution Override Seed ####

.anon_public_distribution_seed = function(
    seed,
    index
) {

    if (is.null(seed)) {

        return(NULL)

    }

    modulus = as.double(
        .Machine$integer.max
    ) + 1

    derived = (

        as.double(seed) +

        104729 * as.double(index)

    ) %% modulus

    as.integer(derived)
}


###### 9.7. Execute Individual Distribution Override ####

.anon_execute_distribution_override = function(
    x,
    type,
    specification,
    n,
    seed = NULL
) {

    result = list(

        status = "not_generated",

        requested_model = specification$model,

        actual_model = NA_character_,

        fitted = FALSE,

        values = NULL

    )

    if (
        !is.numeric(x) ||
        !.anon_public_distribution_compatible(

            model = specification$model,

            type = type

        )
    ) {

        result$status = "incompatible"

        return(result)

    }

    fit = tryCatch(

        do.call(

            what = .anon_fit_model,

            args = c(

                list(

                    x = x,

                    model = specification$model

                ),

                specification$arguments

            )

        ),

        error = function(e) NULL

    )

    if (

        is.null(fit) ||

        is.null(fit$parameters) ||

        !identical(

            fit$model,

            specification$model

        )

    ) {

        result$status = "fit_failed"

        return(result)

    }

    result$fitted = TRUE

    generated = tryCatch(

        .anon_generate_model(

            fit = fit,

            n = n,

            seed = seed

        ),

        error = function(e) NULL

    )

    values = generated$values

    if (

        is.null(values) ||

        !is.numeric(values) ||

        length(values) != n ||

        !all(is.finite(values))

    ) {

        result$status = "generation_failed"

        return(result)

    }

    if (
        type %in% c(
            "discrete",
            "count",
            "binary"
        )
    ) {

        if (
            any(

                abs(values - round(values)) >

                    sqrt(.Machine$double.eps)

            )
        ) {

            result$status = "invalid_output"

            return(result)

        }

    }

    if (
        identical(type, "count") &&
        any(values < 0)
    ) {

        result$status = "invalid_output"

        return(result)

    }

    if (
        identical(type, "proportion") &&
        any(values < 0 | values > 1)
    ) {

        result$status = "invalid_output"

        return(result)

    }

    if (
        identical(type, "binary") &&
        !all(values %in% c(0, 1))
    ) {

        result$status = "invalid_output"

        return(result)

    }

    if (
        is.integer(x) &&
        type %in% c(
            "discrete",
            "count",
            "binary"
        ) &&
        all(abs(values) <= .Machine$integer.max)
    ) {

        values = as.integer(round(values))

    }

    result$status = "generated"

    result$actual_model = specification$model

    result$values = values

    result
}


###### 9.8. Integrate Public Distribution Selection ####

.anon_integrate_public_distributions = function(
    data,
    synthetic,
    generation,
    type_plan,
    methods,
    n,
    seed = NULL,
    compositions = list()
) {

    information = type_plan$variables

    specifications =

        .anon_public_distribution_specs(methods)

    numerical = information$variable[

        information$eligible &

        information$family == "numerical"

    ]

    composition_variables = unique(

        unlist(

            compositions,

            use.names = FALSE

        )

    )

    automatic = setdiff(

        numerical,

        c(

            names(specifications),

            composition_variables

        )

    )

    fitting = .anon_public_distribution_fit_diagnostics(

        data = data[
            ,
            automatic,
            drop = FALSE
        ],

        types = type_plan$overrides

    )

    diagnostics = data.frame(

        variable = information$variable,

        requested_model = rep(

            "auto",

            nrow(information)

        ),

        selected_model = rep(

            NA_character_,

            nrow(information)

        ),

        actual_model = rep(

            NA_character_,

            nrow(information)

        ),

        fitted = rep(

            NA,

            nrow(information)

        ),

        posterior_estimated = rep(

            NA,

            nrow(information)

        ),

        fallback = rep(

            "none",

            nrow(information)

        ),

        status = rep(

            "not_applicable",

            nrow(information)

        ),

        stringsAsFactors = FALSE

    )

    for (variable in automatic) {

        index = match(

            variable,

            diagnostics$variable

        )

        fit_index = match(

            variable,

            fitting$variable

        )

        if (!is.na(fit_index)) {

            diagnostics$selected_model[index] =

                as.character(

                    fitting$selected_model[fit_index]

                )

            diagnostics$fitted[index] =

                fitting$fitted[fit_index]

        }

        diagnostics$status[index] = if (

            variable %in% names(synthetic)

        ) {

            "generated"

        } else {

            "not_generated"

        }

    }

    if (

        !identical(generation$status, "failed") &&

        (

            is.null(synthetic) ||

            (

                is.data.frame(synthetic) &&

                nrow(synthetic) == n

            )

        )

    ) {

        for (variable in names(specifications)) {

            index = match(

                variable,

                diagnostics$variable

            )

            if (is.na(index)) {

                next

            }

            specification = specifications[[variable]]

            diagnostics$requested_model[index] =

                specification$model

            diagnostics$fallback[index] =

                specification$fallback

            if (!information$eligible[index]) {

                diagnostics$status[index] =

                    "ineligible"

                next

            }

            variable_seed = .anon_public_distribution_seed(

                seed = seed,

                index = index

            )

            generated = if (

                specification$model %in%

                    .anon_public_categorical_methods()

            ) {

                .anon_execute_categorical_override(

                    x = data[[variable]],

                    variable = variable,

                    type = information$type[index],

                    specification = specification,

                    n = n,

                    seed = variable_seed,

                    potential_identifier =

                        information$
                            potential_identifier[index]

                )

            } else {

                .anon_execute_distribution_override(

                    x = data[[variable]],

                    type = information$type[index],

                    specification = specification,

                    n = n,

                    seed = variable_seed

                )

            }

            if (

                !is.null(

                    generated$posterior_estimated

                )

            ) {

                diagnostics$posterior_estimated[index] =

                    generated$posterior_estimated

            }

            diagnostics$fitted[index] =

                generated$fitted

            diagnostics$status[index] =

                generated$status

            diagnostics$actual_model[index] =

                generated$actual_model

            if (
                identical(
                    generated$status,
                    "generated"
                )
            ) {

                if (is.null(synthetic)) {

                    synthetic = data.frame(

                        row.names = seq_len(n)

                    )

                }

                synthetic[[variable]] =

                    generated$values

                diagnostics$selected_model[index] =

                    generated$actual_model

            } else if (

                identical(

                    specification$fallback,

                    "auto"

                ) &&

                variable %in% names(synthetic)

            ) {

                diagnostics$status[index] =

                    "fallback_generated"

            } else {

                if (variable %in% names(synthetic)) {

                    synthetic[[variable]] = NULL

                }

            }

        }

        if (
            length(specifications) > 0L &&
            !is.null(synthetic)
        ) {

            if (ncol(synthetic) == 0L) {

                synthetic = NULL

            } else {

                ordered = information$variable[

                    information$variable %in%

                        names(synthetic)

                ]

                synthetic = synthetic[
                    ,
                    c(

                        ordered,

                        setdiff(

                            names(synthetic),

                            ordered

                        )

                    ),
                    drop = FALSE
                ]

            }

        }

        if (length(specifications) > 0L) {

            generation$diagnostics$
                previous_engine_status =

                generation$diagnostics$engine_status

            generation$status = if (

                is.null(synthetic)

            ) {

                "not_generated"

            } else if (

                setequal(

                    names(synthetic),

                    information$variable

                ) &&

                all(

                    diagnostics$status[
                        diagnostics$requested_model != "auto"
                    ] %in% c(

                        "generated",

                        "fallback_generated"

                    )

                )

            ) {

                "generated"

            } else {

                "partially_generated"

            }

            generation$diagnostics$engine_status =

                generation$status

        }

    }

    generation$diagnostics$distribution_selection = list(

        variables = diagnostics,

        reference_fitting = fitting,

        summary = list(

            automatic = length(automatic),

            explicit = length(specifications),

            fitted = sum(

                diagnostics$fitted,

                na.rm = TRUE

            ),

            fit_failed = sum(

                diagnostics$status == "fit_failed"

            ),

            fallbacks = sum(

                diagnostics$status == "fallback_generated"

            )

        ),

        local_only = TRUE,

        fitted_models_retained = FALSE,

        original_records_retained = FALSE

    )

    list(

        data = synthetic,

        generation = generation

    )
}


#### 10. Public Bayesian Categorical Generation ####

###### 10.1. Supported Public Categorical Methods ####

.anon_public_categorical_methods = function() {

    c(

        "dirichlet",

        "dirichlet_categorical",

        "beta_bernoulli"

    )
}


###### 10.2. Resolve Categorical Method Identifiers ####

.anon_resolve_public_categorical_method = function(
    method
) {

    if (identical(method, "dirichlet")) {

        return("dirichlet_categorical")

    }

    method
}


###### 10.3. Public Categorical Configuration ####

.anon_public_categorical_config = function(
    arguments = list()
) {

    if (is.null(arguments)) {

        arguments = list()

    }

    if (
        !is.null(arguments$alpha) &&
        !is.null(arguments$prior)
    ) {

        .anon_error(

            message = paste0(

                "Specify either alpha or prior, ",
                "but not both."

            ),

            code = "ANON-G013"

        )

    }

    if (!is.null(arguments$alpha)) {

        arguments$prior = arguments$alpha

        arguments$alpha = NULL

    }

    supported = names(

        formals(.anon_categorical_config)

    )

    if (!all(names(arguments) %in% supported)) {

        .anon_error(

            message = paste0(

                "Unsupported Bayesian categorical ",
                "generation arguments."

            ),

            code = "ANON-G013"

        )

    }

    do.call(

        what = .anon_categorical_config,

        args = arguments

    )
}


###### 10.4. Resolve Categorical Fitting Type ####

.anon_public_categorical_fitting_type = function(
    x,
    type,
    method
) {

    method = .anon_resolve_public_categorical_method(

        method

    )

    if (
        identical(method, "beta_bernoulli") &&
        type %in% c("binary", "logical")
    ) {

        return("binary")

    }

    if (
        identical(method, "dirichlet_categorical") &&
        type %in% c("nominal", "ordinal")
    ) {

        return(type)

    }

    if (
        identical(method, "dirichlet_categorical") &&
        identical(type, "binary") &&
        (
            is.factor(x) ||
            is.character(x)
        )
    ) {

        if (is.ordered(x)) {

            return("ordinal")

        }

        return("nominal")

    }

    NULL
}


###### 10.5. Validate Generated Categorical Values ####

.anon_validate_public_categorical_values = function(
    original,
    generated,
    n
) {

    if (

        is.null(generated) ||

        length(generated) != n ||

        anyNA(generated)

    ) {

        return(FALSE)

    }

    observed = unique(

        as.character(

            original[!is.na(original)]

        )

    )

    if (

        !all(

            as.character(generated) %in%

                observed

        )

    ) {

        return(FALSE)

    }

    if (is.factor(original)) {

        if (!is.factor(generated)) {

            return(FALSE)

        }

        if (

            !identical(

                is.ordered(original),

                is.ordered(generated)

            )

        ) {

            return(FALSE)

        }

        expected_levels = levels(original)[

            levels(original) %in%

                levels(generated)

        ]

        if (

            !identical(

                levels(generated),

                expected_levels

            )

        ) {

            return(FALSE)

        }

    }

    if (
        is.logical(original) &&
        !is.logical(generated)
    ) {

        return(FALSE)

    }

    if (
        is.character(original) &&
        !is.character(generated)
    ) {

        return(FALSE)

    }

    if (
        is.numeric(original) &&
        !is.numeric(generated)
    ) {

        return(FALSE)

    }

    TRUE
}


###### 10.6. Execute Bayesian Categorical Override ####

.anon_execute_categorical_override = function(
    x,
    variable,
    type,
    specification,
    n,
    seed = NULL,
    potential_identifier = FALSE
) {

    result = list(

        status = "not_generated",

        requested_model = specification$model,

        actual_model = NA_character_,

        fitted = FALSE,

        posterior_estimated = FALSE,

        values = NULL

    )

    if (

        isTRUE(potential_identifier) ||

        identical(type, "identifier")

    ) {

        result$status = "ineligible"

        return(result)

    }

    fitting_type =

        .anon_public_categorical_fitting_type(

            x = x,

            type = type,

            method = specification$model

        )

    if (is.null(fitting_type)) {

        result$status = "incompatible"

        return(result)

    }

    config = .anon_public_categorical_config(

        arguments = specification$arguments

    )

    fitted = tryCatch(

        .anon_fit_categorical(

            x = x,

            variable = variable,

            type = fitting_type,

            potential_identifier = potential_identifier,

            config = config

        ),

        error = function(e) NULL

    )

    if (

        is.null(fitted) ||

        !isTRUE(fitted$fitted)

    ) {

        result$status = "fit_failed"

        return(result)

    }

    result$fitted = TRUE

    requested_model =

        .anon_resolve_public_categorical_method(

            specification$model

        )

    compatible_model = (

        identical(

            fitted$model,

            requested_model

        ) ||

        (

            identical(

                fitted$model,

                "constant_category"

            ) &&

            isTRUE(config$allow_constant)

        )

    )

    if (!compatible_model) {

        result$status = "incompatible"

        return(result)

    }

    result$posterior_estimated =

        !is.null(fitted$posterior) &&

        fitted$model %in% c(

            "dirichlet_categorical",

            "beta_bernoulli"

        )

    generated = tryCatch(

        .anon_generate_categorical_variable(

            fitted = fitted,

            n = n,

            seed = seed,

            config = config

        ),

        error = function(e) NULL

    )

    if (

        is.null(generated) ||

        !identical(

            generated$status,

            "generated"

        )

    ) {

        result$status = "generation_failed"

        return(result)

    }

    valid = .anon_validate_public_categorical_values(

        original = x,

        generated = generated$values,

        n = n

    )

    if (!valid) {

        result$status = "invalid_output"

        return(result)

    }

    result$status = "generated"

    result$actual_model = fitted$model

    result$values = generated$values

    result
}


###### 10.7. Construct Public Categorical Diagnostics ####

.anon_public_categorical_diagnostics = function(
    type_plan,
    data,
    methods,
    distribution_diagnostics
) {

    specifications =

        .anon_public_distribution_specs(methods)

    information = type_plan$variables

    categorical = information[

        information$type %in% c(

            "binary",

            "logical",

            "nominal",

            "ordinal"

        ),

        ,

        drop = FALSE

    ]

    generated = if (is.data.frame(data)) {

        names(data)

    } else {

        character(0)

    }

    diagnostics = data.frame(

        variable = categorical$variable,

        type = categorical$type,

        requested_model = rep(

            "auto",

            nrow(categorical)

        ),

        actual_model = rep(

            NA_character_,

            nrow(categorical)

        ),

        explicit = rep(

            FALSE,

            nrow(categorical)

        ),

        user_prior = rep(

            FALSE,

            nrow(categorical)

        ),

        posterior_estimated = rep(

            NA,

            nrow(categorical)

        ),

        probabilities = rep(

            NA_character_,

            nrow(categorical)

        ),

        eligible = categorical$eligible,

        generated = categorical$variable %in%

            generated,

        status = rep(

            "not_generated",

            nrow(categorical)

        ),

        stringsAsFactors = FALSE

    )

    for (i in seq_len(nrow(categorical))) {

        variable = categorical$variable[i]

        specification = specifications[[variable]]

        diagnostics$status[i] = if (

            !categorical$eligible[i]

        ) {

            "ineligible"

        } else if (

            diagnostics$generated[i]

        ) {

            "generated"

        } else {

            "not_generated"

        }

        if (is.null(specification)) {

            next

        }

        if (

            !specification$model %in%

                .anon_public_categorical_methods()

        ) {

            next

        }

        diagnostics$explicit[i] = TRUE

        diagnostics$requested_model[i] =

            specification$model

        diagnostics$user_prior[i] = (

            !is.null(specification$arguments$alpha) ||

            !is.null(specification$arguments$prior)

        )

        config = .anon_public_categorical_config(

            arguments = specification$arguments

        )

        diagnostics$probabilities[i] =

            config$probabilities

        if (
            is.data.frame(distribution_diagnostics)
        ) {

            index = match(

                variable,

                distribution_diagnostics$variable

            )

            if (!is.na(index)) {

                diagnostics$actual_model[i] =

                    distribution_diagnostics$
                        actual_model[index]

                diagnostics$status[i] =

                    distribution_diagnostics$
                        status[index]

                if (

                    "posterior_estimated" %in%

                        names(distribution_diagnostics)

                ) {

                    diagnostics$posterior_estimated[i] =

                        distribution_diagnostics$
                            posterior_estimated[index]

                }

            }

        }

    }

    list(

        variables = diagnostics,

        summary = list(

            requested = nrow(diagnostics),

            eligible = sum(diagnostics$eligible),

            generated = sum(diagnostics$generated),

            omitted = sum(!diagnostics$generated),

            explicit = sum(diagnostics$explicit),

            automatic = sum(!diagnostics$explicit),

            user_priors = sum(diagnostics$user_prior),

            posterior_estimated = sum(

                diagnostics$posterior_estimated,

                na.rm = TRUE

            )

        ),

        local_only = TRUE,

        original_records_retained = FALSE,

        fitted_models_retained = FALSE,

        category_counts_retained = FALSE,

        posterior_parameters_retained = FALSE

    )
}


#### 11. Public Compositional Data Generation ####

###### 11.1. Resolve Public Composition Totals ####

.anon_public_composition_totals = function(
    compositions,
    totals
) {

    groups = names(compositions)

    if (length(compositions) == 0L) {

        return(numeric(0))

    }

    if (

        !is.numeric(totals) ||

        length(totals) == 0L ||

        anyNA(totals) ||

        any(!is.finite(totals)) ||

        any(totals <= 0)

    ) {

        .anon_error(

            message = paste0(

                "Composition totals must be positive ",
                "finite numerical values."

            ),

            code = "ANON-G013"

        )

    }

    if (
        length(totals) == 1L &&
        is.null(names(totals))
    ) {

        result = rep(

            as.numeric(totals),

            length(groups)

        )

        names(result) = groups

        return(result)

    }

    if (

        is.null(names(totals)) ||

        anyNA(names(totals)) ||

        anyDuplicated(names(totals)) > 0L ||

        !setequal(

            names(totals),

            groups

        )

    ) {

        .anon_error(

            message = paste0(

                "Named composition totals must correspond ",
                "exactly to the specified composition groups."

            ),

            code = "ANON-G013"

        )

    }

    totals[groups]
}


###### 11.2. Validate Public Composition Groups ####

.anon_validate_public_composition_groups = function(
    compositions,
    available
) {

    if (!is.list(compositions)) {

        .anon_error(

            message = "Compositions must be specified as a list.",

            code = "ANON-G013"

        )

    }

    if (length(compositions) == 0L) {

        return(invisible(TRUE))

    }

    groups = names(compositions)

    if (

        is.null(groups) ||

        anyNA(groups) ||

        any(!nzchar(groups)) ||

        anyDuplicated(groups) > 0L

    ) {

        .anon_error(

            message = paste0(

                "Composition groups must have unique, ",
                "non-empty names."

            ),

            code = "ANON-G013"

        )

    }

    assigned = character(0)

    for (group in groups) {

        variables = compositions[[group]]

        if (

            !is.character(variables) ||

            length(variables) < 2L ||

            anyNA(variables) ||

            any(!nzchar(variables)) ||

            anyDuplicated(variables) > 0L

        ) {

            .anon_error(

                message = paste0(

                    "Composition groups must contain at ",
                    "least two distinct variables: ",

                    group,

                    "."

                ),

                code = "ANON-G013"

            )

        }

        if (!all(variables %in% available)) {

            .anon_error(

                message = paste0(

                    "Composition group contains unavailable ",
                    "or unselected variables: ",

                    group,

                    "."

                ),

                code = "ANON-G013"

            )

        }

        if (any(variables %in% assigned)) {

            .anon_error(

                message = paste0(

                    "Composition groups must not overlap."

                ),

                code = "ANON-G013"

            )

        }

        assigned = c(

            assigned,

            variables

        )

    }

    invisible(TRUE)
}


###### 11.3. Assess Original Composition Eligibility ####

.anon_assess_public_composition_input = function(
    data,
    variables,
    total,
    config = .anon_compositional_config()
) {

    values = data[
        ,
        variables,
        drop = FALSE
    ]

    numerical = vapply(

        values,

        is.numeric,

        logical(1)

    )

    if (!all(numerical)) {

        .anon_error(

            message = paste0(

                "All composition components must be ",
                "numerical variables."

            ),

            code = "ANON-G013"

        )

    }

    values = as.matrix(values)

    observed = values[!is.na(values)]

    if (

        any(!is.finite(observed)) ||

        any(observed < 0)

    ) {

        .anon_error(

            message = paste0(

                "Composition components must be finite ",
                "and non-negative."

            ),

            code = "ANON-G013"

        )

    }

    complete = stats::complete.cases(values)

    complete_values = values[
        complete,
        ,
        drop = FALSE
    ]

    totals = rowSums(complete_values)

    invalid_totals = sum(

        abs(totals / total - 1) >

            config$sum_tolerance

    )

    if (invalid_totals > 0L) {

        .anon_error(

            message = paste0(

                "Complete composition observations must ",
                "sum to the specified total."

            ),

            code = "ANON-G013"

        )

    }

    boundary = if (nrow(complete_values) > 0L) {

        rowSums(

            complete_values <= 0 |

            complete_values >= total

        ) > 0L

    } else {

        logical(0)

    }

    status = if (

        sum(boundary) > 0L

    ) {

        "boundary_not_supported"

    } else if (

        sum(complete) < config$min_complete

    ) {

        "insufficient_complete"

    } else {

        "eligible"

    }

    list(

        status = status,

        eligible = identical(

            status,

            "eligible"

        ),

        n_original = nrow(values),

        n_complete = sum(complete),

        n_incomplete = sum(!complete),

        n_boundary = sum(boundary),

        n_zero_components = sum(

            values == 0,

            na.rm = TRUE

        ),

        total = total,

        zero_replacement_performed = FALSE

    )
}


###### 11.4. Construct Public Composition Plan ####

.anon_create_public_composition_plan = function(
    data,
    requested = names(data),
    types = NULL,
    compositions = list(),
    totals = 1
) {

    .anon_validate_public_composition_groups(

        compositions = compositions,

        available = intersect(

            names(data),

            requested

        )

    )

    totals = .anon_public_composition_totals(

        compositions = compositions,

        totals = totals

    )

    if (length(compositions) == 0L) {

        return(

            list(

                groups = list(),

                totals = numeric(0),

                assessments = list(),

                variables = character(0)

            )

        )

    }

    variables = unique(

        unlist(

            compositions,

            use.names = FALSE

        )

    )

    type_plan = .anon_create_public_type_plan(

        data = data[
            ,
            variables,
            drop = FALSE
        ],

        types = types

    )

    if (!all(variables %in% type_plan$eligible)) {

        .anon_error(

            message = paste0(

                "Composition groups cannot contain ",
                "protected identifiers or unsupported variables."

            ),

            code = "ANON-G013"

        )

    }

    assessments = list()

    for (group in names(compositions)) {

        assessments[[group]] =

            .anon_assess_public_composition_input(

                data = data,

                variables = compositions[[group]],

                total = totals[[group]]

            )

    }

    list(

        groups = compositions,

        totals = totals,

        assessments = assessments,

        variables = variables,

        local_only = TRUE,

        original_records_retained = FALSE

    )
}


###### 11.5. Assess Generated Composition Integrity ####

.anon_assess_public_composition_output = function(
    data,
    variables,
    total,
    n,
    tolerance = 1e-8
) {

    available = if (is.data.frame(data)) {

        intersect(

            variables,

            names(data)

        )

    } else {

        character(0)

    }

    complete = (

        length(available) == length(variables)

    )

    result = list(

        available = length(available) > 0L,

        complete = complete,

        valid = FALSE,

        generated = available,

        omitted = setdiff(

            variables,

            available

        ),

        n_generated = 0L,

        non_negative = FALSE,

        totals_preserved = FALSE,

        max_total_error = NA_real_,

        status = "not_generated"

    )

    if (!result$available) {

        return(result)

    }

    if (!complete) {

        result$status = "partial_group"

        return(result)

    }

    if (

        !is.data.frame(data) ||

        nrow(data) != n

    ) {

        result$status = "invalid_output"

        return(result)

    }

    values = data[
        ,
        variables,
        drop = FALSE
    ]

    if (

        !all(

            vapply(

                values,

                is.numeric,

                logical(1)

            )

        )

    ) {

        result$status = "invalid_output"

        return(result)

    }

    values = as.matrix(values)

    result$n_generated = nrow(values)

    if (

        anyNA(values) ||

        any(!is.finite(values))

    ) {

        result$status = "invalid_output"

        return(result)

    }

    result$non_negative = all(

        values >= 0

    )

    errors = abs(

        rowSums(values) - total

    )

    result$max_total_error = max(errors)

    result$totals_preserved = all(

        errors <= tolerance * max(1, total)

    )

    result$valid = (

        result$non_negative &&

        result$totals_preserved

    )

    result$status = if (result$valid) {

        "generated"

    } else {

        "invalid_output"

    }

    result
}


###### 11.6. Finalise Public Composition Generation ####

.anon_finalise_public_compositions = function(
    data,
    generation,
    plan,
    n
) {

    if (length(plan$groups) == 0L) {

        return(

            list(

                data = data,

                generation = generation

            )

        )

    }

    diagnostics = list()

    discarded = character(0)

    for (group in names(plan$groups)) {

        variables = plan$groups[[group]]

        original = plan$assessments[[group]]

        generated =

            .anon_assess_public_composition_output(

                data = data,

                variables = variables,

                total = plan$totals[[group]],

                n = n

            )

        valid = (

            original$eligible &&

            generated$valid &&

            !identical(generation$status, "failed")

        )

        status = if (!original$eligible) {

            original$status

        } else if (

            identical(generation$status, "failed")

        ) {

            "failed"

        } else {

            generated$status

        }

        if (!valid) {

            discarded = c(

                discarded,

                generated$generated

            )

        }

        diagnostics[[group]] = list(

            group = group,

            variables = variables,

            model = "dirichlet",

            total = plan$totals[[group]],

            status = status,

            input = original,

            output = generated,

            generated = valid,

            components_discarded =

                !valid && generated$available,

            zero_replacement_performed = FALSE

        )

    }

    discarded = unique(discarded)

    if (

        length(discarded) > 0L &&

        is.data.frame(data) &&

        nrow(data) == n &&

        anyDuplicated(names(data)) == 0L

    ) {

        data = data[
            ,
            setdiff(

                names(data),

                discarded

            ),
            drop = FALSE
        ]

        if (ncol(data) == 0L) {

            data = NULL

        }

        if (!identical(generation$status, "failed")) {

            generation$diagnostics$
                previous_composition_engine_status =

                generation$diagnostics$engine_status

            generation$status = if (is.null(data)) {

                "not_generated"

            } else {

                "partially_generated"

            }

            generation$diagnostics$engine_status =

                generation$status

        }

    }

    generated_groups = vapply(

        diagnostics,

        function(group) {

            group$generated

        },

        logical(1)

    )

    summary = data.frame(

        group = names(diagnostics),

        status = vapply(

            diagnostics,

            function(group) {

                group$status

            },

            character(1)

        ),

        total = as.numeric(plan$totals),

        generated = unname(generated_groups),

        stringsAsFactors = FALSE

    )

    generation$diagnostics$composition_generation = list(

        groups = diagnostics,

        summary = summary,

        counts = list(

            requested = length(plan$groups),

            generated = sum(generated_groups),

            omitted = sum(!generated_groups)

        ),

        discarded_variables = discarded,

        local_only = TRUE,

        original_records_retained = FALSE,

        fitted_models_retained = FALSE

    )

    generation$compositional$groups_specified = TRUE

    generation$compositional$performed = any(

        generated_groups

    )

    generation$compositional$observations_generated = any(

        generated_groups

    )

    generation$compositional$composition_totals_preserved =

        all(generated_groups)

    generation$compositional$status = if (

        all(generated_groups)

    ) {

        "generated"

    } else if (

        any(generated_groups)

    ) {

        "partially_generated"

    } else {

        "not_generated"

    }

    list(

        data = data,

        generation = generation

    )
}

#### 12. Public Multivariate Generation Integration ####


###### 12.1. Informative Dependence Variables ####

.anon_public_dependence_variables = function(
    original,
    synthetic
) {

    if (
        !is.data.frame(original) ||
        !is.data.frame(synthetic)
    ) {

        return(character(0))

    }

    variables = intersect(
        names(original),
        names(synthetic)
    )

    informative = vapply(

        variables,

        function(variable) {

            x = original[[variable]]

            y = synthetic[[variable]]

            x = x[!is.na(x)]

            y = y[!is.na(y)]

            if (is.numeric(x)) {

                x = x[is.finite(x)]

            }

            if (is.numeric(y)) {

                y = y[is.finite(y)]

            }

            length(unique(x)) > 1L &&
                length(unique(y)) > 1L
        },

        logical(1)

    )

    variables[informative]
}


###### 12.2. Multivariate Engine Diagnostics ####

.anon_public_multivariate_engine_diagnostics = function(
    engine_result,
    method
) {

    multivariate_requested = method %in% c(
        "copula",
        "conditional"
    )

    metadata = engine_result$generation

    if (!is.list(metadata)) {

        metadata = list()

    }

    components = engine_result$components

    if (!is.list(components)) {

        components = list()

    }

    copula = engine_result$copula

    if (!is.list(copula)) {

        copula = list()

    }

    nominal = components$nominal

    if (!is.list(nominal)) {

        nominal = list()

    }

    copula_fitted =

        isTRUE(metadata$copula_fitted) ||

        identical(
            copula$status,
            "fitted"
        )

    conditional_generated =

        isTRUE(metadata$conditional_nominal_performed) ||

        any(
            nominal$n_conditional > 0,
            na.rm = TRUE
        )

    dependence_modelled =

        copula_fitted ||

        conditional_generated ||

        isTRUE(metadata$dependence_modelled)

    conditional_fallback = NA_integer_

    if (is.numeric(nominal$n_fallback)) {

        conditional_fallback = sum(
            nominal$n_fallback,
            na.rm = TRUE
        )

    }

    status = engine_result$status

    if (is.null(status)) {

        status = "unavailable"

    }

    list(

        multivariate_requested =
            multivariate_requested,

        engine_status =
            status,

        copula_fitted =
            multivariate_requested && copula_fitted,

        conditional_nominal_performed =
            multivariate_requested && conditional_generated,

        dependence_modelled =
            multivariate_requested && dependence_modelled,

        conditional_fallback =
            conditional_fallback,

        fallback_information_available =
            !is.na(conditional_fallback),

        scope = "statistical_engine",

        local_only = TRUE,

        fitted_models_retained = FALSE

    )
}


###### 12.3. Public Dependence Preservation Assessment ####

.anon_assess_public_dependence = function(
    original,
    synthetic
) {

    variables = .anon_public_dependence_variables(

        original = original,

        synthetic = synthetic

    )

    requested = names(original)

    result = list(

        status = "not_applicable",

        performed = FALSE,

        requested = requested,

        assessed = variables,

        unavailable = setdiff(
            requested,
            variables
        ),

        n_variables = length(variables),

        n_possible_pairs = choose(
            length(variables),
            2
        ),

        n_comparisons = 0L,

        n_compared = 0L,

        comparison = NULL,

        summary = NULL,

        error_class = NULL,

        local_only = TRUE,

        original_records_retained = FALSE,

        fitted_models_retained = FALSE,

        preservation_guaranteed = FALSE

    )

    if (
        is.null(synthetic) ||
        !is.data.frame(synthetic)
    ) {

        result$status = "unavailable"

        return(result)

    }

    if (length(variables) < 2L) {

        return(result)

    }

    original_data = original[
        ,
        variables,
        drop = FALSE
    ]

    synthetic_data = synthetic[
        ,
        variables,
        drop = FALSE
    ]

    assessment = tryCatch(

        {

            univariate = .anon_assess_univariate_utility(

                original = original_data,

                synthetic = synthetic_data

            )

            .anon_assess_multivariate_utility(

                original = original_data,

                synthetic = synthetic_data,

                univariate = univariate

            )

        },

        error = function(e) {

            list(

                assessment_failed = TRUE,

                error_class = class(e)[1L]

            )

        }

    )

    if (isTRUE(assessment$assessment_failed)) {

        result$status = "failed"

        result$error_class =
            assessment$error_class

        return(result)

    }

    comparison = assessment$pairwise

    if (
        is.null(comparison) ||
        !is.data.frame(comparison) ||
        nrow(comparison) == 0L ||
        !"status" %in% names(comparison)
    ) {

        result$status = "unavailable"

        return(result)

    }

    compared = sum(
        comparison$status == "compared",
        na.rm = TRUE
    )

    result$comparison = comparison

    result$summary = assessment$summary

    result$n_comparisons = nrow(comparison)

    result$n_compared = compared

    result$performed = compared > 0L

    result$status = if (compared == 0L) {

        "unavailable"

    } else if (
        compared < nrow(comparison) ||
        length(result$unavailable) > 0L
    ) {

        "partially_assessed"

    } else {

        "assessed"

    }

    result
}


###### 12.4. Public Multivariate Generation Metadata ####

.anon_integrate_public_dependence = function(
    original,
    synthetic,
    generation,
    engine_result
) {

    method = generation$actual_method

    engine = .anon_public_multivariate_engine_diagnostics(

        engine_result = engine_result,

        method = method

    )

    assessment = .anon_assess_public_dependence(

        original = original,

        synthetic = synthetic

    )

    observations_generated =

        is.data.frame(synthetic) &&

        nrow(synthetic) > 0L

    generation$multivariate$performed =

        observations_generated &&

        engine$dependence_modelled

    generation$multivariate$status = if (
        !engine$multivariate_requested
    ) {

        "not_requested"

    } else if (identical(generation$status, "failed")) {

        "failed"

    } else if (!observations_generated) {

        "unavailable"

    } else if (!engine$dependence_modelled) {

        "not_established"

    } else {

        generation$status

    }

    generation$multivariate$copula_fitted =

        engine$copula_fitted

    generation$multivariate$observations_generated =

        engine$multivariate_requested &&

        observations_generated

    generation$multivariate$dependence_modelled =

        engine$dependence_modelled

    generation$multivariate$conditional_nominal_performed =

        engine$conditional_nominal_performed

    generation$multivariate$dependence_preservation_assessed =

        assessment$performed

    generation$dependence$performed =

        engine$dependence_modelled ||

        assessment$performed

    generation$dependence$status =

        assessment$status

    generation$dependence$model_fitted =

        engine$dependence_modelled

    generation$dependence$dependence_preserved = FALSE

    generation$diagnostics$multivariate_generation =

        engine

    generation$diagnostics$dependence_generation =

        assessment

    generation
}


#### 13. Public Generation Reproducibility ####


###### 13.1. Scoped Random Number Generation ####

.anon_with_public_generation_rng = function(
    seed,
    fun
) {

    if (is.null(seed)) {

        return(fun())

    }

    seed_exists = exists(

        ".Random.seed",

        envir = .GlobalEnv,

        inherits = FALSE

    )

    original_seed = if (seed_exists) {

        get(

            ".Random.seed",

            envir = .GlobalEnv,

            inherits = FALSE

        )

    } else {

        NULL

    }

    original_kind = RNGkind()

    on.exit(

        {

            if (
                !identical(
                    RNGkind(),
                    original_kind
                )
            ) {

                do.call(

                    RNGkind,

                    as.list(original_kind)

                )

            }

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

        },

        add = TRUE

    )

    scope_seed = .anon_public_distribution_seed(

        seed = seed,

        index = -1L

    )

    set.seed(scope_seed)

    fun()
}


###### 13.2. Reproducibility Metadata ####

.anon_public_reproducibility_metadata = function(
    seed,
    rng_kind
) {

    explicit = !is.null(seed)

    list(

        available = TRUE,

        seed_specified = explicit,

        requested_seed = seed,

        mode = if (explicit) {

            "explicit"

        } else {

            "ambient"

        },

        deterministic_seed = explicit,

        rng_kind = rng_kind,

        r_version = as.character(
            getRversion()
        ),

        caller_random_seed_restored = explicit,

        caller_rng_kind_restored = explicit,

        derived_seeds_available = TRUE,

        random_state_retained = FALSE,

        original_records_retained = FALSE,

        local_only = TRUE,

        reproducibility_scope =

            "same_inputs_seed_rng_configuration_and_software"

    )
}


###### 13.3. Reproducible Public Generation Execution ####

.anon_execute_public_generation = function(
    data,
    arguments,
    selection,
    types = NULL,
    compositions = list(),
    totals = 1
) {

    seed = arguments$seed

    rng_kind = RNGkind()

    result = .anon_with_public_generation_rng(

        seed = seed,

        fun = function() {

            .anon_validate_public_preservation(

                data = data,

                selection = selection,

                n = arguments$n,

                types = types

            )

            specifications = .anon_validate_public_transformations(

                data = data,

                selection = selection,

                n = arguments$n,

                types = types

            )

            missing_method = arguments$missing_method

            if (is.null(missing_method)) {

                missing_method = "independent"

            }

            missing_configuration =

                .anon_validate_public_missingness(

                    method = missing_method,

                    predictors = arguments$missing_predictors

                )

            .anon_validate_public_missingness_selection(

                configuration = missing_configuration,

                selection = selection

            )

            constraint_configuration =

                arguments$constraint_configuration

            if (is.null(constraint_configuration)) {

                constraint_configuration =

                    .anon_public_constraint_configuration(

                        data = data,

                        selection = selection,

                        constraints = arguments$constraints,

                        compositions = compositions,

                        totals = totals

                    )

            }

            core_arguments = arguments

            core_arguments["constraints"] = list(NULL)

            result = .anon_execute_public_generation_core(

                data = data,

                arguments = core_arguments,

                selection = selection,

                types = types,

                compositions = compositions,

                totals = totals

            )

            preservation = NULL

            transformation = NULL

            if (
                length(selection$transform) > 0L &&
                is.data.frame(result$data) &&
                nrow(result$data) > 0L
            ) {

                components = .anon_prepare_public_transformed_components(

                    original = data,

                    selection = selection,

                    specifications = specifications,

                    n = nrow(result$data),

                    seed = seed

                )

                preservation = components$preservation

                transformation = components$transformation

            }

            conditional_requested =

                length(selection$preserve) > 0L &&

                arguments$method %in% c(
                    "auto",
                    "conditional"
                )

            result$generation$diagnostics$preserved_conditioning =

                .anon_public_preserved_conditioning_metadata(

                    synthetic = names(result$data),

                    preserved = selection$preserve,

                    n = arguments$n,

                    status = if (conditional_requested) {

                        "unavailable"

                    } else {

                        "not_requested"

                    }

                )

            if (
                conditional_requested &&
                is.data.frame(result$data) &&
                nrow(result$data) > 0L
            ) {

                if (is.null(preservation)) {

                    preservation = .anon_prepare_public_preservation_alignment(

                        original = data,

                        variables = selection$preserve,

                        n = nrow(result$data),

                        seed = seed

                    )

                }

                result = .anon_apply_public_preserved_conditioning(

                    result = result,

                    original = data,

                    selection = selection,

                    preservation = preservation,

                    types = types,

                    compositions = compositions,

                    seed = seed

                )

            }

            if (
                length(selection$preserve) > 0L &&
                is.null(preservation) &&
                is.data.frame(result$data) &&
                nrow(result$data) > 0L
            ) {

                preservation = .anon_prepare_public_preservation_alignment(

                    original = data,

                    variables = selection$preserve,

                    n = nrow(result$data),

                    seed = seed

                )

            }

            result = .anon_integrate_public_constraints(

                result = result,

                original = data,

                arguments = arguments,

                selection = selection,

                configuration = constraint_configuration,

                preservation = preservation,

                transformation = transformation,

                types = types,

                compositions = compositions,

                totals = totals

            )

            result = .anon_integrate_public_missingness(

                result = result,

                original = data,

                selection = selection,

                configuration = missing_configuration,

                compositions = compositions

            )

            result = .anon_reassess_public_constraints(

                result = result,

                selection = selection,

                configuration = constraint_configuration,

                preservation = preservation,

                transformation = transformation

            )

            result$generation =

                .anon_reconcile_public_generation_metadata(

                    generation = result$generation,

                    data = result$data,

                    requested = selection$anonymise,

                    n = arguments$n,

                    structure = arguments$structure,

                    compositions = compositions

                )

            result = .anon_update_public_constraint_generation(

                result

            )

            result = .anon_integrate_public_selection(

                result = result,

                original = data,

                selection = selection,

                n = arguments$n,

                seed = seed,

                preservation = preservation,

                transformation = transformation

            )

            .anon_integrate_public_final_structure(

                result = result,

                original = data,

                selection = selection,

                n = arguments$n,

                types = types,

                compositions = compositions,

                totals = totals,

                preservation = preservation,

                transformation = transformation

            )

        }

    )

    result$generation$diagnostics$reproducibility =

        .anon_public_reproducibility_metadata(

            seed = seed,

            rng_kind = rng_kind

        )

    result
}


#### 14. Public Synthetic Dataset Assembly ####


###### 14.1. Generated Column Preparation ####

.anon_prepare_public_column = function(
    values,
    reference,
    n,
    allow_double = FALSE
) {

    reject = function(reason) {

        list(

            values = NULL,

            valid = FALSE,

            reason = reason

        )

    }

    if (
        is.null(values) ||
        length(values) != n ||
        !is.null(dim(values))
    ) {

        return(
            reject("invalid_column_structure")
        )

    }

    if (
        !is.atomic(values) &&
        !inherits(values, "POSIXlt")
    ) {

        return(
            reject("unsupported_column_structure")
        )

    }

    if (is.factor(reference)) {

        if (
            !is.factor(values) &&
            !is.character(values)
        ) {

            return(
                reject("invalid_categorical_class")
            )

        }

        labels = as.character(values)

        codes = match(

            labels,

            levels(reference)

        )

        if (any(!is.na(values) & is.na(codes))) {

            return(
                reject("unexpected_categorical_levels")
            )

        }

        codes[is.na(values)] = NA_integer_

        prepared = structure(

            as.integer(codes),

            levels = levels(reference),

            class = if (is.ordered(reference)) {

                c("ordered", "factor")

            } else {

                "factor"

            }

        )

    } else if (inherits(reference, "Date")) {

        if (!inherits(values, "Date")) {

            return(
                reject("invalid_date_class")
            )

        }

        prepared = structure(

            as.numeric(values),

            class = "Date"

        )

    } else if (inherits(reference, "POSIXt")) {

        if (!inherits(values, "POSIXt")) {

            return(
                reject("invalid_datetime_class")
            )

        }

        prepared = structure(

            as.numeric(
                as.POSIXct(values)
            ),

            class = c("POSIXct", "POSIXt")

        )

        timezone = attr(reference, "tzone")

        if (length(timezone) > 0L) {

            attr(prepared, "tzone") = timezone[1L]

        }

    } else if (inherits(reference, "difftime")) {

        if (!inherits(values, "difftime")) {

            return(
                reject("invalid_duration_class")
            )

        }

        units = attr(reference, "units")

        prepared = structure(

            as.numeric(
                values,
                units = units
            ),

            units = units,

            class = "difftime"

        )

    } else if (is.logical(reference)) {

        if (is.logical(values)) {

            prepared = as.logical(values)

        } else if (
            is.numeric(values) &&
            all(
                is.na(values) |
                    values %in% c(0, 1)
            )
        ) {

            prepared = as.logical(values)

        } else {

            return(
                reject("invalid_logical_values")
            )

        }

    } else if (is.character(reference)) {

        if (
            !is.character(values) &&
            !is.factor(values)
        ) {

            return(
                reject("invalid_character_class")
            )

        }

        prepared = as.character(values)

        if (
            any(

                !is.na(prepared) &

                    !prepared %in% reference

            )
        ) {

            return(
                reject("unexpected_categorical_values")
            )

        }

    } else if (is.numeric(reference)) {

        if (
            !is.numeric(values) ||
            !typeof(values) %in% c(
                "integer",
                "double"
            )
        ) {

            return(
                reject("invalid_numerical_class")
            )

        }

        prepared = as.double(values)

        if (
            any(
                !is.na(prepared) &
                    !is.finite(prepared)
            )
        ) {

            return(
                reject("non_finite_numerical_values")
            )

        }

        if (is.integer(reference)) {

            lossless = all(

                is.na(prepared) |

                    (

                        abs(prepared) <=
                            .Machine$integer.max &

                        prepared == trunc(prepared)

                    )

            )

            if (lossless && !allow_double) {

                prepared = as.integer(prepared)

            } else if (!lossless && !allow_double) {

                return(
                    reject("invalid_integer_conversion")
                )

            }

        }

    } else {

        return(
            reject("unsupported_reference_class")
        )

    }

    names(prepared) = NULL

    list(

        values = prepared,

        valid = TRUE,

        reason = "prepared"

    )
}


###### 14.2. Dataset Assembly Diagnostics ####

.anon_public_assembly_diagnostics = function(
    requested,
    n
) {

    list(

        status = "unavailable",

        performed = FALSE,

        valid = FALSE,

        complete = FALSE,

        requested = requested,

        generated = character(0),

        omitted = requested,

        invalid = character(0),

        n_requested = as.integer(n),

        n_generated = 0L,

        p_requested = length(requested),

        p_generated = 0L,

        column_order_preserved = FALSE,

        row_names_reset = FALSE,

        record_attributes_removed = FALSE,

        output_discarded = FALSE,

        integrity = NULL,

        columns = NULL,

        original_records_retained = FALSE,

        fitted_models_retained = FALSE,

        row_matching_information_retained = FALSE,

        local_only = TRUE

    )
}


###### 14.3. Synthetic Dataset Assembly ####

.anon_assemble_public_output = function(
    data,
    original,
    requested,
    n,
    type_plan = NULL,
    compositions = list()
) {

    diagnostics = .anon_public_assembly_diagnostics(

        requested = requested,

        n = n

    )

    if (is.null(data)) {

        return(

            list(

                data = NULL,

                diagnostics = diagnostics

            )

        )

    }

    integrity = .anon_assess_generation_integrity(

        data = data,

        requested = requested,

        n = n

    )

    diagnostics$integrity = integrity

    if (!isTRUE(integrity$valid)) {

        diagnostics$status = "failed"

        diagnostics$output_discarded = TRUE

        return(

            list(

                data = NULL,

                diagnostics = diagnostics

            )

        )

    }

    variables = requested[
        requested %in% names(data)
    ]

    composition_variables = unlist(

        compositions,

        use.names = FALSE

    )

    columns = setNames(

        vector("list", length(variables)),

        variables

    )

    information = data.frame(

        variable = variables,

        source_class = rep(
            NA_character_,
            length(variables)
        ),

        generated_class = rep(
            NA_character_,
            length(variables)
        ),

        prepared_class = rep(
            NA_character_,
            length(variables)
        ),

        status = rep(
            "not_prepared",
            length(variables)
        ),

        reason = rep(
            NA_character_,
            length(variables)
        ),

        stringsAsFactors = FALSE

    )

    for (i in seq_along(variables)) {

        variable = variables[i]

        values = data[[variable]]

        information$generated_class[i] = paste(

            class(values),

            collapse = "/"

        )

        if (!variable %in% names(original)) {

            information$status[i] = "invalid"

            information$reason[i] =
                "reference_unavailable"

            next

        }

        reference = original[[variable]]

        information$source_class[i] = paste(

            class(reference),

            collapse = "/"

        )

        type = NULL

        if (
            !is.null(type_plan) &&
            is.data.frame(type_plan$variables)
        ) {

            type = type_plan$variables$type[

                type_plan$variables$variable ==
                    variable

            ]

        }

        allow_double =

            variable %in% composition_variables ||

            isTRUE(
                type %in% c(
                    "continuous",
                    "proportion"
                )
            )

        prepared = .anon_prepare_public_column(

            values = values,

            reference = reference,

            n = n,

            allow_double = allow_double

        )

        information$reason[i] = prepared$reason

        if (!prepared$valid) {

            information$status[i] = "invalid"

            next

        }

        columns[[variable]] = prepared$values

        information$status[i] = "prepared"

        information$prepared_class[i] = paste(

            class(prepared$values),

            collapse = "/"

        )

    }

    diagnostics$columns = information

    diagnostics$invalid = information$variable[
        information$status == "invalid"
    ]

    if (length(diagnostics$invalid) > 0L) {

        diagnostics$status = "failed"

        diagnostics$output_discarded = TRUE

        return(

            list(

                data = NULL,

                diagnostics = diagnostics

            )

        )

    }

    synthetic = structure(

        columns,

        class = "data.frame",

        row.names = c(
            NA_integer_,
            -as.integer(n)
        )

    )

    diagnostics$performed = TRUE

    diagnostics$valid = TRUE

    diagnostics$generated = names(synthetic)

    diagnostics$omitted = setdiff(

        requested,

        names(synthetic)

    )

    diagnostics$n_generated = as.integer(
        nrow(synthetic)
    )

    diagnostics$p_generated = ncol(synthetic)

    diagnostics$complete =

        length(diagnostics$omitted) == 0L

    diagnostics$column_order_preserved = TRUE

    diagnostics$row_names_reset = TRUE

    diagnostics$record_attributes_removed = TRUE

    diagnostics$status = if (diagnostics$complete) {

        "assembled"

    } else {

        "partially_assembled"

    }

    list(

        data = synthetic,

        diagnostics = diagnostics

    )
}


#### 15. Public Generation Metadata Integration ####


###### 15.1. Metadata Variable Alignment ####

.anon_public_metadata_values = function(
    table,
    variables,
    field,
    default = NA_character_
) {

    result = rep(
        default,
        length(variables)
    )

    if (
        !is.data.frame(table) ||
        !"variable" %in% names(table) ||
        !field %in% names(table)
    ) {

        return(result)

    }

    values = table[[field]]

    if (
        !is.atomic(values) ||
        !is.null(dim(values))
    ) {

        return(result)

    }

    indices = match(

        variables,

        table$variable

    )

    available = !is.na(indices)

    if (is.logical(default)) {

        if (!is.logical(values)) {

            return(result)

        }

        result[available] = values[
            indices[available]
        ]

    } else {

        result[available] = as.character(

            values[
                indices[available]
            ]

        )

    }

    result
}


###### 15.2. Generated Variable Metadata ####

.anon_public_variable_metadata = function(
    generation,
    requested,
    returned
) {

    diagnostics = generation$diagnostics

    types = diagnostics$type_integration$variables

    distributions = diagnostics$
        distribution_selection$variables

    categorical = diagnostics$
        categorical_generation$variables

    type = .anon_public_metadata_values(

        table = types,

        variables = requested,

        field = "type"

    )

    eligible = .anon_public_metadata_values(

        table = types,

        variables = requested,

        field = "eligible",

        default = NA

    )

    requested_model = .anon_public_metadata_values(

        table = distributions,

        variables = requested,

        field = "requested_model"

    )

    reference_model = .anon_public_metadata_values(

        table = distributions,

        variables = requested,

        field = "selected_model"

    )

    reported_model = .anon_public_metadata_values(

        table = distributions,

        variables = requested,

        field = "actual_model"

    )

    categorical_model = .anon_public_metadata_values(

        table = categorical,

        variables = requested,

        field = "actual_model"

    )

    use_categorical =

        is.na(reported_model) &

        !is.na(categorical_model)

    reported_model[use_categorical] =

        categorical_model[use_categorical]

    model_known =

        !is.na(reported_model) &

        nzchar(reported_model) &

        !reported_model %in% c(

            "auto",

            "automatic",

            "unknown",

            "unavailable",

            "not_available",

            "not_reported",

            "not_generated",

            "none"

        )

    generated = requested %in% returned

    actual_model = reported_model

    actual_model[
        !generated | !model_known
    ] = NA_character_

    fitted = .anon_public_metadata_values(

        table = distributions,

        variables = requested,

        field = "fitted",

        default = NA

    )

    posterior = .anon_public_metadata_values(

        table = categorical,

        variables = requested,

        field = "posterior_estimated",

        default = NA

    )

    fallback = .anon_public_metadata_values(

        table = distributions,

        variables = requested,

        field = "fallback"

    )

    distribution_status = .anon_public_metadata_values(

        table = distributions,

        variables = requested,

        field = "status"

    )

    status = rep(

        "not_returned",

        length(requested)

    )

    status[
        !is.na(eligible) & !eligible
    ] = "ineligible"

    status[generated] = "returned"

    data.frame(

        variable = requested,

        type = type,

        eligible = eligible,

        returned = generated,

        status = status,

        requested_model = requested_model,

        reference_model = reference_model,

        reported_model = reported_model,

        actual_model = actual_model,

        actual_model_known =

            generated & model_known,

        fitting_reported = fitted,

        posterior_estimated = posterior,

        fallback_report = fallback,

        distribution_status = distribution_status,

        stringsAsFactors = FALSE

    )
}


###### 15.3. Component Return Status ####

.anon_public_component_status = function(
    requested,
    returned,
    generation_status
) {

    if (length(requested) == 0L) {

        return("not_requested")

    }

    if (identical(generation_status, "failed")) {

        return("failed")

    }

    generated = intersect(

        requested,

        returned

    )

    if (length(generated) == 0L) {

        return("not_generated")

    }

    if (length(generated) < length(requested)) {

        return("partially_generated")

    }

    "generated"
}


###### 15.4. Final Return Indicators ####

.anon_public_return_indicators = function(
    table,
    returned,
    key = "variable"
) {

    if (
        !is.data.frame(table) ||
        !key %in% names(table)
    ) {

        return(table)

    }

    table$returned = table[[key]] %in% returned

    table$return_status = ifelse(

        table$returned,

        "returned",

        "not_returned"

    )

    table
}


###### 15.5. Returned Composition Groups ####

.anon_public_returned_compositions = function(
    compositions,
    diagnostics,
    returned
) {

    if (length(compositions) == 0L) {

        return(character(0))

    }

    summary = diagnostics$summary

    if (
        !is.data.frame(summary) ||
        !all(
            c("group", "generated") %in%
                names(summary)
        )
    ) {

        return(character(0))

    }

    groups = names(compositions)

    generated = vapply(

        groups,

        function(group) {

            index = match(

                group,

                summary$group

            )

            if (is.na(index)) {

                return(FALSE)

            }

            isTRUE(summary$generated[index]) &&

                all(
                    compositions[[group]] %in%
                        returned
                )

        },

        logical(1)

    )

    groups[generated]
}


###### 15.6. Generation Completion Metadata ####

.anon_public_completion_metadata = function(
    generation,
    data,
    requested,
    n,
    structure,
    compositions = list()
) {

    returned = if (is.data.frame(data)) {

        names(data)

    } else {

        character(0)

    }

    n_returned = if (is.data.frame(data)) {

        nrow(data)

    } else {

        0L

    }

    output_returned =

        n_returned > 0L &&

        length(returned) > 0L

    complete =

        identical(generation$status, "generated") &&

        output_returned &&

        n_returned == n &&

        identical(returned, requested)

    execution = generation$diagnostics$execution

    variables = .anon_public_variable_metadata(

        generation = generation,

        requested = requested,

        returned = returned

    )

    composition_groups =

        .anon_public_returned_compositions(

            compositions = compositions,

            diagnostics = generation$diagnostics$
                composition_generation,

            returned = returned

        )

    dependence_components = character(0)

    if (output_returned) {

        if (
            identical(
                execution$executed_method,
                "independent"
            ) &&
            length(
                setdiff(

                    returned,

                    unlist(
                        compositions,
                        use.names = FALSE
                    )

                )
            ) > 0L
        ) {

            dependence_components = c(

                dependence_components,

                "independent_marginals"

            )

        }

        if (isTRUE(generation$multivariate$copula_fitted)) {

            dependence_components = c(

                dependence_components,

                "gaussian_copula"

            )

        }

        if (
            isTRUE(
                generation$multivariate$
                    conditional_nominal_performed
            )
        ) {

            dependence_components = c(

                dependence_components,

                "conditional_categorical"

            )

        }

        if (length(composition_groups) > 0L) {

            dependence_components = c(

                dependence_components,

                "compositional"

            )

        }

    }

    omitted = setdiff(

        requested,

        returned

    )

    list(

        status = generation$status,

        performed = output_returned,

        complete = complete,

        output_returned = output_returned,

        requested_method = generation$requested_method,

        attempted_method = execution$attempted_method,

        executed_method = execution$executed_method,

        requested_structure = structure,

        returned_structure = if (output_returned) {

            "flat_data_frame"

        } else {

            NULL

        },

        n_requested = as.integer(n),

        n_returned = as.integer(n_returned),

        p_requested = length(requested),

        p_returned = length(returned),

        requested = requested,

        returned = returned,

        omitted = omitted,

        variable_coverage = if (
            length(requested) > 0L
        ) {

            length(
                intersect(requested, returned)
            ) / length(requested)

        } else {

            NA_real_

        },

        sample_size_satisfied =

            output_returned &&

            n_returned == n,

        column_order_satisfied =

            output_returned &&

            identical(

                returned,

                requested[
                    requested %in% returned
                ]

            ),

        variables = variables,

        dependence_components = dependence_components,

        requested_compositions = names(compositions),

        returned_compositions = composition_groups,

        actual_models_known = sum(
            variables$actual_model_known
        ),

        actual_models_unknown = sum(

            variables$returned &

                !variables$actual_model_known

        ),

        conditional_fallback = generation$diagnostics$
            multivariate_generation$conditional_fallback,

        dependence_preservation_assessed = 
            
            isTRUE(generation$dependence$performed) &&

            isTRUE(generation$diagnostics$dependence_generation$performed

        ),

        dependence_preservation_guaranteed = FALSE,

        original_records_retained = FALSE,

        fitted_models_retained = FALSE,

        local_only = TRUE

    )
}


###### 15.7. Final Generation Metadata Reconciliation ####

.anon_reconcile_public_generation_metadata = function(
    generation,
    data,
    requested,
    n,
    structure,
    compositions = list()
) {

    completion = .anon_public_completion_metadata(

        generation = generation,

        data = data,

        requested = requested,

        n = n,

        structure = structure,

        compositions = compositions

    )

    returned = completion$returned

    variables = completion$variables

    generation$performed = completion$performed

    generation$complete = completion$complete

    generation$n_requested = completion$n_requested

    generation$n_generated = completion$n_returned

    generation$p_requested = completion$p_requested

    generation$p_generated = completion$p_returned

    generation$diagnostics$requested = requested

    generation$diagnostics$generated = returned

    generation$diagnostics$omitted = completion$omitted

    generation$diagnostics$summary =

        .anon_public_return_indicators(

            table = generation$diagnostics$summary,

            returned = returned

        )

    if (
        !is.null(
            generation$diagnostics$distribution_selection
        )
    ) {

        generation$diagnostics$
            distribution_selection$variables =

            .anon_public_return_indicators(

                table = generation$diagnostics$
                    distribution_selection$variables,

                returned = returned

            )

    }

    if (
        !is.null(
            generation$diagnostics$categorical_generation
        )
    ) {

        generation$diagnostics$
            categorical_generation$variables =

            .anon_public_return_indicators(

                table = generation$diagnostics$
                    categorical_generation$variables,

                returned = returned

            )

    }

    if (
        !is.null(
            generation$diagnostics$composition_generation
        )
    ) {

        generation$diagnostics$
            composition_generation$summary =

            .anon_public_return_indicators(

                table = generation$diagnostics$
                    composition_generation$summary,

                returned = completion$returned_compositions,

                key = "group"

            )

    }

    categorical_variables = variables$variable[

        variables$type %in% c(

            "binary",

            "logical",

            "nominal",

            "ordinal"

        )

    ]

    categorical_returned = intersect(

        categorical_variables,

        returned

    )

    generation$categorical$performed =

        length(categorical_returned) > 0L

    generation$categorical$observations_generated =

        generation$categorical$performed

    generation$categorical$posterior_estimated = any(

        variables$returned &

            variables$posterior_estimated,

        na.rm = TRUE

    )

    generation$categorical$status =

        .anon_public_component_status(

            requested = categorical_variables,

            returned = categorical_returned,

            generation_status = generation$status

        )

    generation$compositional$groups_specified =

        length(compositions) > 0L

    generation$compositional$performed =

        length(completion$returned_compositions) > 0L

    generation$compositional$observations_generated =

        generation$compositional$performed

    generation$compositional$composition_totals_preserved =

        length(compositions) > 0L &&

        length(completion$returned_compositions) ==
            length(compositions)

    generation$compositional$status =

        .anon_public_component_status(

            requested = names(compositions),

            returned = completion$returned_compositions,

            generation_status = generation$status

        )

    generation$model_fitting$actual_models_known =

        completion$actual_models_known

    generation$model_fitting$actual_models_unknown =

        completion$actual_models_unknown

    generation$model_fitting$reference_models_available =

        any(
            !is.na(variables$reference_model)
        )

    fitting_reported = any(

        variables$fitting_reported,

        na.rm = TRUE

    )

    generation$model_fitting$performed =

        isTRUE(generation$model_fitting$performed) ||

        fitting_reported

    generation$model_fitting$distributions_fitted =

        isTRUE(
            generation$model_fitting$distributions_fitted
        ) ||

        fitting_reported

    generation$model_fitting$models_selected =

        isTRUE(generation$model_fitting$models_selected) ||

        generation$model_fitting$
            reference_models_available ||

        completion$actual_models_known > 0L

    if (generation$model_fitting$performed) {

        generation$model_fitting$status = "performed"

    }

    independent_variables = setdiff(

        returned,

        unlist(

            compositions,

            use.names = FALSE

        )

    )

    independent_generated =

        identical(
            completion$executed_method,
            "independent"
        ) &&

        length(independent_variables) > 0L

    generation$univariate$performed =

        independent_generated

    generation$univariate$observations_generated =

        independent_generated

    if (
        identical(
            generation$requested_method,
            "independent"
        )
    ) {

        generation$univariate$status = if (
            independent_generated
        ) {

            generation$status

        } else if (
            identical(generation$status, "failed")
        ) {

            "failed"

        } else {

            "not_generated"

        }

    }

    generation$multivariate$dependency_components =

        completion$dependence_components

    generation$multivariate$
        dependence_preservation_assessed =

        completion$dependence_preservation_assessed

    if (!completion$output_returned) {

        generation$multivariate$performed = FALSE

        generation$multivariate$
            observations_generated = FALSE

        generation$univariate$
            observations_generated = FALSE

    }

    generation["models"] = list(NULL)

    generation$diagnostics$original_records_retained = FALSE

    generation$diagnostics$fitted_models_retained = FALSE

    generation$diagnostics$completion = completion

    generation
}


#### 16. Public Selective Generation Integration ####


###### 16.1. Preserved Variable Execution Validation ####

.anon_validate_public_preservation = function(
    data,
    selection,
    n,
    types = NULL
) {

    preserved = selection$preserve

    if (length(preserved) == 0L) {

        return(invisible(TRUE))

    }

    if (length(selection$implicit_preserve) > 0L) {

        .anon_error(

            message = paste(

                "Original values must be explicitly",

                "authorised for preservation."

            ),

            code = "ANON-G013"

        )

    }

    if (n > nrow(data)) {

        .anon_error(

            message = paste(

                "The requested sample size exceeds the",

                "available original observations for",

                "preserved variable integration."

            ),

            code = "ANON-G013"

        )

    }

    plan = .anon_create_public_type_plan(

        data = data[
            ,
            preserved,
            drop = FALSE
        ],

        types = types

    )

    information = plan$variables

    protected = information$variable[

        information$type %in% "identifier" |

            information$potential_identifier %in% TRUE

    ]

    if (length(protected) > 0L) {

        .anon_error(

            message = paste(

                "Identifier preservation is not supported:",

                paste(
                    protected,
                    collapse = ", "
                )

            ),

            code = "ANON-G013"

        )

    }

    invisible(TRUE)
}


###### 16.2. Preserved Variable Preparation ####

.anon_prepare_public_preserved_data = function(
    original,
    variables,
    n,
    seed = NULL
) {

    result =

        .anon_prepare_public_preservation_alignment(

            original = original,

            variables = variables,

            n = n,

            seed = seed

        )

    result$data
}


###### 16.3. Public Selection Metadata ####

.anon_public_selection_metadata = function(
    selection,
    synthetic,
    preserved,
    returned,
    n_requested,
    n_returned,
    status,
    transformed = character(0),
    replaced = character(0)
) {

    variables = selection$selection

    variables$returned =

        variables$variable %in% returned

    variables$actual_action = rep(

        "not_returned",

        nrow(variables)

    )

    variables$actual_action[

        variables$variable %in% selection$exclude

    ] = "excluded"

    variables$actual_action[

        variables$variable %in% synthetic

    ] = "synthetic"

    variables$actual_action[

        variables$variable %in% preserved

    ] = "preserved"

    variables$actual_action[

        variables$variable %in% transformed

    ] = "transformed"

    variables$actual_action[

        variables$variable %in% replaced

    ] = "replaced"

    derived = setdiff(

        transformed,

        replaced

    )

    excluded_protection_satisfied =

        !any(selection$exclude %in% returned)

    original_values_retained =

        length(preserved) > 0L

    original_derived_values_retained =

        length(derived) > 0L

    original_information_retained =

        original_values_retained ||

        original_derived_values_retained

    complete =

        identical(status, "generated") &&

        n_returned == n_requested &&

        identical(returned, selection$output) &&

        excluded_protection_satisfied

    list(

        status = status,

        complete = complete,

        requested_synthetic = selection$anonymise,

        requested_preserved = selection$preserve,

        requested_excluded = selection$exclude,

        requested_transformed = selection$transform,

        implicit_preservation = selection$implicit_preserve,

        requested_output = selection$output,

        synthetic = synthetic,

        preserved = preserved,

        excluded = selection$exclude,

        transformed = transformed,

        replaced = replaced,

        original_derived_transformed = derived,

        returned = returned,

        omitted = setdiff(
            selection$output,
            returned
        ),

        n_requested = as.integer(n_requested),

        n_returned = as.integer(n_returned),

        p_requested = length(selection$output),

        p_returned = length(returned),

        p_synthetic = length(synthetic),

        p_preserved = length(preserved),

        p_transformed = length(transformed),

        p_replaced = length(replaced),

        p_original_derived = length(derived),

        variable_coverage = if (
            length(selection$output) > 0L
        ) {

            length(

                intersect(selection$output, returned)

            ) / length(selection$output)

        } else {

            NA_real_

        },

        fully_synthetic_output =

            length(synthetic) > 0L &&

            !original_information_retained &&

            length(replaced) == 0L,

        partially_synthetic_output =

            length(synthetic) > 0L &&

            (
                original_information_retained ||

                length(replaced) > 0L
            ),

        synthetic_with_replacements =

            length(synthetic) > 0L &&

            length(replaced) > 0L,

        original_values_retained =

            original_values_retained,

        original_derived_values_retained =

            original_derived_values_retained,

        original_information_retained =

            original_information_retained,

        preservation_explicit =

            length(preserved) > 0L &&

            length(selection$implicit_preserve) == 0L,

        excluded_protection_satisfied =

            excluded_protection_satisfied,

        preserved_relationships_aligned =

            length(preserved) > 0L,

        cross_component_dependence_modelled = FALSE,

        row_matching_information_retained = FALSE,

        disclosure_assessment_required =

            original_information_retained ||

            length(replaced) > 0L,

        preservation_disclosure_assessment_required =

            original_values_retained,

        transformation_disclosure_assessment_required =

            length(transformed) > 0L,

        replacement_disclosure_assessment_required =

            length(replaced) > 0L,

        transformation_privacy_verified = FALSE,

        replacement_privacy_verified = FALSE,

        fitted_models_retained = FALSE,

        local_only = TRUE,

        variables = variables

    )
}


###### 16.4. Public Selection Integration ####

.anon_integrate_public_selection = function(
    result,
    original,
    selection,
    n,
    seed = NULL,
    preservation = NULL,
    transformation = NULL
) {

    synthetic = if (is.data.frame(result$data)) {

        names(result$data)

    } else {

        character(0)

    }

    preserved = character(0)

    transformed = character(0)

    output = result$data

    alignment = .anon_public_preservation_alignment_metadata(

        variables = selection$preserve,

        n_original = nrow(original),

        n_requested = n,

        status = if (length(selection$preserve) > 0L) {

            "unavailable"

        } else {

            "not_requested"

        }

    )

    transformation_diagnostics =

        .anon_public_transformation_metadata(

            variables = selection$transform,

            n_original = nrow(original),

            n_requested = n,

            status = if (length(selection$transform) > 0L) {

                "unavailable"

            } else {

                "not_requested"

            },

            specifications = selection$transforms

        )

    if (
        is.data.frame(result$data) &&
        nrow(result$data) > 0L
    ) {

        columns = as.list(result$data)

        if (length(selection$preserve) > 0L) {

            if (is.null(preservation)) {

                preservation = .anon_prepare_public_preservation_alignment(

                    original = original,

                    variables = selection$preserve,

                    n = nrow(result$data),

                    seed = seed

                )

            }

            preserved_data = preservation$data

            alignment = preservation$diagnostics

            preserved = names(preserved_data)

            if (
                !isTRUE(alignment$alignment_verified) ||
                !identical(preserved, selection$preserve) ||
                alignment$n_sampled != nrow(result$data)
            ) {

                .anon_error(

                    message = "Invalid preserved component alignment.",

                    code = "ANON-G014"

                )

            }

            columns = c(

                columns,

                preserved_data

            )

        }

        if (!is.null(transformation)) {

            transformed_data = transformation$data

            transformation_diagnostics =

                transformation$diagnostics

            transformed = names(transformed_data)

            if (
                !identical(transformed, selection$transform) ||
                !isTRUE(transformation_diagnostics$complete) ||
                any(lengths(transformed_data) != nrow(result$data)) ||
                (
                    length(preserved) > 0L &&
                    length(
                        transformation_diagnostics$
                            original_derived_transformed
                    ) > 0L &&
                    !isTRUE(
                        transformation_diagnostics$
                            shared_preserved_alignment
                    )
                )
            ) {

                .anon_error(

                    message = "Invalid transformed component alignment.",

                    code = "ANON-G014"

                )

            }

            columns = c(

                columns,

                transformed_data

            )

        }

        unexpected = setdiff(

            names(columns),

            selection$output

        )

        if (
            length(unexpected) > 0L ||
            anyDuplicated(names(columns)) > 0L
        ) {

            .anon_error(

                message = "Unexpected or duplicated variables in the integrated dataset.",

                code = "ANON-G014"

            )

        }

        ordered = selection$output[

            selection$output %in% names(columns)

        ]

        columns = columns[ordered]

        output = structure(

            columns,

            class = "data.frame",

            row.names = c(

                NA_integer_,

                -as.integer(nrow(result$data))

            )

        )

        integrity = .anon_assess_generation_integrity(

            data = output,

            requested = selection$output,

            n = n

        )

        if (!isTRUE(integrity$valid)) {

            .anon_error(

                message = "Invalid integrated dataset structure.",

                code = "ANON-G014"

            )

        }

    }

    returned = if (is.data.frame(output)) {

        names(output)

    } else {

        character(0)

    }

    n_returned = if (is.data.frame(output)) {

        nrow(output)

    } else {

        0L

    }

    diagnostics = .anon_public_selection_metadata(

        selection = selection,

        synthetic = synthetic,

        preserved = preserved,

        returned = returned,

        n_requested = n,

        n_returned = n_returned,

        status = result$generation$status,

        transformed = transformed,

        replaced = transformation_diagnostics$replaced

    )

    conditioning =

        result$generation$diagnostics$preserved_conditioning

    diagnostics$cross_component_dependence_modelled =

        isTRUE(conditioning$performed) &&

        isTRUE(alignment$alignment_verified)

    diagnostics$cross_component_dependence_status =

        conditioning$status

    diagnostics$preserved_relationships_aligned =

        alignment$alignment_verified

    diagnostics$preserved_values_verified =

        alignment$values_verified

    diagnostics$preserved_missingness_verified =

        alignment$missingness_verified

    diagnostics$preserved_row_linkage_possible =

        alignment$linkage_possible

    diagnostics$preservation_sampling_method =

        alignment$sampling_method

    diagnostics$transformed_relationships_aligned =

        transformation_diagnostics$shared_preserved_alignment

    diagnostics$transformation_classes_preserved =

        transformation_diagnostics$classes_preserved

    diagnostics$transformation_missingness_preserved =

        transformation_diagnostics$missingness_preserved

    if (
        diagnostics$cross_component_dependence_modelled &&
        is.data.frame(output)
    ) {

        assessment_variables = returned[

            returned %in% c(synthetic, preserved)

        ]

        conditioning$dependence_assessment =

            .anon_assess_public_dependence(

                original = original[

                    ,

                    assessment_variables,

                    drop = FALSE

                ],

                synthetic = output[

                    ,

                    assessment_variables,

                    drop = FALSE

                ]

            )

        conditioning$dependence_assessment$scope =

            if (length(transformed) > 0L) {

                "returned_synthetic_and_preserved_components"

            } else {

                "returned_partially_synthetic_dataset"

            }

    }

    result["data"] = list(output)

    result$generation$p_returned =

        diagnostics$p_returned

    result$generation$p_synthetic =

        diagnostics$p_synthetic

    result$generation$p_preserved =

        diagnostics$p_preserved

    result$generation$p_transformed =

        diagnostics$p_transformed

    result$generation$p_replaced =

        diagnostics$p_replaced

    result$generation$p_original_derived =

        diagnostics$p_original_derived

    result$generation$diagnostics$original_records_retained =

        diagnostics$original_values_retained

    result$generation$diagnostics$original_derived_values_retained =

        diagnostics$original_derived_values_retained

    result$generation$diagnostics$original_information_retained =

        diagnostics$original_information_retained

    result$generation$diagnostics$completion$scope =

        "synthetic_component"

    result$generation$diagnostics$execution$scope =

        "synthetic_component"

    result$generation$diagnostics$dataset_assembly$scope =

        "synthetic_component"

    result$generation$diagnostics$selection_integration =

        diagnostics

    result$generation$diagnostics$preserved_alignment =

        alignment

    result$generation$diagnostics$preserved_conditioning =

        conditioning

    result$generation$diagnostics$transformation =

        transformation_diagnostics

    result$generation$diagnostics$identifier_text_protection =

        list(

            performed =

                transformation_diagnostics$replacement_performed,

            complete =

                transformation_diagnostics$replacement_complete,

            requested =

                transformation_diagnostics$replacement_requested,

            replaced =

                transformation_diagnostics$replaced,

            synthetic_identifiers =

                transformation_diagnostics$synthetic_identifiers,

            text_placeholders =

                transformation_diagnostics$text_placeholders,

            collision_checked =

                transformation_diagnostics$replacement_collision_checked,

            original_values_reproduced =

                transformation_diagnostics$
                    original_replacement_values_reproduced,

            identifiers_unique =

                transformation_diagnostics$synthetic_identifiers_unique,

            uses_original_rows = FALSE,

            privacy_verified = FALSE,

            local_only = TRUE

        )

    result
}

#### 17. Public Preserved Variable Alignment ####


###### 17.1. Original Row Index Validation ####

.anon_public_alignment_indices_valid = function(
    indices,
    n_original,
    n
) {

    if (
        !is.numeric(indices) ||
        length(indices) != n ||
        anyNA(indices) ||
        any(!is.finite(indices))
    ) {

        return(FALSE)

    }

    if (
        any(indices != trunc(indices)) ||
        any(indices < 1L) ||
        any(indices > n_original) ||
        anyDuplicated(indices) > 0L
    ) {

        return(FALSE)

    }

    TRUE
}


###### 17.2. Preserved Observation Sampling ####

.anon_public_preservation_sample = function(
    n_original,
    n,
    seed = NULL
) {

    if (
        !is.numeric(n_original) ||
        length(n_original) != 1L ||
        !is.finite(n_original) ||
        n_original < 1L ||
        n_original != trunc(n_original)
    ) {

        .anon_error(

            message = "Invalid original sample size.",

            code = "ANON-G013"

        )

    }

    if (
        !is.numeric(n) ||
        length(n) != 1L ||
        !is.finite(n) ||
        n < 1L ||
        n != trunc(n) ||
        n > n_original
    ) {

        .anon_error(

            message = paste(

                "Invalid requested sample size for",

                "preserved observation sampling."

            ),

            code = "ANON-G013"

        )

    }

    sampling_seed = .anon_public_distribution_seed(

        seed = seed,

        index = -2L

    )

    indices = .anon_univariate_with_seed(

        seed = sampling_seed,

        fun = function() {

            sample.int(

                n = n_original,

                size = n,

                replace = FALSE

            )

        }

    )

    if (
        !.anon_public_alignment_indices_valid(

            indices = indices,

            n_original = n_original,

            n = n

        )
    ) {

        .anon_error(

            message = "Invalid preserved observation sample.",

            code = "ANON-G014"

        )

    }

    indices
}


###### 17.3. Preserved Column Value Verification ####

.anon_public_preserved_column_equal = function(
    original,
    preserved
) {

    if (
        is.null(preserved) ||
        length(original) != length(preserved)
    ) {

        return(FALSE)

    }

    if (
        !identical(

            unname(is.na(original)),

            unname(is.na(preserved))

        )
    ) {

        return(FALSE)

    }

    if (is.factor(original)) {

        return(

            is.factor(preserved) &&

                identical(

                    levels(original),

                    levels(preserved)

                ) &&

                identical(

                    is.ordered(original),

                    is.ordered(preserved)

                ) &&

                identical(

                    as.integer(original),

                    as.integer(preserved)

                )

        )

    }

    if (inherits(original, "Date")) {

        return(

            inherits(preserved, "Date") &&

                identical(

                    as.numeric(original),

                    as.numeric(preserved)

                )

        )

    }

    if (inherits(original, "POSIXt")) {

        if (!inherits(preserved, "POSIXt")) {

            return(FALSE)

        }

        timezone = attr(original, "tzone")

        timezone_preserved = if (
            length(timezone) > 0L
        ) {

            identical(

                timezone[1L],

                attr(preserved, "tzone")

            )

        } else {

            TRUE

        }

        return(

            timezone_preserved &&

                identical(

                    as.numeric(
                        as.POSIXct(original)
                    ),

                    as.numeric(
                        as.POSIXct(preserved)
                    )

                )

        )

    }

    if (inherits(original, "difftime")) {

        if (!inherits(preserved, "difftime")) {

            return(FALSE)

        }

        units = attr(original, "units")

        return(

            identical(

                units,

                attr(preserved, "units")

            ) &&

                identical(

                    as.numeric(

                        original,

                        units = units

                    ),

                    as.numeric(

                        preserved,

                        units = units

                    )

                )

        )

    }

    if (is.logical(original)) {

        return(

            is.logical(preserved) &&

                identical(

                    as.logical(original),

                    as.logical(preserved)

                )

        )

    }

    if (is.character(original)) {

        return(

            is.character(preserved) &&

                identical(

                    as.character(original),

                    as.character(preserved)

                )

        )

    }

    if (is.numeric(original)) {

        return(

            is.numeric(preserved) &&

                identical(

                    as.double(original),

                    as.double(preserved)

                )

        )

    }

    FALSE
}


###### 17.4. Preserved Alignment Metadata ####

.anon_public_preservation_alignment_metadata = function(
    variables,
    n_original,
    n_requested,
    status = "not_requested"
) {

    list(

        status = status,

        performed = FALSE,

        available = TRUE,

        requested = variables,

        preserved = character(0),

        n_original = as.integer(n_original),

        n_requested = as.integer(n_requested),

        n_sampled = 0L,

        n_unique_source_rows = 0L,

        sampling_fraction = 0,

        sampling_method = "not_performed",

        seed_mode = "not_applied",

        replacement = FALSE,

        full_source_sample = FALSE,

        alignment_verified = FALSE,

        values_verified = FALSE,

        missingness_verified = FALSE,

        columns = NULL,

        original_values_retained = FALSE,

        source_row_indices_retained = FALSE,

        row_matching_information_retained = FALSE,

        linkage_possible = FALSE,

        disclosure_assessment_required = FALSE,

        local_only = TRUE

    )
}


###### 17.5. Preserved Variable Alignment ####

.anon_prepare_public_preservation_alignment = function(
    original,
    variables,
    n,
    seed = NULL,
    indices = NULL
) {

    diagnostics =

        .anon_public_preservation_alignment_metadata(

            variables = variables,

            n_original = nrow(original),

            n_requested = n

        )

    if (length(variables) == 0L) {

        return(

            list(

                data = list(),

                diagnostics = diagnostics

            )

        )

    }

    if (
        anyDuplicated(variables) > 0L ||
        !all(variables %in% names(original))
    ) {

        .anon_error(

            message = "Invalid preserved variable selection.",

            code = "ANON-G013"

        )

    }

    supplied_indices = !is.null(indices)

    if (!supplied_indices) {

        indices = .anon_public_preservation_sample(

            n_original = nrow(original),

            n = n,

            seed = seed

        )

    }

    if (
        !.anon_public_alignment_indices_valid(

            indices = indices,

            n_original = nrow(original),

            n = n

        )
    ) {

        .anon_error(

            message = "Invalid preserved row alignment.",

            code = "ANON-G013"

        )

    }

    columns = setNames(

        vector("list", length(variables)),

        variables

    )

    information = data.frame(

        variable = variables,

        original_class = rep(

            NA_character_,

            length(variables)

        ),

        preserved_class = rep(

            NA_character_,

            length(variables)

        ),

        class_identical = rep(

            FALSE,

            length(variables)

        ),

        values_verified = rep(

            FALSE,

            length(variables)

        ),

        missingness_verified = rep(

            FALSE,

            length(variables)

        ),

        stringsAsFactors = FALSE

    )

    for (i in seq_along(variables)) {

        variable = variables[i]

        reference = original[[variable]]

        sampled = reference[indices]

        prepared = .anon_prepare_public_column(

            values = sampled,

            reference = reference,

            n = n

        )

        if (!prepared$valid) {

            .anon_error(

                message = paste(

                    "Unable to preserve variable:",

                    variable

                ),

                code = "ANON-G013"

            )

        }

        verified = .anon_public_preserved_column_equal(

            original = sampled,

            preserved = prepared$values

        )

        if (!verified) {

            .anon_error(

                message = paste(

                    "Preserved values differ from their",

                    "original observations:",

                    variable

                ),

                code = "ANON-G014"

            )

        }

        columns[[variable]] = prepared$values

        information$original_class[i] = paste(

            class(sampled),

            collapse = "/"

        )

        information$preserved_class[i] = paste(

            class(prepared$values),

            collapse = "/"

        )

        information$class_identical[i] = identical(

            class(sampled),

            class(prepared$values)

        )

        information$values_verified[i] = verified

        information$missingness_verified[i] = identical(

            unname(is.na(sampled)),

            unname(is.na(prepared$values))

        )

    }

    diagnostics$status = "aligned"

    diagnostics$performed = TRUE

    diagnostics$preserved = variables

    diagnostics$n_sampled = as.integer(
        length(indices)
    )

    diagnostics$n_unique_source_rows = as.integer(

        length(unique(indices))

    )

    diagnostics$sampling_fraction =

        length(indices) / nrow(original)

    diagnostics$sampling_method = if (
        supplied_indices
    ) {

        "provided_internal_indices"

    } else {

        "simple_random_without_replacement"

    }

    diagnostics$seed_mode = if (supplied_indices) {

        "provided_indices"

    } else if (is.null(seed)) {

        "ambient"

    } else {

        "derived"

    }

    diagnostics$full_source_sample =

        length(indices) == nrow(original)

    diagnostics$alignment_verified = TRUE

    diagnostics$values_verified =

        all(information$values_verified)

    diagnostics$missingness_verified =

        all(information$missingness_verified)

    diagnostics$columns = information

    diagnostics$original_values_retained = TRUE

    diagnostics$linkage_possible = TRUE

    diagnostics$disclosure_assessment_required = TRUE

    list(

        data = columns,

        diagnostics = diagnostics

    )
}


#### 18. Public Conditional Generation with Preserved Variables ####


###### 18.1. Conditional Latent Variable Preparation ####

.anon_public_conditional_numeric = function(x) {

    if (
        is.ordered(x) ||
        is.logical(x)
    ) {

        values = as.double(x)

    } else if (

        is.numeric(x) &&

        typeof(x) %in% c("integer", "double") &&

        !inherits(
            x,
            c("Date", "POSIXt", "difftime")
        )

    ) {

        values = as.double(x)

    } else {

        return(NULL)

    }

    values[!is.finite(values)] = NA_real_

    values
}


###### 18.2. Preserved Predictor Preparation ####

.anon_prepare_public_conditional_predictors = function(
    original,
    preserved,
    min_observations = 30L,
    min_category_count = 10L,
    max_categories = 10L
) {

    variables = names(preserved)

    n_original = nrow(original)

    n_preserved = if (length(variables) > 0L) {

        length(preserved[[1L]])

    } else {

        0L

    }

    source_matrix = matrix(

        numeric(0),

        nrow = n_original,

        ncol = 0L

    )

    preserved_matrix = matrix(

        numeric(0),

        nrow = n_preserved,

        ncol = 0L

    )

    information = data.frame(

        variable = variables,

        eligible = rep(FALSE, length(variables)),

        encoding = rep(

            NA_character_,

            length(variables)

        ),

        reason = rep(

            "unavailable",

            length(variables)

        ),

        n_columns = rep(0L, length(variables)),

        stringsAsFactors = FALSE

    )

    if (length(variables) > 0L) {

        plan = .anon_create_public_type_plan(

            data = original[
                ,
                variables,
                drop = FALSE
            ]

        )

    } else {

        plan = NULL

    }

    for (i in seq_along(variables)) {

        variable = variables[i]

        protected = plan$variables[

            plan$variables$variable == variable,

            ,

            drop = FALSE

        ]

        if (

            any(
                protected$type %in%
                    c("identifier", "text", "unknown")
            ) ||

            any(
                protected$potential_identifier %in% TRUE
            )

        ) {

            information$reason[i] =

                "protected_or_unsupported_predictor"

            next

        }

        reference = original[[variable]]

        observed = preserved[[variable]]

        numeric_reference =

            .anon_public_conditional_numeric(reference)

        numeric_observed =

            .anon_public_conditional_numeric(observed)

        if (
            !is.logical(reference) &&
            !is.null(numeric_reference) &&
            !is.null(numeric_observed)
        ) {

            if (
                sum(!is.na(numeric_reference)) <
                    min_observations ||

                length(
                    unique(
                        numeric_reference[
                            !is.na(numeric_reference)
                        ]
                    )
                ) < 2L
            ) {

                information$reason[i] =

                    "insufficient_predictor_information"

                next

            }

            scores = .anon_copula_normal_scores(

                numeric_reference

            )

            indices = match(

                numeric_observed,

                numeric_reference

            )

            source_columns = matrix(

                scores,

                ncol = 1L

            )

            preserved_columns = matrix(

                scores[indices],

                ncol = 1L

            )

            information$encoding[i] =

                "gaussian_normal_scores"

        } else if (

            is.factor(reference) ||

            is.character(reference) ||

            is.logical(reference)

        ) {

            source_labels = as.character(reference)

            preserved_labels = as.character(observed)

            counts = table(source_labels)

            categories = names(counts)

            if (
                length(categories) < 2L ||
                length(categories) > max_categories ||
                any(counts < min_category_count)
            ) {

                information$reason[i] =

                    "insufficient_categorical_support"

                next

            }

            categories = categories[-1L]

            source_columns = vapply(

                categories,

                function(category) {

                    as.double(
                        source_labels == category
                    )

                },

                numeric(n_original)

            )

            preserved_columns = vapply(

                categories,

                function(category) {

                    as.double(
                        preserved_labels == category
                    )

                },

                numeric(n_preserved)

            )

            source_columns = matrix(

                source_columns,

                nrow = n_original

            )

            preserved_columns = matrix(

                preserved_columns,

                nrow = n_preserved

            )

            information$encoding[i] =

                "categorical_indicators"

        } else {

            information$reason[i] =

                "unsupported_predictor_class"

            next

        }

        column_names = paste0(

            variable,

            "_",

            seq_len(ncol(source_columns))

        )

        colnames(source_columns) = column_names

        colnames(preserved_columns) = column_names

        source_matrix = cbind(

            source_matrix,

            source_columns

        )

        preserved_matrix = cbind(

            preserved_matrix,

            preserved_columns

        )

        information$eligible[i] = TRUE

        information$reason[i] = "prepared"

        information$n_columns[i] =

            ncol(source_columns)

    }

    list(

        source = source_matrix,

        preserved = preserved_matrix,

        eligible = information$variable[
            information$eligible
        ],

        variables = information

    )
}


###### 18.3. Joint Conditional Gaussian Score Generation ####

.anon_generate_public_conditional_scores = function(
    original,
    targets,
    predictors,
    seed = NULL
) {

    unavailable = list(

        status = "unavailable",

        scores = NULL,

        rows = logical(0),

        n_training = 0L,

        n_conditioned = 0L

    )

    if (
        length(targets) == 0L ||
        ncol(predictors$source) == 0L
    ) {

        return(unavailable)

    }

    y = vapply(

        targets,

        function(variable) {

            .anon_copula_normal_scores(

                .anon_public_conditional_numeric(

                    original[[variable]]

                )

            )

        },

        numeric(nrow(original))

    )

    y = matrix(

        y,

        nrow = nrow(original),

        dimnames = list(NULL, targets)

    )

    x = cbind(

        intercept = 1,

        predictors$source

    )

    prediction = cbind(

        intercept = 1,

        predictors$preserved

    )

    training = stats::complete.cases(

        x,

        y

    )

    rows = stats::complete.cases(

        prediction

    )

    n_training = sum(training)

    minimum = max(

        30L,

        2L * (
            ncol(x) + ncol(y)
        )

    )

    if (
        n_training < minimum ||
        !any(rows)
    ) {

        unavailable$n_training = n_training

        return(unavailable)

    }

    fitted = tryCatch(

        {

            x_train = x[
                training,
                ,
                drop = FALSE
            ]

            y_train = y[
                training,
                ,
                drop = FALSE
            ]

            decomposition = qr(x_train)

            retained = sort(

                decomposition$pivot[

                    seq_len(decomposition$rank)

                ]

            )

            x_train = x_train[
                ,
                retained,
                drop = FALSE
            ]

            x_predict = prediction[
                rows,
                retained,
                drop = FALSE
            ]

            fit = stats::lm.fit(

                x = x_train,

                y = y_train

            )

            coefficients = matrix(

                fit$coefficients,

                nrow = ncol(x_train),

                ncol = length(targets)

            )

            residuals = matrix(

                fit$residuals,

                ncol = length(targets)

            )

            covariance = crossprod(residuals) /

                (
                    nrow(x_train) -
                        ncol(x_train)
                )

            decomposition = eigen(

                covariance,

                symmetric = TRUE

            )

            eigenvalues = pmax(

                decomposition$values,

                1e-6

            )

            generated = .anon_univariate_with_seed(

                seed = seed,

                fun = function() {

                    innovations = matrix(

                        stats::rnorm(

                            sum(rows) *
                                length(targets)

                        ),

                        ncol = length(targets)

                    )

                    residual_draws =

                        innovations %*%

                        diag(

                            sqrt(eigenvalues),

                            nrow = length(targets),

                            ncol = length(targets)

                        ) %*%

                        t(decomposition$vectors)

                    x_predict %*% coefficients +

                        residual_draws

                }

            )

            colnames(generated) = targets

            generated

        },

        error = function(e) {

            NULL

        }

    )

    if (
        is.null(fitted) ||
        any(!is.finite(fitted))
    ) {

        unavailable$status = "failed"

        unavailable$n_training = n_training

        return(unavailable)

    }

    list(

        status = "generated",

        scores = fitted,

        rows = rows,

        n_training = n_training,

        n_conditioned = sum(rows)

    )
}


###### 18.4. Conditional Synthetic Marginal Inversion ####

.anon_public_conditional_marginal = function(
    synthetic,
    scores,
    rows
) {

    probabilities = stats::pnorm(scores)

    values = synthetic[
        !is.na(synthetic)
    ]

    if (length(values) == 0L) {

        return(NULL)

    }

    original_class = class(synthetic)

    if (
        is.ordered(synthetic) ||
        is.logical(synthetic)
    ) {

        generated = stats::quantile(

            as.integer(values),

            probs = probabilities,

            type = 1,

            names = FALSE

        )

        if (is.ordered(synthetic)) {

            generated = structure(

                as.integer(generated),

                levels = levels(synthetic),

                class = original_class

            )

        } else {

            generated = as.logical(generated)

        }

    } else if (is.numeric(synthetic)) {

        values = values[
            is.finite(values)
        ]

        if (length(values) == 0L) {

            return(NULL)

        }

        discrete =

            is.integer(synthetic) ||

            all(values == trunc(values))

        generated = stats::quantile(

            values,

            probs = probabilities,

            type = if (discrete) 1 else 7,

            names = FALSE

        )

        if (is.integer(synthetic)) {

            generated = as.integer(generated)

        } else {

            generated = as.double(generated)

        }

    } else {

        return(NULL)

    }

    synthetic[rows] = generated

    synthetic
}


###### 18.5. Preserved Conditioning Metadata ####

.anon_public_preserved_conditioning_metadata = function(
    synthetic,
    preserved,
    n,
    status = "not_requested"
) {

    variables = data.frame(

        variable = synthetic,

        status = rep(

            "not_conditioned",

            length(synthetic)

        ),

        method = rep(

            NA_character_,

            length(synthetic)

        ),

        predictor = rep(

            NA_character_,

            length(synthetic)

        ),

        reason = rep(

            "unavailable",

            length(synthetic)

        ),

        n_conditioned = rep(

            0L,

            length(synthetic)

        ),

        n_fallback = rep(

            as.integer(n),

            length(synthetic)

        ),

        stringsAsFactors = FALSE

    )

    list(

        status = status,

        performed = FALSE,

        requested = synthetic,

        preserved_predictors = preserved,

        eligible_predictors = character(0),

        conditioned = character(0),

        not_conditioned = synthetic,

        predictors = NULL,

        variables = variables,

        n_training = 0L,

        original_target_values_resampled = FALSE,

        fitted_models_retained = FALSE,

        dependence_preservation_guaranteed = FALSE,

        dependence_assessment = NULL,

        local_only = TRUE

    )
}


###### 18.6. Preserved Conditional Synthetic Generation ####

.anon_condition_public_on_preserved = function(
    original,
    synthetic,
    preserved,
    compositions = list(),
    seed = NULL
) {

    variables = names(synthetic)

    n = nrow(synthetic)

    diagnostics =

        .anon_public_preserved_conditioning_metadata(

            synthetic = variables,

            preserved = names(preserved),

            n = n,

            status = "unavailable"

        )

    predictors = .anon_prepare_public_conditional_predictors(

        original = original,

        preserved = preserved

    )

    diagnostics$predictors = predictors$variables

    diagnostics$eligible_predictors = predictors$eligible

    if (length(predictors$eligible) == 0L) {

        return(

            list(

                data = synthetic,

                diagnostics = diagnostics

            )

        )

    }

    composition_variables = unlist(

        compositions,

        use.names = FALSE

    )

    targets = character(0)

    categorical = character(0)

    information = diagnostics$variables

    for (i in seq_along(variables)) {

        variable = variables[i]

        if (variable %in% composition_variables) {

            information$reason[i] =

                "compositional_conditioning_unavailable"

            next

        }

        reference = original[[variable]]

        observed = reference[
            !is.na(reference)
        ]

        generated = synthetic[[variable]]

        if (
            length(unique(observed)) < 2L ||

            length(

                unique(
                    generated[!is.na(generated)]
                )

            ) < 2L
        ) {

            information$reason[i] =

                "noninformative_target"

            next

        }

        numeric = .anon_public_conditional_numeric(

            reference

        )

        if (!is.null(numeric)) {

            targets = c(

                targets,

                variable

            )

        } else if (

            is.factor(reference) ||

            is.character(reference)

        ) {

            categorical = c(

                categorical,

                variable

            )

        } else {

            information$reason[i] =

                "unsupported_target_class"

        }

    }

    latent = .anon_generate_public_conditional_scores(

        original = original,

        targets = targets,

        predictors = predictors,

        seed = .anon_public_distribution_seed(

            seed = seed,

            index = -3L

        )

    )

    diagnostics$n_training = latent$n_training

    for (variable in targets) {

        i = match(variable, variables)

        if (!identical(latent$status, "generated")) {

            information$status[i] =

                "fallback_unconditional"

            information$reason[i] =

                "conditional_model_unavailable"

            next

        }

        values = .anon_public_conditional_marginal(

            synthetic = synthetic[[variable]],

            scores = latent$scores[, variable],

            rows = latent$rows

        )

        if (is.null(values)) {

            information$status[i] =

                "fallback_unconditional"

            information$reason[i] =

                "marginal_inversion_unavailable"

            next

        }

        synthetic[[variable]] = values

        information$method[i] =

            "conditional_latent_gaussian"

        information$predictor[i] = paste(

            predictors$eligible,

            collapse = ", "

        )

        information$n_conditioned[i] =

            latent$n_conditioned

        information$n_fallback[i] =

            n - latent$n_conditioned

        information$status[i] = if (

            latent$n_conditioned == n

        ) {

            "conditioned"

        } else {

            "partially_conditioned"

        }

        information$reason[i] =

            "synthetic_empirical_marginal_inversion"

    }

    for (variable in categorical) {

        i = match(variable, variables)

        fitted = tryCatch(

            .anon_fit_conditional(

                data = original,

                variable = variable,

                predictors = predictors$eligible

            ),

            error = function(e) NULL

        )

        if (

            is.null(fitted) ||

            !identical(

                fitted$status,

                "fitted_conditional"

            ) ||

            !isTRUE(

                fitted$predictor %in%

                    predictors$eligible

            )

        ) {

            information$status[i] =

                "fallback_unconditional"

            information$reason[i] =

                "categorical_conditioning_unavailable"

            next

        }

        generated = tryCatch(

            .anon_generate_conditional(

                fitted = fitted,

                predictor = preserved[[

                    fitted$predictor

                ]],

                n = n,

                seed =

                    .anon_public_distribution_seed(

                        seed = seed,

                        index = -3L - i

                    )

            ),

            error = function(e) NULL

        )

        if (

            is.null(generated) ||

            !identical(

                generated$status,

                "generated_conditional"

            ) ||

            !isTRUE(
                generated$n_conditional > 0L
            )

        ) {

            information$status[i] =

                "fallback_unconditional"

            information$reason[i] =

                "categorical_generation_unavailable"

            next

        }

        prepared = .anon_prepare_public_column(

            values = generated$values,

            reference = original[[variable]],

            n = n

        )

        if (!prepared$valid) {

            information$status[i] =

                "fallback_unconditional"

            information$reason[i] =

                "invalid_conditional_output"

            next

        }

        synthetic[[variable]] = prepared$values

        information$method[i] =

            "conditional_dirichlet"

        information$predictor[i] = fitted$predictor

        information$n_conditioned[i] =

            generated$n_conditional

        information$n_fallback[i] =

            n - generated$n_conditional

        information$status[i] = if (

            generated$n_conditional == n

        ) {

            "conditioned"

        } else {

            "partially_conditioned"

        }

        information$reason[i] =

            "conditional_posterior_generation"

    }

    diagnostics$variables = information

    diagnostics$conditioned = information$variable[

        information$n_conditioned > 0L

    ]

    diagnostics$not_conditioned = setdiff(

        variables,

        diagnostics$conditioned

    )

    diagnostics$performed =

        length(diagnostics$conditioned) > 0L

    diagnostics$status = if (!diagnostics$performed) {

        "not_established"

    } else if (
        all(information$status == "conditioned")
    ) {

        "conditioned"

    } else {

        "partially_conditioned"

    }

    list(

        data = synthetic,

        diagnostics = diagnostics

    )
}


###### 18.7. Conditional Preservation Integration ####

.anon_apply_public_preserved_conditioning = function(
    result,
    original,
    selection,
    preservation,
    types,
    compositions,
    seed = NULL
) {

    conditional = .anon_condition_public_on_preserved(

        original = original[
            ,
            unique(

                c(

                    names(result$data),

                    names(preservation$data)

                )

            ),
            drop = FALSE
        ],

        synthetic = result$data,

        preserved = preservation$data,

        compositions = compositions,

        seed = seed

    )

    diagnostics = conditional$diagnostics

    if (diagnostics$performed) {

        reference = original[
            ,
            selection$anonymise,
            drop = FALSE
        ]

        type_plan = .anon_create_public_type_plan(

            data = reference,

            types = types

        )

        assembly = .anon_assemble_public_output(

            data = conditional$data,

            original = reference,

            requested = selection$anonymise,

            n = nrow(result$data),

            type_plan = type_plan,

            compositions = compositions

        )

        if (isTRUE(assembly$diagnostics$valid)) {

            result$data = assembly$data

            result$generation$diagnostics$dataset_assembly =

                assembly$diagnostics

            result$generation$diagnostics$dataset_assembly$
                output_returned = TRUE

            dependence = .anon_assess_public_dependence(

                original = reference,

                synthetic = result$data

            )

            result$generation$diagnostics$
                dependence_generation = dependence

            result$generation$dependence$performed =

                dependence$performed ||

                isTRUE(

                    result$generation$dependence$
                        model_fitted

                )

            result$generation$dependence$status =

                dependence$status

            result$generation$multivariate$
                dependence_preservation_assessed =

                dependence$performed

        } else {

            diagnostics$status = "failed"

            diagnostics$performed = FALSE

            diagnostics$conditioned = character(0)

            diagnostics$not_conditioned =

                names(result$data)

            affected =

                diagnostics$variables$n_conditioned > 0L

            diagnostics$variables$status[affected] =

                "fallback_unconditional"

            diagnostics$variables$reason[affected] =

                "conditional_assembly_failed"

            diagnostics$variables$n_conditioned[affected] =

                0L

            diagnostics$variables$n_fallback[affected] =

                nrow(result$data)

        }

    }

    result$generation$diagnostics$preserved_conditioning =

        diagnostics

    result$generation$multivariate$
        preserved_conditioning_performed =

        diagnostics$performed

    result
}


#### 19. Public Variable Transformations ####


###### 19.1. Transformation Specification Validation ####

.anon_public_transformation_spec = function(
    specification
) {

    method = specification$method

    arguments = specification$arguments

    if (is.null(arguments)) {

        arguments = list()

    }

    supported = c(
        "generalise",
        "round",
        "clip",
        "redact",
        "synthetic_id",
        "text_placeholder"
    )

    if (
        !is.character(method) ||
        length(method) != 1L ||
        is.na(method) ||
        !method %in% supported
    ) {

        .anon_error(

            message = "Unsupported public transformation method.",

            code = "ANON-G013"

        )

    }

    if (
        !is.list(arguments) ||
        (
            length(arguments) > 0L &&
            (
                is.null(names(arguments)) ||
                anyNA(names(arguments)) ||
                any(!nzchar(names(arguments))) ||
                anyDuplicated(names(arguments)) > 0L
            )
        )
    ) {

        .anon_error(

            message = "Transformation arguments must be uniquely named.",

            code = "ANON-G013"

        )

    }

    allowed = switch(

        method,

        generalise = c("width", "origin"),

        round = "digits",

        clip = c("lower", "upper"),

        redact = "replacement",

        synthetic_id = character(0),

        text_placeholder = character(0)

    )

    if (any(!names(arguments) %in% allowed)) {

        .anon_error(

            message = "Unsupported transformation argument.",

            code = "ANON-G013"

        )

    }

    finite_scalar = function(value) {

        is.numeric(value) &&
            !is.object(value) &&
            length(value) == 1L &&
            is.finite(value)

    }

    if (identical(method, "generalise")) {

        if (
            !finite_scalar(arguments$width) ||
            arguments$width <= 0
        ) {

            .anon_error(

                message = "Generalisation width must be positive and finite.",

                code = "ANON-G013"

            )

        }

        if (is.null(arguments$origin)) {

            arguments$origin = 0

        }

        if (!finite_scalar(arguments$origin)) {

            .anon_error(

                message = "Generalisation origin must be finite.",

                code = "ANON-G013"

            )

        }

    }

    if (identical(method, "round")) {

        if (is.null(arguments$digits)) {

            arguments$digits = 0L

        }

        if (
            !finite_scalar(arguments$digits) ||
            arguments$digits != trunc(arguments$digits) ||
            abs(arguments$digits) > 15
        ) {

            .anon_error(

                message = "Rounding digits must be an integer between -15 and 15.",

                code = "ANON-G013"

            )

        }

        arguments$digits = as.integer(arguments$digits)

    }

    if (identical(method, "clip")) {

        if (
            is.null(arguments$lower) &&
            is.null(arguments$upper)
        ) {

            .anon_error(

                message = "Clipping requires at least one bound.",

                code = "ANON-G013"

            )

        }

        if (
            (
                !is.null(arguments$lower) &&
                !finite_scalar(arguments$lower)
            ) ||
            (
                !is.null(arguments$upper) &&
                !finite_scalar(arguments$upper)
            )
        ) {

            .anon_error(

                message = "Clipping bounds must be finite.",

                code = "ANON-G013"

            )

        }

        if (is.null(arguments$lower)) {

            arguments$lower = -Inf

        }

        if (is.null(arguments$upper)) {

            arguments$upper = Inf

        }

        if (arguments$lower > arguments$upper) {

            .anon_error(

                message = "The lower clipping bound exceeds the upper bound.",

                code = "ANON-G013"

            )

        }

    }

    if (identical(method, "redact")) {

        if (is.null(arguments$replacement)) {

            arguments$replacement = "[REDACTED]"

        }

        if (
            !is.character(arguments$replacement) ||
            length(arguments$replacement) != 1L ||
            is.na(arguments$replacement) ||
            !nzchar(arguments$replacement)
        ) {

            .anon_error(

                message = "Redaction requires a nonempty character replacement.",

                code = "ANON-G013"

            )

        }

    }

    list(

        method = method,

        arguments = arguments

    )
}


###### 19.2. Transformation Type Compatibility ####

.anon_validate_public_transformation_type = function(
    values,
    specification
) {

    method = specification$method

    arguments = specification$arguments

    numeric_values =

        is.numeric(values) &&
        !is.object(values)

    temporal_values = inherits(

        values,

        c("Date", "POSIXct", "difftime")

    )

    categorical_values =

        is.factor(values) ||

        (
            is.character(values) &&
            !is.object(values)
        )

    compatible = switch(

        method,

        generalise = numeric_values || temporal_values,

        round = numeric_values,

        clip = numeric_values,

        redact = categorical_values,

        synthetic_id = numeric_values || categorical_values,

        text_placeholder = categorical_values,

        FALSE

    )

    if (!isTRUE(compatible)) {

        .anon_error(

            message = "The transformation is incompatible with the variable class.",

            code = "ANON-G013"

        )

    }

    if (
        identical(method, "generalise") &&
        inherits(values, "Date")
    ) {

        if (
            arguments$width != trunc(arguments$width) ||
            arguments$origin != trunc(arguments$origin)
        ) {

            .anon_error(

                message = "Date generalisation requires whole-day widths and origins.",

                code = "ANON-G013"

            )

        }

    }

    invisible(TRUE)
}


###### 19.3. Public Transformation Validation ####

.anon_validate_public_transformations = function(
    data,
    selection,
    n,
    types = NULL
) {

    variables = selection$transform

    if (length(variables) == 0L) {

        return(list())

    }

    if (
        !all(variables %in% names(data)) ||
        !is.list(selection$transforms) ||
        !setequal(
            names(selection$transforms),
            variables
        ) ||
        anyDuplicated(names(selection$transforms)) > 0L
    ) {

        .anon_error(

            message = "Invalid public transformation specification.",

            code = "ANON-G013"

        )

    }

    specifications = setNames(

        vector("list", length(variables)),

        variables

    )

    for (variable in variables) {

        specification = .anon_public_transformation_spec(

            selection$transforms[[variable]]

        )

        .anon_validate_public_transformation_type(

            values = data[[variable]],

            specification = specification

        )

        specifications[[variable]] = specification

    }

    replacement = vapply(

        specifications,

        function(specification) {

            .anon_public_replacement_method(

                specification$method

            )

        },

        logical(1)

    )

    derived = variables[!replacement]

    if (length(derived) > 0L) {

        protected_selection = selection

        protected_selection$preserve = derived

        .anon_validate_public_preservation(

            data = data,

            selection = protected_selection,

            n = n,

            types = types

        )

    }

    specifications
}


###### 19.4. Transformation Execution ####

.anon_execute_public_transformation = function(
    values,
    reference,
    specification,
    n
) {

    .anon_validate_public_transformation_type(

        values = reference,

        specification = specification

    )

    if (.anon_public_replacement_method(specification$method)) {

        return(

            .anon_execute_public_replacement(

                reference = reference,

                specification = specification,

                n = n

            )

        )

    }

    method = specification$method

    arguments = specification$arguments

    missing = is.na(values)

    if (
        length(values) != n ||
        !is.null(dim(values))
    ) {

        .anon_error(

            message = "Invalid transformation input structure.",

            code = "ANON-G013"

        )

    }

    if (identical(method, "redact")) {

        transformed = rep(

            NA_character_,

            n

        )

        transformed[!missing] = arguments$replacement

        if (is.factor(reference)) {

            transformed = factor(

                transformed,

                levels = arguments$replacement,

                ordered = is.ordered(reference)

            )

        }

    } else {

        numeric_values = as.numeric(values)

        if (any(!is.finite(numeric_values[!missing]))) {

            .anon_error(

                message = "Nonfinite values cannot be transformed.",

                code = "ANON-G013"

            )

        }

        transformed = switch(

            method,

            generalise =

                arguments$origin +

                floor(

                    (numeric_values - arguments$origin) /

                        arguments$width

                ) * arguments$width,

            round = round(

                numeric_values,

                digits = arguments$digits

            ),

            clip = pmin(

                pmax(

                    numeric_values,

                    arguments$lower

                ),

                arguments$upper

            )

        )

        if (any(!is.finite(transformed[!missing]))) {

            .anon_error(

                message = "The transformation produced nonfinite values.",

                code = "ANON-G013"

            )

        }

        if (inherits(reference, "Date")) {

            transformed = structure(

                transformed,

                class = "Date"

            )

        } else if (inherits(reference, "POSIXct")) {

            transformed = structure(

                transformed,

                class = c("POSIXct", "POSIXt"),

                tzone = attr(reference, "tzone")

            )

        } else if (inherits(reference, "difftime")) {

            transformed = structure(

                transformed,

                class = "difftime",

                units = attr(reference, "units")

            )

        } else if (is.integer(reference)) {

            if (
                any(
                    transformed[!missing] !=
                        trunc(transformed[!missing])
                ) ||
                any(
                    abs(transformed[!missing]) >
                        .Machine$integer.max
                )
            ) {

                .anon_error(

                    message = "The transformation cannot preserve integer storage.",

                    code = "ANON-G013"

                )

            }

            transformed = as.integer(transformed)

        } else {

            transformed = as.double(transformed)

        }

    }

    names(transformed) = NULL

    if (
        length(transformed) != n ||
        !identical(
            class(transformed),
            class(reference)
        ) ||
        !identical(
            is.na(transformed),
            unname(missing)
        ) ||
        !is.null(dim(transformed))
    ) {

        .anon_error(

            message = "The transformation altered the required output structure.",

            code = "ANON-G013"

        )

    }

    transformed
}


###### 19.5. Transformation Metadata ####

.anon_public_transformation_metadata = function(
    variables,
    n_original,
    n_requested,
    status = "not_requested",
    specifications = list()
) {

    methods = vapply(

        variables,

        function(variable) {

            specification = specifications[[variable]]

            if (is.null(specification)) {

                return(NA_character_)

            }

            specification$method

        },

        character(1),

        USE.NAMES = FALSE

    )

    replacement_requested = variables[

        methods %in% c(
            "synthetic_id",
            "text_placeholder"
        )

    ]

    list(

        status = status,

        requested = variables,

        transformed = character(0),

        omitted = variables,

        performed = FALSE,

        complete = length(variables) == 0L,

        n_original = as.integer(n_original),

        n_requested = as.integer(n_requested),

        n_source_rows = 0L,

        p_requested = length(variables),

        p_transformed = 0L,

        replacement_requested = replacement_requested,

        replaced = character(0),

        p_replaced = 0L,

        original_derived_transformed = character(0),

        synthetic_identifiers = character(0),

        text_placeholders = character(0),

        replacement_performed = FALSE,

        replacement_complete =

            length(replacement_requested) == 0L,

        replacement_collision_checked = FALSE,

        original_replacement_values_reproduced = NA,

        synthetic_identifiers_unique = NA,

        replacement_uses_original_rows = FALSE,

        replacement_privacy_verified = FALSE,

        sampling_method = NULL,

        shared_preserved_alignment = FALSE,

        classes_preserved = FALSE,

        missingness_preserved = FALSE,

        original_derived_values_retained = FALSE,

        disclosure_assessment_required = FALSE,

        transformation_privacy_verified = FALSE,

        source_indices_retained = FALSE,

        fitted_models_retained = FALSE,

        local_only = TRUE,

        privacy_warning = NULL,

        variables = data.frame(

            variable = variables,

            method = methods,

            status = rep(
                "not_generated",
                length(variables)
            ),

            class_preserved = rep(
                FALSE,
                length(variables)
            ),

            missingness_preserved = rep(
                FALSE,
                length(variables)
            ),

            replacement = rep(
                FALSE,
                length(variables)
            ),

            collision_checked = rep(
                FALSE,
                length(variables)
            ),

            originals_reproduced = rep(
                NA,
                length(variables)
            ),

            stringsAsFactors = FALSE

        )

    )
}


###### 19.6. Transformed Component Preparation ####

.anon_prepare_public_transformed_components = function(
    original,
    selection,
    specifications,
    n,
    seed = NULL
) {

    variables = selection$transform

    diagnostics = .anon_public_transformation_metadata(

        variables = variables,

        n_original = nrow(original),

        n_requested = n,

        specifications = specifications

    )

    preservation = NULL

    transformed = list()

    if (length(variables) == 0L) {

        return(

            list(

                preservation = preservation,

                transformation = list(

                    data = transformed,

                    diagnostics = diagnostics

                )

            )

        )

    }

    replacement = diagnostics$replacement_requested

    derived = setdiff(

        variables,

        replacement

    )

    indices = NULL

    if (
        length(derived) > 0L ||
        length(selection$preserve) > 0L
    ) {

        indices = .anon_public_preservation_sample(

            n_original = nrow(original),

            n = n,

            seed = seed

        )

    }

    if (length(selection$preserve) > 0L) {

        preservation = .anon_prepare_public_preservation_alignment(

            original = original,

            variables = selection$preserve,

            n = n,

            indices = indices

        )

        preservation$diagnostics$sampling_method =

            "simple_random_without_replacement"

        preservation$diagnostics$seed_mode =

            if (is.null(seed)) {

                "ambient"

            } else {

                "derived"

            }

    }

    for (variable in variables) {

        reference = original[[variable]]

        specification = specifications[[variable]]

        is_replacement = .anon_public_replacement_method(

            specification$method

        )

        if (is_replacement) {

            transformed[[variable]] =

                .anon_execute_public_replacement(

                    reference = reference,

                    specification = specification,

                    n = n

                )

        } else {

            transformed[[variable]] =

                .anon_execute_public_transformation(

                    values = reference[indices],

                    reference = reference,

                    specification = specification,

                    n = n

                )

        }

        position = match(

            variable,

            diagnostics$variables$variable

        )

        diagnostics$variables$method[position] =

            specification$method

        diagnostics$variables$status[position] =

            if (is_replacement) {

                "replaced"

            } else {

                "transformed"

            }

        diagnostics$variables$class_preserved[position] =

            identical(

                class(transformed[[variable]]),

                class(reference)

            )

        diagnostics$variables$missingness_preserved[position] =

            !is_replacement

        diagnostics$variables$replacement[position] =

            is_replacement

        diagnostics$variables$collision_checked[position] =

            is_replacement

        if (is_replacement) {

            diagnostics$variables$originals_reproduced[position] =

                FALSE

        }

    }

    diagnostics$status = "transformed"

    diagnostics$transformed = names(transformed)

    diagnostics$omitted = setdiff(

        variables,

        names(transformed)

    )

    diagnostics$performed = length(transformed) > 0L

    diagnostics$complete =

        identical(names(transformed), variables)

    diagnostics$p_transformed = length(transformed)

    diagnostics$replaced = intersect(

        replacement,

        names(transformed)

    )

    diagnostics$p_replaced = length(

        diagnostics$replaced

    )

    diagnostics$original_derived_transformed = intersect(

        derived,

        names(transformed)

    )

    diagnostics$synthetic_identifiers =

        diagnostics$variables$variable[

            diagnostics$variables$method == "synthetic_id"

        ]

    diagnostics$text_placeholders =

        diagnostics$variables$variable[

            diagnostics$variables$method == "text_placeholder"

        ]

    diagnostics$replacement_performed =

        length(diagnostics$replaced) > 0L

    diagnostics$replacement_complete =

        identical(

            diagnostics$replaced,

            replacement

        )

    diagnostics$replacement_collision_checked =

        diagnostics$replacement_performed

    if (diagnostics$replacement_performed) {

        diagnostics$original_replacement_values_reproduced =

            FALSE

    }

    if (length(diagnostics$synthetic_identifiers) > 0L) {

        diagnostics$synthetic_identifiers_unique = all(

            vapply(

                transformed[diagnostics$synthetic_identifiers],

                function(values) {

                    anyDuplicated(values) == 0L

                },

                logical(1)

            )

        )

    }

    if (length(derived) > 0L) {

        diagnostics$n_source_rows = as.integer(n)

        diagnostics$sampling_method =

            "simple_random_without_replacement"

        diagnostics$shared_preserved_alignment =

            !is.null(preservation) &&

            isTRUE(
                preservation$diagnostics$alignment_verified
            )

    }

    diagnostics$classes_preserved = all(

        diagnostics$variables$class_preserved

    )

    diagnostics$missingness_preserved = all(

        diagnostics$variables$missingness_preserved

    )

    diagnostics$original_derived_values_retained =

        length(diagnostics$original_derived_transformed) > 0L

    diagnostics$disclosure_assessment_required =

        diagnostics$performed

    diagnostics$privacy_warning = if (

        diagnostics$original_derived_values_retained

    ) {

        paste(

            "Transformed original information is retained.",

            "Transformation does not establish anonymisation",

            "or authorise external disclosure."

        )

    } else {

        paste(

            "Original identifiers or text have been replaced.",

            "Replacement does not constitute a completed",

            "disclosure assessment."

        )

    }

    list(

        preservation = preservation,

        transformation = list(

            data = transformed,

            diagnostics = diagnostics

        )

    )
}


#### 20. Public Identifier and Text Protection ####


###### 20.1. Replacement Method Identification ####

.anon_public_replacement_method = function(
    method
) {

    is.character(method) &&

        length(method) == 1L &&

        !is.na(method) &&

        method %in% c(
            "synthetic_id",
            "text_placeholder"
        )
}


###### 20.2. Original Value Collision Reference ####

.anon_public_replacement_reference = function(
    reference
) {

    values = as.character(reference)

    if (is.factor(reference)) {

        values = c(

            values,

            levels(reference)

        )

    }

    unique(

        values[!is.na(values)]

    )
}


###### 20.3. Synthetic Identifier Generation ####

.anon_generate_public_synthetic_identifiers = function(
    reference,
    n
) {

    original = .anon_public_replacement_reference(

        reference

    )

    candidate_count =

        as.double(n) +

        length(original)

    if (candidate_count > .Machine$integer.max) {

        .anon_error(

            message = "Synthetic identifier generation exceeds supported dimensions.",

            code = "ANON-G013"

        )

    }

    candidates = paste0(

        "SYN-",

        seq_len(candidate_count)

    )

    available = candidates[

        !candidates %in% original

    ]

    identifiers = available[seq_len(n)]

    if (
        length(identifiers) != n ||
        anyNA(identifiers) ||
        anyDuplicated(identifiers) > 0L ||
        any(identifiers %in% original)
    ) {

        .anon_error(

            message = "Unable to generate collision-free synthetic identifiers.",

            code = "ANON-G014"

        )

    }

    identifiers
}


###### 20.4. Text Placeholder Generation ####

.anon_generate_public_text_placeholders = function(
    reference,
    n
) {

    original = .anon_public_replacement_reference(

        reference

    )

    placeholder = "[TEXT REDACTED]"

    if (placeholder %in% original) {

        candidates = paste0(

            placeholder,

            "-",

            seq_len(length(original) + 1)

        )

        available = candidates[

            !candidates %in% original

        ]

        placeholder = available[1L]

    }

    if (
        length(placeholder) != 1L ||
        is.na(placeholder) ||
        placeholder %in% original
    ) {

        .anon_error(

            message = "Unable to generate a collision-free text placeholder.",

            code = "ANON-G014"

        )

    }

    rep(

        placeholder,

        n

    )
}


###### 20.5. Public Replacement Execution ####

.anon_execute_public_replacement = function(
    reference,
    specification,
    n
) {

    if (
        !is.numeric(n) ||
        length(n) != 1L ||
        !is.finite(n) ||
        n <= 0 ||
        n != trunc(n) ||
        n > .Machine$integer.max
    ) {

        .anon_error(

            message = "Invalid replacement sample size.",

            code = "ANON-G013"

        )

    }

    method = specification$method

    if (!.anon_public_replacement_method(method)) {

        .anon_error(

            message = "Invalid public replacement method.",

            code = "ANON-G013"

        )

    }

    .anon_validate_public_transformation_type(

        values = reference,

        specification = specification

    )

    values = switch(

        method,

        synthetic_id =

            .anon_generate_public_synthetic_identifiers(

                reference = reference,

                n = n

            ),

        text_placeholder =

            .anon_generate_public_text_placeholders(

                reference = reference,

                n = n

            )

    )

    original = .anon_public_replacement_reference(

        reference

    )

    if (
        !is.character(values) ||
        length(values) != n ||
        anyNA(values) ||
        any(values %in% original) ||
        !is.null(dim(values))
    ) {

        .anon_error(

            message = "Invalid replacement output.",

            code = "ANON-G014"

        )

    }

    names(values) = NULL

    values
}


#### 21. Public Missingness Generation ####


###### 21.1. Public Missingness Configuration ####

.anon_validate_public_missingness = function(
    method,
    predictors = NULL
) {

    supported = c(

        "independent",

        "joint",

        "conditional",

        "none"

    )

    if (
        !is.character(method) ||
        length(method) != 1L ||
        is.na(method) ||
        !method %in% supported
    ) {

        .anon_error(

            message = "Unsupported public missingness generation method.",

            code = "ANON-G013"

        )

    }

    if (is.null(predictors)) {

        predictors = list()

    }

    if (
        !is.list(predictors) ||
        (
            length(predictors) > 0L &&
            (
                is.null(names(predictors)) ||
                anyNA(names(predictors)) ||
                any(!nzchar(names(predictors))) ||
                anyDuplicated(names(predictors)) > 0L
            )
        )
    ) {

        .anon_error(

            message = "Missingness predictors must be supplied as a named list.",

            code = "ANON-G013"

        )

    }

    if (
        length(predictors) > 0L &&
        !identical(method, "conditional")
    ) {

        .anon_error(

            message = "Missingness predictors require conditional missingness generation.",

            code = "ANON-G013"

        )

    }

    for (variable in names(predictors)) {

        values = predictors[[variable]]

        if (
            !is.character(values) ||
            length(values) == 0L ||
            anyNA(values) ||
            any(!nzchar(values)) ||
            anyDuplicated(values) > 0L ||
            variable %in% values
        ) {

            .anon_error(

                message = "Invalid conditional missingness predictor specification.",

                code = "ANON-G013"

            )

        }

    }

    list(

        method = method,

        predictors = predictors

    )
}


###### 21.2. Missingness Selection Validation ####

.anon_validate_public_missingness_selection = function(
    configuration,
    selection
) {

    predictors = configuration$predictors

    if (length(predictors) == 0L) {

        return(invisible(TRUE))

    }

    selected = selection$anonymise

    targets = names(predictors)

    predictor_variables = unique(

        unlist(

            predictors,

            use.names = FALSE

        )

    )

    if (
        !all(targets %in% selected) ||
        !all(predictor_variables %in% selected)
    ) {

        .anon_error(

            message = paste(

                "Conditional missingness targets and predictors",

                "must belong to the synthetic component."

            ),

            code = "ANON-G013"

        )

    }

    invisible(TRUE)
}


###### 21.3. Public Missingness Metadata ####

.anon_public_missingness_metadata = function(
    requested,
    method,
    status = "not_requested"
) {

    list(

        status = status,

        requested = requested,

        evaluated = character(0),

        omitted = requested,

        method_requested = method,

        method_used = NA_character_,

        performed = FALSE,

        complete = FALSE,

        fallback = FALSE,

        fallback_reason = NULL,

        model_fitted = FALSE,

        missingness_generated = FALSE,

        mechanism_identified = FALSE,

        predictors = list(),

        composition_groups = character(0),

        composition_alignment_verified = FALSE,

        preservation_protection_satisfied = TRUE,

        original_patterns_copied = FALSE,

        original_records_retained = FALSE,

        fitted_models_retained = FALSE,

        source_indices_retained = FALSE,

        error_class = NULL,

        local_only = TRUE,

        variables = data.frame(

            variable = character(0),

            original_missing = integer(0),

            original_missing_rate = numeric(0),

            before_missing = integer(0),

            before_missing_rate = numeric(0),

            after_missing = integer(0),

            after_missing_rate = numeric(0),

            missingness_added = integer(0),

            entirely_missing_preserved = logical(0),

            stringsAsFactors = FALSE

        )

    )
}


###### 21.4. Public Missingness Variable Diagnostics ####

.anon_public_missingness_variables = function(
    original,
    before,
    after
) {

    variables = names(before)

    original_missing = vapply(

        original[variables],

        function(values) {

            sum(is.na(values))

        },

        integer(1),

        USE.NAMES = FALSE

    )

    before_missing = vapply(

        before[variables],

        function(values) {

            sum(is.na(values))

        },

        integer(1),

        USE.NAMES = FALSE

    )

    after_missing = vapply(

        after[variables],

        function(values) {

            sum(is.na(values))

        },

        integer(1),

        USE.NAMES = FALSE

    )

    data.frame(

        variable = variables,

        original_missing = original_missing,

        original_missing_rate =

            original_missing / nrow(original),

        before_missing = before_missing,

        before_missing_rate =

            before_missing / nrow(before),

        after_missing = after_missing,

        after_missing_rate =

            after_missing / nrow(after),

        missingness_added =

            after_missing - before_missing,

        entirely_missing_preserved =

            original_missing == nrow(original) &

            after_missing == nrow(after),

        stringsAsFactors = FALSE

    )
}


###### 21.5. Missingness Composition Groups ####

.anon_public_missingness_groups = function(
    compositions,
    variables
) {

    if (length(compositions) == 0L) {

        return(list())

    }

    available = vapply(

        compositions,

        function(group) {

            all(group %in% variables)

        },

        logical(1)

    )

    compositions[available]
}


###### 21.6. Missingness Output Validation ####

.anon_validate_public_missingness_output = function(
    before,
    after,
    groups = list()
) {

    if (
        !is.data.frame(before) ||
        !is.data.frame(after) ||
        !identical(names(before), names(after)) ||
        nrow(before) != nrow(after)
    ) {

        return(FALSE)

    }

    for (variable in names(before)) {

        previous = before[[variable]]

        current = after[[variable]]

        if (
            !identical(class(previous), class(current)) ||
            !identical(typeof(previous), typeof(current))
        ) {

            return(FALSE)

        }

        if (is.factor(previous)) {

            if (
                !identical(

                    levels(previous),

                    levels(current)

                )
            ) {

                return(FALSE)

            }

        }

        if (
            any(

                is.na(previous) &

                !is.na(current)

            )
        ) {

            return(FALSE)

        }

        observed = !is.na(current)

        if (
            !identical(

                unname(previous[observed]),

                unname(current[observed])

            )
        ) {

            return(FALSE)

        }

    }

    for (group in groups) {

        if (!all(group %in% names(after))) {

            return(FALSE)

        }

        missing = rowSums(

            is.na(

                after[
                    ,
                    group,
                    drop = FALSE
                ]

            )

        )

        if (
            any(

                missing > 0L &

                missing < length(group)

            )
        ) {

            return(FALSE)

        }

    }

    TRUE
}


###### 21.7. Public Missingness Generation Execution ####

.anon_execute_public_missingness = function(
    original,
    synthetic,
    selection,
    configuration,
    compositions = list(),
    seed = NULL
) {

    method = configuration$method

    requested = selection$anonymise

    diagnostics = .anon_public_missingness_metadata(

        requested = requested,

        method = method

    )

    if (identical(method, "none")) {

        diagnostics$status = "disabled"

        diagnostics$method_used = "none"

        return(

            list(

                data = synthetic,

                diagnostics = diagnostics

            )

        )

    }

    if (
        !is.data.frame(synthetic) ||
        nrow(synthetic) == 0L ||
        ncol(synthetic) == 0L
    ) {

        diagnostics$status = "unavailable"

        return(

            list(

                data = synthetic,

                diagnostics = diagnostics

            )

        )

    }

    variables = intersect(

        requested,

        names(synthetic)

    )

    original = original[

        ,

        variables,

        drop = FALSE

    ]

    before = synthetic[

        ,

        variables,

        drop = FALSE

    ]

    diagnostics$evaluated = variables

    diagnostics$omitted = setdiff(

        requested,

        variables

    )

    diagnostics$predictors = configuration$predictors

    groups = .anon_public_missingness_groups(

        compositions = compositions,

        variables = variables

    )

    diagnostics$composition_groups = names(groups)

    required_predictors = unique(

        unlist(

            configuration$predictors,

            use.names = FALSE

        )

    )

    if (
        !all(names(configuration$predictors) %in% variables) ||
        !all(required_predictors %in% variables)
    ) {

        diagnostics$status = "failed"

        diagnostics$error_class =

            "unavailable_missingness_predictors"

        return(

            list(

                data = NULL,

                diagnostics = diagnostics

            )

        )

    }

    initial = .anon_public_missingness_variables(

        original = original,

        before = before,

        after = before

    )

    diagnostics$variables = initial

    # Existing partially missing synthetic columns cannot
    # safely receive an additional missingness mask without
    # first establishing the intended missingness semantics.

    preexisting_partial =

        initial$before_missing_rate > 0 &

        initial$before_missing_rate < 1

    required = any(

        initial$original_missing_rate > 0 &

        initial$original_missing_rate < 1

    ) ||

        any(

            initial$original_missing_rate == 1 &

            initial$before_missing_rate != 1

        )

    if (length(groups) > 0L) {

        required = required ||

            !.anon_validate_public_missingness_output(

                before = before,

                after = before,

                groups = groups

            )

    }

    if (!required) {

        diagnostics$status = "not_required"

        diagnostics$complete =

            length(diagnostics$omitted) == 0L

        diagnostics$composition_alignment_verified =

            .anon_validate_public_missingness_output(

                before = before,

                after = before,

                groups = groups

            )

        return(

            list(

                data = synthetic,

                diagnostics = diagnostics

            )

        )

    }

    if (any(preexisting_partial)) {

        diagnostics$status = "failed"

        diagnostics$error_class =

            "preexisting_partial_missingness"

        return(

            list(

                data = NULL,

                diagnostics = diagnostics

            )

        )

    }

    execution = tryCatch(

        .anon_generate_missingness_complete(

            original = original,

            synthetic = before,

            variables = variables,

            method = method,

            predictors = configuration$predictors,

            groups = groups,

            seed = seed

        ),

        error = function(error) {

            list(

                execution_error = TRUE,

                error_class = class(error)[1L]

            )

        }

    )

    if (isTRUE(execution$execution_error)) {

        diagnostics$status = "failed"

        diagnostics$error_class = execution$error_class

        return(

            list(

                data = NULL,

                diagnostics = diagnostics

            )

        )

    }

    after = execution$data

    valid = .anon_validate_public_missingness_output(

        before = before,

        after = after,

        groups = groups

    )

    if (!isTRUE(valid)) {

        diagnostics$status = "failed"

        diagnostics$error_class =

            "invalid_missingness_output"

        return(

            list(

                data = NULL,

                diagnostics = diagnostics

            )

        )

    }

    diagnostics$variables =

        .anon_public_missingness_variables(

            original = original,

            before = before,

            after = after

        )

    entirely_missing =

        diagnostics$variables$original_missing_rate == 1

    if (
        any(

            entirely_missing &

            !diagnostics$variables$entirely_missing_preserved

        )
    ) {

        diagnostics$status = "failed"

        diagnostics$error_class =

            "entirely_missing_variable_not_preserved"

        return(

            list(

                data = NULL,

                diagnostics = diagnostics

            )

        )

    }

    for (variable in variables) {

        synthetic[[variable]] = after[[variable]]

    }

    method_used = execution$method_used

    if (is.null(method_used)) {

        method_used = execution$generation$method_used

    }

    if (
        is.character(method_used) &&
        length(method_used) == 1L &&
        !is.na(method_used) &&
        method_used %in% c(
            "independent",
            "joint",
            "conditional"
        )
    ) {

        diagnostics$method_used = method_used

    }

    diagnostics$fallback =

        isTRUE(execution$fallback) ||

        (
            !is.na(diagnostics$method_used) &&

            !identical(

                method,

                diagnostics$method_used

            )
        )

    if (diagnostics$fallback) {

        diagnostics$fallback_reason =

            "missingness_engine_fallback"

    }

    diagnostics$status = if (

        length(diagnostics$omitted) == 0L

    ) {

        "generated"

    } else {

        "partially_generated"

    }

    diagnostics$performed = TRUE

    diagnostics$complete =

        length(diagnostics$omitted) == 0L

    diagnostics$model_fitted =

        isTRUE(execution$generation$model_fitted)

    diagnostics$missingness_generated = any(

        diagnostics$variables$missingness_added > 0L

    )

    diagnostics$composition_alignment_verified = TRUE

    list(

        data = synthetic,

        diagnostics = diagnostics

    )
}


###### 21.8. Missingness Generation Integration ####

.anon_integrate_public_missingness = function(
    result,
    original,
    selection,
    configuration,
    compositions = list(),
    seed = NULL
) {

    execution = .anon_execute_public_missingness(

        original = original,

        synthetic = result$data,

        selection = selection,

        configuration = configuration,

        compositions = compositions,

        seed = seed

    )

    diagnostics = execution$diagnostics

    result["data"] = list(execution$data)

    if (identical(diagnostics$status, "failed")) {

        result$generation$status = "failed"

        result$generation$diagnostics$engine_status = "failed"

    }

    result$generation$missingness$performed =

        diagnostics$performed

    result$generation$missingness$status =

        diagnostics$status

    result$generation$missingness$model_fitted =

        diagnostics$model_fitted

    result$generation$missingness$missingness_generated =

        diagnostics$missingness_generated

    result$generation$missing_generation$performed =

        diagnostics$performed

    result$generation$missing_generation$status =

        diagnostics$status

    result$generation$missing_generation$model_fitted =

        diagnostics$model_fitted

    result$generation$missing_generation$missingness_generated =

        diagnostics$missingness_generated

    result$generation$missing_generation$diagnostics =

        diagnostics

    result$generation$diagnostics$missingness_generated =

        diagnostics$missingness_generated

    result$generation$diagnostics$missing_generation =

        diagnostics

    if (is.list(result$generation$multivariate)) {

        result$generation$multivariate$missingness_generated =

            diagnostics$missingness_generated

    }

    result
}


#### 22. Public Structural Constraints ####


###### 22.1. Public Constraint Configuration ####

.anon_public_constraint_configuration = function(
    data,
    selection,
    constraints = NULL,
    rules = list(),
    config = list(),
    compositions = list(),
    totals = 1
) {

    if (is.null(constraints)) {

        constraints = list()

    }

    if (is.null(rules)) {

        rules = list()

    }

    if (
        !is.list(config) ||
        (
            length(config) > 0L &&
            (
                is.null(names(config)) ||
                anyNA(names(config)) ||
                any(!nzchar(names(config))) ||
                anyDuplicated(names(config)) > 0L
            )
        )
    ) {

        .anon_error(

            message = "Invalid public constraint configuration.",

            code = "ANON-G013"

        )

    }

    allowed = c(

        "max_batches",

        "batch_factor",

        "tolerance",

        "missing",

        "on_failure"

    )

    if (any(!names(config) %in% allowed)) {

        .anon_error(

            message = "Unsupported public constraint configuration argument.",

            code = "ANON-G013"

        )

    }

    on_failure = config$on_failure

    if (is.null(on_failure)) {

        on_failure = "error"

    }

    if (
        !is.character(on_failure) ||
        length(on_failure) != 1L ||
        is.na(on_failure) ||
        !on_failure %in% c(
            "error",
            "failed"
        )
    ) {

        .anon_error(

            message = "Unsupported public constraint failure behaviour.",

            code = "ANON-G013"

        )

    }

    config$on_failure = "partial"

    engine_config = do.call(

        .anon_constraints_config,

        config

    )

    requested =

        length(constraints) > 0L ||

        length(rules) > 0L

    if (
        requested &&
        length(compositions) > 0L
    ) {

        for (group in names(compositions)) {

            total = if (

                is.numeric(totals) &&

                length(totals) == 1L

            ) {

                totals

            } else {

                totals[[group]]

            }

            name = paste0(

                "composition:",

                group

            )

            if (name %in% names(rules)) {

                .anon_error(

                    message = "Duplicate compositional constraint name.",

                    code = "ANON-G013"

                )

            }

            rules[[name]] = list(

                type = "sum",

                components = compositions[[group]],

                total = total,

                repair = FALSE,

                tolerance = engine_config$tolerance

            )

        }

    }

    if (requested) {

        valid = tryCatch(

            {

                .anon_constraints_validate_specification(

                    data = data[
                        ,
                        selection$output,
                        drop = FALSE
                    ],

                    constraints = constraints,

                    rules = rules

                )

                TRUE

            },

            error = function(error) {

                FALSE

            }

        )

        if (!isTRUE(valid)) {

            .anon_error(

                message = "Invalid public structural constraint specification.",

                code = "ANON-G013"

            )

        }

        for (rule in rules) {

            if (isTRUE(rule$repair)) {

                if (
                    is.null(rule$target) ||
                    !rule$target %in% selection$anonymise
                ) {

                    .anon_error(

                        message = paste(

                            "Constraint repair targets must belong",

                            "to the statistically synthetic component."

                        ),

                        code = "ANON-G013"

                    )

                }

            }

        }

    }

    list(

        requested = requested,

        constraints = constraints,

        rules = rules,

        config = engine_config,

        on_failure = on_failure

    )
}


###### 22.2. Public Constraint Metadata ####

.anon_public_constraint_metadata = function(
    configuration
) {

    list(

        requested = configuration$requested,

        status = if (configuration$requested) {

            "unavailable"

        } else {

            "not_requested"

        },

        performed = FALSE,

        complete = FALSE,

        constraints_validated = configuration$requested,

        violations_assessed = FALSE,

        deterministic_repair_performed = FALSE,

        rejection_performed = FALSE,

        regeneration_performed = FALSE,

        final_assessed = FALSE,

        constraints_satisfied = FALSE,

        accepted_under_policy = FALSE,

        unknown_checks = 0L,

        violated_checks = 0L,

        n_cell_repairs = 0L,

        n_candidates_rejected = 0L,

        preserved_components_protected = TRUE,

        missingness_reassessed = FALSE,

        before = NULL,

        after_repair = NULL,

        final = NULL,

        attempts = NULL,

        error_class = NULL,

        candidate_diagnostics_scope = NULL,

        row_matching_information_retained = FALSE,

        original_records_retained = FALSE,

        fitted_models_retained = FALSE,

        local_only = TRUE

    )
}


###### 22.3. Public Constraint Assessment Summary ####

.anon_public_constraint_summary = function(
    assessment
) {

    if (is.null(assessment)) {

        return(NULL)

    }

    list(

        status = assessment$status,

        satisfied = assessment$satisfied,

        summary = assessment$summary,

        counts = assessment$counts,

        n_violated = sum(

            assessment$summary$n_violated

        ),

        n_unknown = sum(

            assessment$summary$n_unknown

        ),

        complete =

            sum(assessment$summary$n_unknown) == 0L

    )
}


###### 22.4. Constraint Assessment Dataset ####

.anon_public_constraint_dataset = function(
    synthetic,
    selection,
    preservation = NULL,
    transformation = NULL
) {

    if (
        !is.data.frame(synthetic) ||
        nrow(synthetic) == 0L
    ) {

        return(NULL)

    }

    columns = as.list(synthetic)

    if (!is.null(preservation)) {

        columns = c(

            columns,

            preservation$data

        )

    }

    if (!is.null(transformation)) {

        columns = c(

            columns,

            transformation$data

        )

    }

    if (
        anyDuplicated(names(columns)) > 0L ||
        any(lengths(columns) != nrow(synthetic))
    ) {

        .anon_error(

            message = "Invalid constraint assessment component structure.",

            code = "ANON-G014"

        )

    }

    returned = selection$output[

        selection$output %in% names(columns)

    ]

    structure(

        columns[returned],

        class = "data.frame",

        row.names = c(

            NA_integer_,

            -as.integer(nrow(synthetic))

        )

    )
}


###### 22.5. Constraint Repair Protection ####

.anon_validate_public_constraint_repair = function(
    before,
    after,
    synthetic
) {

    if (
        !is.data.frame(before) ||
        !is.data.frame(after) ||
        !identical(names(before), names(after)) ||
        nrow(before) != nrow(after)
    ) {

        return(FALSE)

    }

    for (variable in names(before)) {

        previous = before[[variable]]

        current = after[[variable]]

        if (
            !identical(class(previous), class(current)) ||
            !identical(typeof(previous), typeof(current))
        ) {

            return(FALSE)

        }

        if (is.factor(previous)) {

            if (
                !identical(

                    levels(previous),

                    levels(current)

                )
            ) {

                return(FALSE)

            }

        }

        if (!variable %in% synthetic) {

            if (!identical(previous, current)) {

                return(FALSE)

            }

        }

        if (
            !identical(

                is.na(previous),

                is.na(current)

            )
        ) {

            return(FALSE)

        }

    }

    TRUE
}


###### 22.6. Public Constraint Failure Handling ####

.anon_public_constraint_failure = function(
    result,
    diagnostics,
    configuration,
    reason
) {

    diagnostics$status = "failed"

    diagnostics$complete = FALSE

    diagnostics$constraints_satisfied = FALSE

    diagnostics$accepted_under_policy = FALSE

    diagnostics$error_class = reason

    if (identical(configuration$on_failure, "error")) {

        .anon_error(

            message = paste(

                "Public structural constraint enforcement failed:",

                reason

            ),

            code = "ANON-G014"

        )

    }

    result["data"] = list(NULL)

    result$generation$status = "failed"

    result$generation$diagnostics$engine_status = "failed"

    result$generation$diagnostics$constraint_generation =

        diagnostics

    result
}


###### 22.7. Constraint-Based Public Regeneration ####

.anon_regenerate_public_constraints = function(
    result,
    original,
    arguments,
    selection,
    configuration,
    types = NULL,
    compositions = list(),
    totals = 1
) {

    initial = result$data

    initial_used = FALSE

    original_classes = lapply(

        initial,

        class

    )

    original_storage = vapply(

        initial,

        typeof,

        character(1)

    )

    generator = function(batch_n) {

        if (
            !initial_used &&
            nrow(initial) == batch_n
        ) {

            initial_used <<- TRUE

            return(initial)

        }

        batch_arguments = arguments

        batch_arguments$n = batch_n

        batch_arguments$seed = NULL

        batch_arguments["constraints"] = list(NULL)

        candidate = .anon_execute_public_generation_core(

            data = original,

            arguments = batch_arguments,

            selection = selection,

            types = types,

            compositions = compositions,

            totals = totals

        )

        generated = candidate$data

        if (
            !is.data.frame(generated) ||
            nrow(generated) != batch_n ||
            !identical(names(generated), names(initial)) ||
            !identical(

                lapply(generated, class),

                original_classes

            ) ||
            !identical(

                vapply(generated, typeof, character(1)),

                original_storage

            )
        ) {

            stop(

                "Invalid public constraint regeneration batch.",

                call. = FALSE

            )

        }

        generated

    }

    regenerated = .anon_enforce_constraints(

        generator = generator,

        n = arguments$n,

        constraints = configuration$constraints,

        rules = configuration$rules,

        config = configuration$config

    )

    regenerated
}


###### 22.8. Public Constraint Enforcement ####

.anon_integrate_public_constraints = function(
    result,
    original,
    arguments,
    selection,
    configuration,
    preservation = NULL,
    transformation = NULL,
    types = NULL,
    compositions = list(),
    totals = 1
) {

    diagnostics = .anon_public_constraint_metadata(

        configuration

    )

    result$generation$diagnostics$constraint_generation =

        diagnostics

    if (
        !configuration$requested ||
        !is.data.frame(result$data) ||
        nrow(result$data) == 0L
    ) {

        return(result)

    }

    candidate = .anon_public_constraint_dataset(

        synthetic = result$data,

        selection = selection,

        preservation = preservation,

        transformation = transformation

    )

    repair = tryCatch(

        .anon_repair_constraints(

            data = candidate,

            constraints = configuration$constraints,

            rules = configuration$rules,

            config = configuration$config

        ),

        error = function(error) {

            NULL

        }

    )

    if (is.null(repair)) {

        return(

            .anon_public_constraint_failure(

                result = result,

                diagnostics = diagnostics,

                configuration = configuration,

                reason = "constraint_assessment_unavailable"

            )

        )

    }

    diagnostics$performed = TRUE

    diagnostics$violations_assessed = TRUE

    diagnostics$before =

        .anon_public_constraint_summary(

            repair$before

        )

    diagnostics$after_repair =

        .anon_public_constraint_summary(

            repair$after

        )

    diagnostics$n_cell_repairs =

        repair$n_cell_repairs

    diagnostics$deterministic_repair_performed =

        repair$n_cell_repairs > 0L

    valid = .anon_validate_public_constraint_repair(

        before = candidate,

        after = repair$data,

        synthetic = names(result$data)

    )

    if (!isTRUE(valid)) {

        return(

            .anon_public_constraint_failure(

                result = result,

                diagnostics = diagnostics,

                configuration = configuration,

                reason = "invalid_constraint_repair_structure"

            )

        )

    }

    if (isTRUE(repair$after$satisfied)) {

        result$data = repair$data[

            ,

            names(result$data),

            drop = FALSE

        ]

    } else {

        if (
            length(selection$preserve) > 0L ||
            length(selection$transform) > 0L
        ) {

            return(

                .anon_public_constraint_failure(

                    result = result,

                    diagnostics = diagnostics,

                    configuration = configuration,

                    reason = "selective_component_constraints_unsatisfied"

                )

            )

        }

        regenerated = tryCatch(

            .anon_regenerate_public_constraints(

                result = result,

                original = original,

                arguments = arguments,

                selection = selection,

                configuration = configuration,

                types = types,

                compositions = compositions,

                totals = totals

            ),

            error = function(error) {

                NULL

            }

        )

        if (is.null(regenerated)) {

            return(

                .anon_public_constraint_failure(

                    result = result,

                    diagnostics = diagnostics,

                    configuration = configuration,

                    reason = "constraint_regeneration_failed"

                )

            )

        }

        diagnostics$attempts = regenerated$attempts

        diagnostics$n_candidates_rejected =

            regenerated$counts$n_candidates_rejected

        diagnostics$rejection_performed =

            diagnostics$n_candidates_rejected > 0L

        diagnostics$regeneration_performed = TRUE

        diagnostics$candidate_diagnostics_scope =

            "initial_candidate_generation"

        if (
            !is.data.frame(regenerated$data) ||
            nrow(regenerated$data) != arguments$n ||
            !identical(

                names(regenerated$data),

                names(result$data)

            ) ||
            !identical(

                lapply(regenerated$data, class),

                lapply(result$data, class)

            ) ||
            !identical(

                vapply(regenerated$data, typeof, character(1)),

                vapply(result$data, typeof, character(1))

            )
        ) {

            return(

                .anon_public_constraint_failure(

                    result = result,

                    diagnostics = diagnostics,

                    configuration = configuration,

                    reason = "insufficient_valid_constraint_observations"

                )

            )

        }

        diagnostics$n_cell_repairs =

            diagnostics$n_cell_repairs +

            sum(regenerated$attempts$n_cell_repairs)

        diagnostics$deterministic_repair_performed =

            diagnostics$n_cell_repairs > 0L

        result$data = regenerated$data

    }

    diagnostics$status = "enforced"

    result$generation$diagnostics$constraint_generation =

        diagnostics

    result
}


###### 22.9. Final Public Constraint Reassessment ####

.anon_reassess_public_constraints = function(
    result,
    selection,
    configuration,
    preservation = NULL,
    transformation = NULL
) {

    diagnostics =

        result$generation$diagnostics$constraint_generation

    if (is.null(diagnostics)) {

        diagnostics = .anon_public_constraint_metadata(

            configuration

        )

    }

    if (
        configuration$requested &&
        is.data.frame(result$data) &&
        nrow(result$data) > 0L
    ) {

        candidate = .anon_public_constraint_dataset(

            synthetic = result$data,

            selection = selection,

            preservation = preservation,

            transformation = transformation

        )

        assessment = tryCatch(

            .anon_check_constraints(

                data = candidate,

                constraints = configuration$constraints,

                rules = configuration$rules,

                config = configuration$config

            ),

            error = function(error) {

                NULL

            }

        )

        if (is.null(assessment)) {

            return(

                .anon_public_constraint_failure(

                    result = result,

                    diagnostics = diagnostics,

                    configuration = configuration,

                    reason = "final_constraint_assessment_unavailable"

                )

            )

        }

        diagnostics$final =

            .anon_public_constraint_summary(

                assessment

            )

        diagnostics$final_assessed = TRUE

        diagnostics$missingness_reassessed = TRUE

        diagnostics$unknown_checks =

            diagnostics$final$n_unknown

        diagnostics$violated_checks =

            diagnostics$final$n_violated

        diagnostics$accepted_under_policy =

            isTRUE(assessment$satisfied)

        diagnostics$complete =

            isTRUE(diagnostics$final$complete)

        diagnostics$constraints_satisfied =

            isTRUE(assessment$satisfied) &&

            diagnostics$complete

        if (!isTRUE(assessment$satisfied)) {

            return(

                .anon_public_constraint_failure(

                    result = result,

                    diagnostics = diagnostics,

                    configuration = configuration,

                    reason = "final_constraints_unsatisfied"

                )

            )

        }

        diagnostics$status = if (diagnostics$complete) {

            "satisfied"

        } else {

            "partially_assessed"

        }

    }

    result$generation$diagnostics$constraint_generation =

        diagnostics

    result
}


###### 22.10. Public Constraint Generation Metadata ####

.anon_update_public_constraint_generation = function(
    result
) {

    diagnostics =

        result$generation$diagnostics$constraint_generation

    result$generation$constraints$performed =

        diagnostics$performed

    result$generation$constraints$status =

        diagnostics$status

    result$generation$constraints$constraints_validated =

        diagnostics$constraints_validated

    result$generation$constraints$violations_assessed =

        diagnostics$violations_assessed

    result$generation$constraints$deterministic_repair_performed =

        diagnostics$deterministic_repair_performed

    result$generation$constraints$rejection_performed =

        diagnostics$rejection_performed

    result$generation$constraints$regeneration_performed =

        diagnostics$regeneration_performed

    result$generation$constraints$constraints_satisfied =

        diagnostics$constraints_satisfied

    result$generation$diagnostics$constraints_enforced =

        diagnostics$performed &&

        diagnostics$accepted_under_policy

    result$generation$missing_generation$constraints_reassessed =

        diagnostics$missingness_reassessed

    result
}


#### 23. Final Public Dataset Structure Validation ####


###### 23.1. Final Variable Structure Validation ####

.anon_validate_public_final_column = function(
    values,
    reference,
    action,
    type = NULL,
    expected = NULL,
    replacement_method = NULL
) {

    storage_preserved = identical(

        typeof(values),

        typeof(reference)

    )

    class_preserved = identical(

        class(values),

        class(reference)

    )

    class_compatible = class_preserved

    levels_preserved = NA

    logical_preserved = NA

    identifiers_unique = NA

    replacement_collision_free = NA

    component_verified = NA

    semantics_valid = TRUE

    entirely_missing_preserved = NA

    if (
        !is.atomic(values) ||
        !is.null(dim(values))
    ) {

        semantics_valid = FALSE

    }

    if (is.factor(reference)) {

        levels_preserved =

            is.factor(values) &&

            identical(

                levels(values),

                levels(reference)

            )

    }

    if (is.logical(reference)) {

        logical_preserved = is.logical(values)

    }

    if (identical(action, "synthetic")) {

        if (
            is.numeric(reference) &&
            !is.object(reference)
        ) {

            class_compatible =

                is.numeric(values) &&

                !is.object(values)

        }

        if (is.factor(reference)) {

            semantics_valid =

                semantics_valid &&

                isTRUE(levels_preserved) &&

                identical(

                    is.ordered(values),

                    is.ordered(reference)

                )

        }

        if (is.logical(reference)) {

            semantics_valid =

                semantics_valid &&

                isTRUE(logical_preserved)

        }

        if (
            is.character(reference) &&
            !is.object(reference)
        ) {

            semantics_valid =

                semantics_valid &&

                is.character(values) &&

                all(

                    values[!is.na(values)] %in%

                    reference[!is.na(reference)]

                )

        }

        if (
            is.numeric(values) ||
            inherits(
                values,
                c("Date", "POSIXct", "difftime")
            )
        ) {

            observed = as.numeric(

                values[!is.na(values)]

            )

            semantics_valid =

                semantics_valid &&

                all(is.finite(observed))

            if (
                !is.null(type) &&
                type %in% c("discrete", "count")
            ) {

                semantics_valid =

                    semantics_valid &&

                    all(

                        abs(observed - round(observed)) <= 1e-8

                    )

            }

            if (identical(type, "count")) {

                semantics_valid =

                    semantics_valid &&

                    all(observed >= 0)

            }

            if (identical(type, "proportion")) {

                semantics_valid =

                    semantics_valid &&

                    all(

                        observed >= 0 &

                        observed <= 1

                    )

            }

            if (
                identical(type, "binary") &&
                is.numeric(reference)
            ) {

                semantics_valid =

                    semantics_valid &&

                    all(

                        observed %in%

                        reference[!is.na(reference)]

                    )

            }

        }

        if (inherits(reference, "POSIXct")) {

            timezone = attr(reference, "tzone")

            if (
                !is.null(timezone) &&
                length(timezone) > 0L &&
                any(nzchar(timezone))
            ) {

                semantics_valid =

                    semantics_valid &&

                    identical(

                        attr(values, "tzone"),

                        timezone

                    )

            }

        }

        if (inherits(reference, "difftime")) {

            semantics_valid =

                semantics_valid &&

                identical(

                    attr(values, "units"),

                    attr(reference, "units")

                )

        }

        if (all(is.na(reference))) {

            entirely_missing_preserved = all(

                is.na(values)

            )

            semantics_valid =

                semantics_valid &&

                entirely_missing_preserved

        }

    } else if (

        action %in% c("preserved", "transformed")

    ) {

        component_verified =

            !is.null(expected) &&

            identical(values, expected)

        semantics_valid =

            semantics_valid &&

            isTRUE(component_verified)

        if (identical(action, "preserved")) {

            semantics_valid =

                semantics_valid &&

                storage_preserved &&

                class_preserved

        }

    } else if (identical(action, "replaced")) {

        class_compatible =

            is.character(values) &&

            !is.object(values)

        component_verified =

            !is.null(expected) &&

            identical(values, expected)

        original =

            .anon_public_replacement_reference(

                reference

            )

        replacement_collision_free =

            !any(values %in% original)

        semantics_valid =

            semantics_valid &&

            !anyNA(values) &&

            isTRUE(component_verified) &&

            replacement_collision_free

        if (
            identical(replacement_method, "synthetic_id")
        ) {

            identifiers_unique =

                anyDuplicated(values) == 0L

            semantics_valid =

                semantics_valid &&

                identifiers_unique

        } else if (

            identical(replacement_method, "text_placeholder")

        ) {

            semantics_valid =

                semantics_valid &&

                length(unique(values)) == 1L

        } else {

            semantics_valid = FALSE

        }

    } else {

        semantics_valid = FALSE

    }

    list(

        valid =

            isTRUE(class_compatible) &&

            isTRUE(semantics_valid),

        class_preserved = class_preserved,

        class_compatible = class_compatible,

        storage_preserved = storage_preserved,

        levels_preserved = levels_preserved,

        logical_preserved = logical_preserved,

        semantics_valid = semantics_valid,

        entirely_missing_preserved =

            entirely_missing_preserved,

        component_verified = component_verified,

        replacement_collision_free =

            replacement_collision_free,

        identifiers_unique = identifiers_unique

    )
}


###### 23.2. Final Compositional Structure Validation ####

.anon_public_final_compositions = function(
    data,
    compositions = list(),
    totals = 1,
    tolerance = 1e-8
) {

    diagnostics = data.frame(

        group = character(0),

        status = character(0),

        valid = logical(0),

        n_evaluated = integer(0),

        n_entirely_missing = integer(0),

        n_partially_missing = integer(0),

        n_violated = integer(0),

        totals_verified = logical(0),

        stringsAsFactors = FALSE

    )

    if (length(compositions) == 0L) {

        return(diagnostics)

    }

    for (group in names(compositions)) {

        components = compositions[[group]]

        returned = intersect(

            components,

            names(data)

        )

        status = "unavailable"

        valid = TRUE

        n_evaluated = 0L

        n_entirely_missing = 0L

        n_partially_missing = 0L

        n_violated = 0L

        totals_verified = FALSE

        if (
            length(returned) > 0L &&
            length(returned) != length(components)
        ) {

            status = "incomplete"

            valid = FALSE

        }

        if (length(returned) == length(components)) {

            total = if (

                is.numeric(totals) &&

                length(totals) == 1L

            ) {

                totals

            } else {

                totals[[group]]

            }

            values = data[

                ,

                components,

                drop = FALSE

            ]

            numeric_components = all(

                vapply(

                    values,

                    function(column) {

                        is.numeric(column) &&

                        !is.object(column)

                    },

                    logical(1)

                )

            )

            valid_total =

                is.numeric(total) &&

                length(total) == 1L &&

                is.finite(total) &&

                total > 0

            if (
                !numeric_components ||
                !valid_total
            ) {

                valid = FALSE

                status = "invalid"

            } else {

                matrix_values = as.matrix(values)

                missing = rowSums(

                    is.na(matrix_values)

                )

                entirely_missing =

                    missing == length(components)

                partially_missing =

                    missing > 0L &

                    missing < length(components)

                evaluated = missing == 0L

                n_evaluated = sum(evaluated)

                n_entirely_missing = sum(entirely_missing)

                n_partially_missing = sum(partially_missing)

                observed = matrix_values[

                    evaluated,

                    ,

                    drop = FALSE

                ]

                correct_totals =

                    abs(

                        rowSums(observed) - total

                    ) <= tolerance * max(1, abs(total))

                valid_rows =

                    correct_totals &

                    rowSums(

                        !is.finite(observed) |

                        observed < 0

                    ) == 0L

                n_violated = sum(

                    !valid_rows

                )

                valid =

                    n_partially_missing == 0L &&

                    n_violated == 0L

                totals_verified =

                    n_evaluated > 0L &&

                    valid

                status = if (!valid) {

                    "invalid"

                } else if (n_evaluated == 0L) {

                    "entirely_missing"

                } else {

                    "validated"

                }

            }

        }

        diagnostics = rbind(

            diagnostics,

            data.frame(

                group = group,

                status = status,

                valid = valid,

                n_evaluated = n_evaluated,

                n_entirely_missing = n_entirely_missing,

                n_partially_missing = n_partially_missing,

                n_violated = n_violated,

                totals_verified = totals_verified,

                stringsAsFactors = FALSE

            )

        )

    }

    diagnostics
}


###### 23.3. Final Structure Metadata ####

.anon_public_final_structure_metadata = function(
    requested,
    n,
    status = "unavailable"
) {

    list(

        status = status,

        performed = FALSE,

        available = FALSE,

        valid = FALSE,

        complete = FALSE,

        requested = requested,

        returned = character(0),

        omitted = requested,

        n_requested = as.integer(n),

        n_returned = 0L,

        p_requested = length(requested),

        p_returned = 0L,

        sample_size_valid = FALSE,

        column_order_valid = FALSE,

        unique_column_names = FALSE,

        row_names_valid = FALSE,

        selection_valid = FALSE,

        variable_structure_valid = FALSE,

        excluded_protection_satisfied = FALSE,

        preserved_components_verified = FALSE,

        transformed_components_verified = FALSE,

        replaced_components_verified = FALSE,

        compositional_structure_valid = FALSE,

        constraint_policy_satisfied = FALSE,

        constraint_assessment_complete = FALSE,

        generation_status_consistent = FALSE,

        source_indices_retained = FALSE,

        fitted_models_retained = FALSE,

        local_only = TRUE,

        variables = data.frame(

            variable = character(0),

            action = character(0),

            type = character(0),

            valid = logical(0),

            class_preserved = logical(0),

            class_compatible = logical(0),

            storage_preserved = logical(0),

            levels_preserved = logical(0),

            logical_preserved = logical(0),

            semantics_valid = logical(0),

            entirely_missing_preserved = logical(0),

            component_verified = logical(0),

            replacement_collision_free = logical(0),

            identifiers_unique = logical(0),

            stringsAsFactors = FALSE

        ),

        compositions = NULL

    )
}


###### 23.4. Final Selection Structure Validation ####

.anon_validate_public_final_selection = function(
    data,
    selection,
    diagnostics
) {

    returned = names(data)

    components = c(

        diagnostics$synthetic,

        diagnostics$preserved,

        diagnostics$transformed

    )

    valid =

        identical(

            returned,

            diagnostics$returned

        ) &&

        anyDuplicated(components) == 0L &&

        setequal(components, returned) &&

        all(

            diagnostics$synthetic %in%

                selection$anonymise

        ) &&

        all(

            diagnostics$preserved %in%

                selection$preserve

        ) &&

        all(

            diagnostics$transformed %in%

                selection$transform

        ) &&

        all(

            diagnostics$replaced %in%

                diagnostics$transformed

        ) &&

        identical(

            diagnostics$omitted,

            setdiff(selection$output, returned)

        ) &&

        diagnostics$p_returned == ncol(data) &&

        diagnostics$n_returned == nrow(data) &&

        diagnostics$p_synthetic ==

            length(diagnostics$synthetic) &&

        diagnostics$p_preserved ==

            length(diagnostics$preserved) &&

        diagnostics$p_transformed ==

            length(diagnostics$transformed) &&

        diagnostics$p_replaced ==

            length(diagnostics$replaced)

    isTRUE(valid)
}


###### 23.5. Final Variable Structure Assessment ####

.anon_assess_public_final_variables = function(
    data,
    original,
    selection,
    diagnostics,
    types = NULL,
    preservation = NULL,
    transformation = NULL
) {

    type_information = .anon_detect_types(

        data = original,

        types = types

    )$types

    results = list()

    for (variable in names(data)) {

        position = match(

            variable,

            type_information$variable

        )

        type = type_information$type[position]

        if (is.na(type)) {

            type = "unknown"

        }

        action = if (

            variable %in% diagnostics$replaced

        ) {

            "replaced"

        } else if (

            variable %in% diagnostics$transformed

        ) {

            "transformed"

        } else if (

            variable %in% diagnostics$preserved

        ) {

            "preserved"

        } else if (

            variable %in% diagnostics$synthetic

        ) {

            "synthetic"

        } else {

            "unknown"

        }

        expected = NULL

        replacement_method = NULL

        if (identical(action, "preserved")) {

            expected = preservation$data[[variable]]

        }

        if (
            action %in% c(
                "transformed",
                "replaced"
            )
        ) {

            expected = transformation$data[[variable]]

        }

        if (identical(action, "replaced")) {

            replacement_method =

                selection$transforms[[variable]]$method

        }

        assessment = .anon_validate_public_final_column(

            values = data[[variable]],

            reference = original[[variable]],

            action = action,

            type = type,

            expected = expected,

            replacement_method = replacement_method

        )

        protected =

            identical(type, "identifier") ||

            isTRUE(

                type_information$potential_identifier[position]

            )

        if (
            protected &&
            action %in% c(
                "synthetic",
                "preserved",
                "transformed"
            )
        ) {

            assessment$valid = FALSE

            assessment$semantics_valid = FALSE

        }

        results[[variable]] = data.frame(

            variable = variable,

            action = action,

            type = type,

            valid = assessment$valid,

            class_preserved = assessment$class_preserved,

            class_compatible = assessment$class_compatible,

            storage_preserved = assessment$storage_preserved,

            levels_preserved = assessment$levels_preserved,

            logical_preserved = assessment$logical_preserved,

            semantics_valid = assessment$semantics_valid,

            entirely_missing_preserved =

                assessment$entirely_missing_preserved,

            component_verified =

                assessment$component_verified,

            replacement_collision_free =

                assessment$replacement_collision_free,

            identifiers_unique =

                assessment$identifiers_unique,

            stringsAsFactors = FALSE

        )

    }

    output = do.call(

        rbind,

        results

    )

    rownames(output) = NULL

    output
}


###### 23.6. Complete Final Structure Assessment ####

.anon_assess_public_final_structure = function(
    data,
    original,
    selection,
    generation,
    n,
    types = NULL,
    compositions = list(),
    totals = 1,
    preservation = NULL,
    transformation = NULL
) {

    diagnostics = .anon_public_final_structure_metadata(

        requested = selection$output,

        n = n

    )

    status = generation$status

    if (is.null(data)) {

        diagnostics$generation_status_consistent =

            status %in% c(
                "not_generated",
                "failed"
            )

        return(diagnostics)

    }

    diagnostics$performed = TRUE

    diagnostics$available = TRUE

    if (
        !is.data.frame(data) ||
        nrow(data) == 0L ||
        ncol(data) == 0L
    ) {

        diagnostics$status = "invalid"

        return(diagnostics)

    }

    diagnostics$returned = names(data)

    diagnostics$omitted = setdiff(

        selection$output,

        names(data)

    )

    diagnostics$n_returned = as.integer(nrow(data))

    diagnostics$p_returned = ncol(data)

    diagnostics$sample_size_valid =

        nrow(data) == n &&

        generation$n_generated == nrow(data)

    diagnostics$column_order_valid = identical(

        names(data),

        selection$output[

            selection$output %in% names(data)

        ]

    )

    diagnostics$unique_column_names =

        anyDuplicated(names(data)) == 0L

    diagnostics$row_names_valid =

        identical(

            rownames(data),

            as.character(seq_len(nrow(data)))

        )

    diagnostics$excluded_protection_satisfied =

        !any(selection$exclude %in% names(data))

    selection_diagnostics =

        generation$diagnostics$selection_integration

    diagnostics$selection_valid =

        .anon_validate_public_final_selection(

            data = data,

            selection = selection,

            diagnostics = selection_diagnostics

        )

    if (
        !diagnostics$selection_valid ||
        !diagnostics$column_order_valid ||
        !diagnostics$unique_column_names ||
        !all(names(data) %in% names(original))
    ) {

        diagnostics$status = "invalid"

        return(diagnostics)

    }

    diagnostics$variables =

        .anon_assess_public_final_variables(

            data = data,

            original = original,

            selection = selection,

            diagnostics = selection_diagnostics,

            types = types,

            preservation = preservation,

            transformation = transformation

        )

    diagnostics$variable_structure_valid =

        all(diagnostics$variables$valid)

    preserved = diagnostics$variables$action == "preserved"

    transformed = diagnostics$variables$action == "transformed"

    replaced = diagnostics$variables$action == "replaced"

    diagnostics$preserved_components_verified =

        all(

            diagnostics$variables$component_verified[preserved]

            %in% TRUE

        )

    diagnostics$transformed_components_verified =

        all(

            diagnostics$variables$component_verified[transformed]

            %in% TRUE

        )

    diagnostics$replaced_components_verified =

        all(

            diagnostics$variables$valid[replaced]

        )

    diagnostics$compositions =

        .anon_public_final_compositions(

            data = data,

            compositions = compositions,

            totals = totals

        )

    diagnostics$compositional_structure_valid =

        all(diagnostics$compositions$valid)

    constraints =

        generation$diagnostics$constraint_generation

    if (isTRUE(constraints$requested)) {

        diagnostics$constraint_policy_satisfied =

            isTRUE(constraints$final_assessed) &&

            isTRUE(constraints$accepted_under_policy)

        diagnostics$constraint_assessment_complete =

            isTRUE(constraints$complete)

    } else {

        diagnostics$constraint_policy_satisfied = TRUE

    }

    output_complete =

        identical(names(data), selection$output) &&

        diagnostics$sample_size_valid

    diagnostics$generation_status_consistent =

        status %in% c(
            "generated",
            "partially_generated"
        ) &&

        (
            !identical(status, "generated") ||

            output_complete
        )

    diagnostics$valid = all(

        c(

            diagnostics$sample_size_valid,

            diagnostics$column_order_valid,

            diagnostics$unique_column_names,

            diagnostics$row_names_valid,

            diagnostics$selection_valid,

            diagnostics$variable_structure_valid,

            diagnostics$excluded_protection_satisfied,

            diagnostics$preserved_components_verified,

            diagnostics$transformed_components_verified,

            diagnostics$replaced_components_verified,

            diagnostics$compositional_structure_valid,

            diagnostics$constraint_policy_satisfied,

            diagnostics$generation_status_consistent

        )

    )

    diagnostics$complete =

        diagnostics$valid &&

        output_complete &&

        identical(status, "generated") &&

        isTRUE(selection_diagnostics$complete)

    diagnostics$status = if (!diagnostics$valid) {

        "invalid"

    } else if (diagnostics$complete) {

        "validated"

    } else {

        "partially_validated"

    }

    diagnostics
}


###### 23.7. Final Structure Validation Integration ####

.anon_integrate_public_final_structure = function(
    result,
    original,
    selection,
    n,
    types = NULL,
    compositions = list(),
    totals = 1,
    preservation = NULL,
    transformation = NULL
) {

    diagnostics = .anon_assess_public_final_structure(

        data = result$data,

        original = original,

        selection = selection,

        generation = result$generation,

        n = n,

        types = types,

        compositions = compositions,

        totals = totals,

        preservation = preservation,

        transformation = transformation

    )

    if (
        (
            diagnostics$available &&
            !isTRUE(diagnostics$valid)
        ) ||
        !isTRUE(diagnostics$generation_status_consistent)
    ) {

        .anon_error(

            message = "Final public dataset structure validation failed.",

            code = "ANON-G014"

        )

    }

    result$generation$diagnostics$final_structure =

        diagnostics

    result$generation$structure_validated =

        isTRUE(diagnostics$valid)

    result$generation$structure_complete =

        isTRUE(diagnostics$complete)

    result
}