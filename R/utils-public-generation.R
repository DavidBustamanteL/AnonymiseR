#### 1. Public Generation Validation ####

###### 1.1. Execution Configuration ####

.anon_validate_generation_execution = function(
    selection,
    methods,
    method,
    compositions
) {

    if (
        length(selection$preserve) > 0L ||
        length(selection$exclude) > 0L ||
        length(selection$transform) > 0L
    ) {

        .anon_error(
            message = paste0(
                "Selective anonymisation, preservation, ",
                "exclusion and transformation are not yet ",
                "integrated into public generation."
            ),
            code = "ANON-G013"
        )
    }

    if (length(selection$anonymise) == 0L) {

        .anon_error(
            message = paste0(
                "Public generation requires at least ",
                "one variable selected for anonymisation."
            ),
            code = "ANON-G013"
        )
    }

    if (length(methods) > 0L) {

        .anon_error(
            message = paste0(
                "Variable-specific statistical methods are ",
                "not yet integrated into public generation."
            ),
            code = "ANON-G013"
        )
    }

    if (!is.list(compositions)) {

        .anon_error(
            message = paste0(
                "Compositional variable specifications ",
                "must be supplied as a list."
            ),
            code = "ANON-G013"
        )
    }

    if (
        identical(method, "copula") &&
        length(compositions) > 0L
    ) {

        .anon_error(
            message = paste0(
                "Compositional generation requires ",
                "independent, conditional or automatic ",
                "generation."
            ),
            code = "ANON-G013"
        )
    }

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

    tryCatch(

        expr = do.call(
            what = engine,
            args = arguments
        ),

        error = function(e) {

            list(
                status = "failed",

                data = NULL,

                error_class = class(e)[1L]
            )
        }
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

.anon_execute_public_generation = function(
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


    ###### 6.9. Return Generation Result ####

.anon_finalise_public_generation(
    data = synthetic,
    generation = generation,
    requested = selection$anonymise,
    n = arguments$n
)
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