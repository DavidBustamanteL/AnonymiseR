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

    list(

        data = synthetic,

        generation = generation
    )
}