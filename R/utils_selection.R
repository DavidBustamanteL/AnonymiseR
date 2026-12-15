#### 1. Variable Selection Validation ####

###### 1.1. Character-Based Selection ####

.anon_validate_selection = function(
    selection,
    available,
    argument
) {

    if (is.null(selection)) {

        return(character(0))

    }

    if (
        !is.character(selection) ||
        !is.null(dim(selection)) ||
        anyNA(selection) ||
        any(!nzchar(trimws(selection)))
    ) {

        .anon_error(
            message = paste0(
                "Argument '",
                argument,
                "' must contain valid variable names."
            ),
            code = "ANON-S317",
            details = list(
                argument = argument
            )
        )

    }

    selection = unique(
        unname(selection)
    )

    unknown = setdiff(
        selection,
        available
    )

    if (length(unknown) > 0L) {

        .anon_error(
            message = paste0(
                "Unknown variables in '",
                argument,
                "': ",
                paste(unknown, collapse = ", "),
                "."
            ),
            code = "ANON-S318",
            details = list(
                argument = argument,
                variables = unknown
            )
        )

    }

    selection
}


###### 1.2. Named Specification Validation ####

.anon_validate_named_specification = function(
    specification,
    available,
    argument
) {

    if (is.null(specification)) {

        return(list())

    }

    if (
        !is.list(specification) ||
        is.data.frame(specification) ||
        !is.null(dim(specification))
    ) {

        .anon_error(
            message = paste0(
                "Argument '",
                argument,
                "' must be a named list."
            ),
            code = "ANON-S319",
            details = list(
                argument = argument
            )
        )

    }

    if (length(specification) == 0L) {

        return(list())

    }

    specification_names = names(specification)

    if (
        is.null(specification_names) ||
        anyNA(specification_names) ||
        any(!nzchar(trimws(specification_names)))
    ) {

        .anon_error(
            message = paste0(
                "Every entry in '",
                argument,
                "' must have a valid variable name."
            ),
            code = "ANON-S320",
            details = list(
                argument = argument
            )
        )

    }

    if (anyDuplicated(specification_names) > 0L) {

        .anon_error(
            message = paste0(
                "Duplicated variable specifications in '",
                argument,
                "' are not allowed."
            ),
            code = "ANON-S321",
            details = list(
                argument = argument,
                variables = unique(
                    specification_names[
                        duplicated(specification_names)
                    ]
                )
            )
        )

    }

    .anon_validate_selection(
        selection = specification_names,
        available = available,
        argument = argument
    )

    specification
}


#### 2. Transformation Specification ####

###### 2.1. Individual Transformation Validation ####

.anon_validate_transform_spec = function(
    specification,
    variable
) {

    if (is.character(specification)) {

        if (
            length(specification) == 1L &&
            !is.na(specification) &&
            nzchar(trimws(specification))
        ) {

            return(
                list(
                    method = specification,
                    arguments = list()
                )
            )

        }

    }

    if (
        is.list(specification) &&
        !is.data.frame(specification) &&
        is.null(dim(specification))
    ) {

        specification_names = names(specification)

        if (
            !is.null(specification_names) &&
            !anyNA(specification_names) &&
            all(nzchar(trimws(specification_names))) &&
            anyDuplicated(specification_names) == 0L &&
            "method" %in% specification_names
        ) {

            method = specification[["method"]]

            if (
                is.character(method) &&
                length(method) == 1L &&
                !is.na(method) &&
                nzchar(trimws(method))
            ) {

                arguments = specification[
                    specification_names != "method"
                ]

                return(
                    list(
                        method = method,
                        arguments = arguments
                    )
                )

            }

        }

    }

    .anon_error(
        message = paste0(
            "Invalid transformation specification for variable '",
            variable,
            "'."
        ),
        code = "ANON-S322",
        details = list(
            variable = variable
        )
    )
}


###### 2.2. Multiple Transformation Specifications ####

.anon_validate_transforms = function(
    transform,
    available
) {

    transform = .anon_validate_named_specification(
        specification = transform,
        available = available,
        argument = "transform"
    )

    if (length(transform) == 0L) {

        return(list())

    }

    result = vector(
        mode = "list",
        length = length(transform)
    )

    names(result) = names(transform)

    for (variable in names(transform)) {

        result[[variable]] = .anon_validate_transform_spec(
            specification = transform[[variable]],
            variable = variable
        )

    }

    result
}


#### 3. Statistical Method Specification ####

###### 3.1. Individual Method Validation ####

.anon_validate_method_spec = function(
    specification,
    variable
) {

    if (is.character(specification)) {

        if (
            length(specification) == 1L &&
            !is.na(specification) &&
            nzchar(trimws(specification))
        ) {

            return(
                list(
                    method = specification,
                    arguments = list()
                )
            )

        }

    }

    if (
        is.list(specification) &&
        !is.data.frame(specification) &&
        is.null(dim(specification))
    ) {

        specification_names = names(specification)

        if (
            !is.null(specification_names) &&
            !anyNA(specification_names) &&
            all(nzchar(trimws(specification_names))) &&
            anyDuplicated(specification_names) == 0L &&
            "method" %in% specification_names
        ) {

            method = specification[["method"]]

            if (
                is.character(method) &&
                length(method) == 1L &&
                !is.na(method) &&
                nzchar(trimws(method))
            ) {

                arguments = specification[
                    specification_names != "method"
                ]

                return(
                    list(
                        method = method,
                        arguments = arguments
                    )
                )

            }

        }

    }

    .anon_error(
        message = paste0(
            "Invalid statistical method specification for variable '",
            variable,
            "'."
        ),
        code = "ANON-S323",
        details = list(
            variable = variable
        )
    )
}


###### 3.2. Multiple Method Specifications ####

.anon_validate_methods = function(
    methods,
    available
) {

    methods = .anon_validate_named_specification(
        specification = methods,
        available = available,
        argument = "methods"
    )

    if (length(methods) == 0L) {

        return(list())

    }

    result = vector(
        mode = "list",
        length = length(methods)
    )

    names(result) = names(methods)

    for (variable in names(methods)) {

        result[[variable]] = .anon_validate_method_spec(
            specification = methods[[variable]],
            variable = variable
        )

    }

    result
}


#### 4. Selection Conflict Detection ####

.anon_check_selection_conflicts = function(
    variables,
    preserve,
    exclude,
    transform
) {

    selections = list(
        anonymise = variables,
        preserve = preserve,
        exclude = exclude,
        transform = transform
    )

    action_names = names(selections)

    pairs = utils::combn(
        action_names,
        2L,
        simplify = FALSE
    )

    conflicts = list()

    for (pair in pairs) {

        overlap = intersect(
            selections[[pair[1L]]],
            selections[[pair[2L]]]
        )

        if (length(overlap) > 0L) {

            conflicts[[length(conflicts) + 1L]] = list(
                actions = pair,
                variables = overlap
            )

        }

    }

    if (length(conflicts) > 0L) {

        conflicting_variables = unique(
            unlist(
                lapply(
                    conflicts,
                    function(x) x$variables
                ),
                use.names = FALSE
            )
        )

        .anon_error(
            message = paste0(
                "Conflicting variable selections detected: ",
                paste(
                    conflicting_variables,
                    collapse = ", "
                ),
                "."
            ),
            code = "ANON-S324",
            details = list(
                variables = conflicting_variables,
                conflicts = conflicts
            )
        )

    }

    invisible(TRUE)
}


#### 5. Default Selection Resolution ####

.anon_default_action = function(
    variables_supplied
) {

    if (variables_supplied) {

        return("preserve")

    }

    "anonymise"
}


#### 6. Variable Selection Table ####

###### 6.1. Initialise Selection Table ####

.anon_create_selection_table = function(
    available,
    default_action
) {

    data.frame(
        variable = available,
        action = rep(
            default_action,
            length(available)
        ),
        explicit = rep(
            FALSE,
            length(available)
        ),
        method = rep(
            NA_character_,
            length(available)
        ),
        stringsAsFactors = FALSE
    )
}


###### 6.2. Assign Explicit Actions ####

.anon_assign_selection = function(
    selection,
    variables,
    action
) {

    if (length(variables) == 0L) {

        return(selection)

    }

    index = selection$variable %in% variables

    selection$action[index] = action

    selection$explicit[index] = TRUE

    selection
}


###### 6.3. Assign Statistical Methods ####

.anon_assign_methods = function(
    selection,
    methods
) {

    anonymised = selection$action == "anonymise"

    selection$method[anonymised] = "auto"

    if (length(methods) == 0L) {

        return(selection)

    }

    for (variable in names(methods)) {

        index = match(
            variable,
            selection$variable
        )

        if (selection$action[index] != "anonymise") {

            .anon_error(
                message = paste0(
                    "A statistical generation method cannot ",
                    "be assigned to non-anonymised variable '",
                    variable,
                    "'."
                ),
                code = "ANON-S325",
                details = list(
                    variable = variable,
                    action = selection$action[index]
                )
            )

        }

        selection$method[index] = methods[[variable]]$method

    }

    selection
}


###### 6.4. Assign Transformation Methods ####

.anon_assign_transforms = function(
    selection,
    transforms
) {

    if (length(transforms) == 0L) {

        return(selection)

    }

    for (variable in names(transforms)) {

        index = match(
            variable,
            selection$variable
        )

        selection$method[index] = transforms[[variable]]$method

    }

    selection
}


#### 7. Selection Diagnostics ####

###### 7.1. Validate Output Variables ####

.anon_validate_output_selection = function(
    selection
) {

    if (all(selection$action == "exclude")) {

        .anon_error(
            message = paste0(
                "At least one variable must remain ",
                "in the output dataset."
            ),
            code = "ANON-S326"
        )

    }

    invisible(TRUE)
}


###### 7.2. Identify Implicitly Preserved Variables ####

.anon_implicit_preserve = function(
    selection
) {

    selection$variable[
        selection$action == "preserve" &
        !selection$explicit
    ]
}


###### 7.3. Generate Selection Summary ####

.anon_selection_summary = function(
    selection
) {

    list(
        total = nrow(selection),

        anonymise = sum(
            selection$action == "anonymise"
        ),

        preserve = sum(
            selection$action == "preserve"
        ),

        exclude = sum(
            selection$action == "exclude"
        ),

        transform = sum(
            selection$action == "transform"
        ),

        explicit = sum(
            selection$explicit
        ),

        implicit = sum(
            !selection$explicit
        ),

        output = sum(
            selection$action != "exclude"
        ),

        implicit_preserve = sum(
            selection$action == "preserve" &
            !selection$explicit
        )
    )
}


#### 8. Preliminary Selection Warnings ####

.anon_selection_warnings = function(
    selection,
    emit = TRUE
) {

    warnings = list()

    implicit_preserve = .anon_implicit_preserve(
        selection
    )

    if (length(implicit_preserve) > 0L) {

        warning_message = paste0(
            length(implicit_preserve),
            " variable(s) will be preserved implicitly: ",
            paste(
                implicit_preserve,
                collapse = ", "
            ),
            ". Original values may remain in the output."
        )

        warning_details = list(
            variables = implicit_preserve,
            severity = "MEDIUM",
            category = "implicit_preservation",
            recommendation = paste0(
                "Review all retained variables before ",
                "external sharing."
            )
        )

        warnings[[length(warnings) + 1L]] = list(
            code = "ANON-P103",
            message = warning_message,
            details = warning_details
        )

        if (emit) {

            .anon_warning(
                message = warning_message,
                code = "ANON-P103",
                details = warning_details
            )

        }

    }

    if (!any(selection$action == "anonymise")) {

        warning_message = paste0(
            "No variables have been selected for anonymisation. ",
            "The output may retain original information."
        )

        warning_details = list(
            severity = "HIGH",
            category = "no_anonymisation",
            recommendation = paste0(
                "Review the selected transformations ",
                "and retained variables."
            )
        )

        warnings[[length(warnings) + 1L]] = list(
            code = "ANON-P104",
            message = warning_message,
            details = warning_details
        )

        if (emit) {

            .anon_warning(
                message = warning_message,
                code = "ANON-P104",
                details = warning_details
            )

        }

    }

    warnings
}


#### 9. Combined Variable Selection ####

.anon_resolve_selection = function(
    data,
    variables = NULL,
    preserve = NULL,
    exclude = NULL,
    transform = NULL,
    methods = NULL,
    warn = TRUE
) {

    ###### 9.1. Validate Dataset and Arguments ####

    .anon_validate_data(data)

    warn = .anon_validate_logical(
        value = warn,
        argument = "warn"
    )

    available = names(data)

    variables_supplied = !is.null(variables)


    ###### 9.2. Validate Explicit Selections ####

    variables = .anon_validate_selection(
        selection = variables,
        available = available,
        argument = "variables"
    )

    preserve = .anon_validate_selection(
        selection = preserve,
        available = available,
        argument = "preserve"
    )

    exclude = .anon_validate_selection(
        selection = exclude,
        available = available,
        argument = "exclude"
    )


    ###### 9.3. Validate Method Specifications ####

    transforms = .anon_validate_transforms(
        transform = transform,
        available = available
    )

    methods = .anon_validate_methods(
        methods = methods,
        available = available
    )

    transform_variables = names(transforms)

    if (is.null(transform_variables)) {

        transform_variables = character(0)

    }


    ###### 9.4. Detect Conflicting Selections ####

    .anon_check_selection_conflicts(
        variables = variables,
        preserve = preserve,
        exclude = exclude,
        transform = transform_variables
    )


    ###### 9.5. Determine Default Action ####

    default_action = .anon_default_action(
        variables_supplied = variables_supplied
    )


    ###### 9.6. Construct Selection Table ####

    selection = .anon_create_selection_table(
        available = available,
        default_action = default_action
    )


    ###### 9.7. Assign Explicit Actions ####

    selection = .anon_assign_selection(
        selection = selection,
        variables = variables,
        action = "anonymise"
    )

    selection = .anon_assign_selection(
        selection = selection,
        variables = preserve,
        action = "preserve"
    )

    selection = .anon_assign_selection(
        selection = selection,
        variables = exclude,
        action = "exclude"
    )

    selection = .anon_assign_selection(
        selection = selection,
        variables = transform_variables,
        action = "transform"
    )


    ###### 9.8. Assign Generation and Transformation Methods ####

    selection = .anon_assign_methods(
        selection = selection,
        methods = methods
    )

    selection = .anon_assign_transforms(
        selection = selection,
        transforms = transforms
    )


    ###### 9.9. Validate Output Selection ####

    .anon_validate_output_selection(
        selection
    )


    ###### 9.10. Generate Selection Diagnostics ####

    selection_summary = .anon_selection_summary(
        selection
    )

    selection_warnings = .anon_selection_warnings(
        selection = selection,
        emit = warn
    )


    ###### 9.11. Construct Output ####

    list(
        selection = selection,

        anonymise = selection$variable[
            selection$action == "anonymise"
        ],

        preserve = selection$variable[
            selection$action == "preserve"
        ],

        exclude = selection$variable[
            selection$action == "exclude"
        ],

        transform = selection$variable[
            selection$action == "transform"
        ],

        implicit_preserve = .anon_implicit_preserve(
            selection
        ),

        output = selection$variable[
            selection$action != "exclude"
        ],

        methods = methods,

        transforms = transforms,

        default_action = default_action,

        summary = selection_summary,

        warnings = selection_warnings
    )
}