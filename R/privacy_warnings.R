#### 1. Warning Severity Levels ####

###### 1.1. Supported Severity Levels ####

.anon_warning_levels = function() {

    c(
        "INFO",
        "LOW",
        "MEDIUM",
        "HIGH",
        "CRITICAL"
    )
}


###### 1.2. Severity Ranking ####

.anon_warning_ranks = function() {

    levels = .anon_warning_levels()

    stats::setNames(
        seq_along(levels),
        levels
    )
}


###### 1.3. Severity Validation ####

.anon_validate_severity = function(severity) {

    levels = .anon_warning_levels()

    if (
        !is.character(severity) ||
        length(severity) != 1L ||
        is.na(severity) ||
        !(severity %in% levels)
    ) {

        .anon_error(
            message = paste0(
                "Invalid warning severity. Allowed values are: ",
                paste(levels, collapse = ", "),
                "."
            ),
            code = "ANON-G004",
            details = list(
                allowed = levels
            )
        )

    }

    severity
}


###### 1.4. Severity Rank ####

.anon_severity_rank = function(severity) {

    severity = .anon_validate_severity(
        severity
    )

    ranks = .anon_warning_ranks()

    unname(
        ranks[[severity]]
    )
}


#### 2. Privacy Warning Registry ####

###### 2.1. Warning Registry ####

.anon_warning_registry = function() {

    data.frame(

        code = c(
            "ANON-P101",
            "ANON-P102",
            "ANON-P103",
            "ANON-P104",
            "ANON-P105",
            "ANON-P106",
            "ANON-P107",
            "ANON-P108",
            "ANON-P109",
            "ANON-P110",
            "ANON-P111",
            "ANON-P112"
        ),

        category = c(
            "direct_identifier",
            "unique_combinations",
            "implicit_preservation",
            "no_anonymisation",
            "potential_identifier",
            "preserved_text",
            "high_cardinality",
            "ambiguous_type",
            "unknown_type",
            "constant_variable",
            "unique_values",
            "unverified_transformation"
        ),

        severity = c(
            "CRITICAL",
            "HIGH",
            "MEDIUM",
            "HIGH",
            "HIGH",
            "HIGH",
            "MEDIUM",
            "LOW",
            "MEDIUM",
            "LOW",
            "MEDIUM",
            "MEDIUM"
        ),

        blocking = c(
            TRUE,
            FALSE,
            FALSE,
            FALSE,
            FALSE,
            FALSE,
            FALSE,
            FALSE,
            FALSE,
            FALSE,
            FALSE,
            FALSE
        ),

        description = c(
            "Direct identifier detected in retained information.",
            "Potentially identifying combinations detected.",
            "Variables will be preserved implicitly.",
            "No variables selected for anonymisation.",
            "Potential identifier selected for preservation.",
            "Free-text information selected for preservation.",
            "High-cardinality categorical information retained.",
            "Statistical variable classification is ambiguous.",
            "Statistical variable type could not be established.",
            "A constant variable may reveal original information.",
            "A preserved variable contains unique values.",
            "Transformation privacy properties are not established."
        ),

        stringsAsFactors = FALSE
    )
}


###### 2.2. Registry Lookup ####

.anon_warning_definition = function(code) {

    registry = .anon_warning_registry()

    if (
        !is.character(code) ||
        length(code) != 1L ||
        is.na(code) ||
        !(code %in% registry$code)
    ) {

        .anon_error(
            message = "Unknown privacy warning code.",
            code = "ANON-G005"
        )

    }

    result = registry[
        registry$code == code,
        ,
        drop = FALSE
    ]

    rownames(result) = NULL

    as.list(result)
}


#### 3. Warning Component Validation ####

###### 3.1. Variable Names ####

.anon_validate_warning_variables = function(
    variables
) {

    if (is.null(variables)) {

        return(character(0))

    }

    if (
        !is.character(variables) ||
        !is.null(dim(variables)) ||
        anyNA(variables) ||
        any(!nzchar(trimws(variables)))
    ) {

        .anon_error(
            message = paste0(
                "Warning variables must contain ",
                "valid variable names."
            ),
            code = "ANON-G006"
        )

    }

    unique(
        unname(variables)
    )
}


###### 3.2. Recommendation ####

.anon_validate_recommendation = function(
    recommendation
) {

    if (is.null(recommendation)) {

        return(NULL)

    }

    if (
        !is.character(recommendation) ||
        length(recommendation) != 1L ||
        is.na(recommendation) ||
        !nzchar(trimws(recommendation))
    ) {

        .anon_error(
            message = paste0(
                "Warning recommendation must be ",
                "NULL or a non-empty character string."
            ),
            code = "ANON-G007"
        )

    }

    recommendation
}


###### 3.3. Warning Metadata ####

.anon_validate_warning_details = function(
    details
) {

    if (is.null(details)) {

        return(list())

    }

    if (
        !is.list(details) ||
        is.data.frame(details) ||
        !is.null(dim(details))
    ) {

        .anon_error(
            message = "Warning details must be a named list.",
            code = "ANON-G008"
        )

    }

    if (length(details) > 0L) {

        detail_names = names(details)

        if (
            is.null(detail_names) ||
            anyNA(detail_names) ||
            any(!nzchar(trimws(detail_names))) ||
            anyDuplicated(detail_names) > 0L
        ) {

            .anon_error(
                message = paste0(
                    "Warning details must contain ",
                    "unique, non-empty names."
                ),
                code = "ANON-G008"
            )

        }

    }

    details
}


#### 4. Structured Warning Construction ####

.anon_create_warning = function(
    code,
    message = NULL,
    severity = NULL,
    variables = NULL,
    recommendation = NULL,
    blocking = NULL,
    details = NULL
) {

    ###### 4.1. Retrieve Warning Definition ####

    definition = .anon_warning_definition(
        code
    )


    ###### 4.2. Resolve Warning Message ####

    if (is.null(message)) {

        message = definition$description

    }

    .anon_validate_condition(
        message = message,
        code = code
    )


    ###### 4.3. Resolve Severity ####

    if (is.null(severity)) {

        severity = definition$severity

    }

    severity = .anon_validate_severity(
        severity
    )


    ###### 4.4. Resolve Affected Variables ####

    variables = .anon_validate_warning_variables(
        variables
    )


    ###### 4.5. Resolve Recommendation ####

    recommendation =
        .anon_validate_recommendation(
            recommendation
        )


    ###### 4.6. Resolve Blocking Behaviour ####

    if (is.null(blocking)) {

        blocking = definition$blocking

    }

    blocking = .anon_validate_logical(
        value = blocking,
        argument = "blocking"
    )

    # Registry-level blocking and critical severity
    # cannot be disabled by an individual warning.

    blocking = (
        blocking ||
        definition$blocking ||
        severity == "CRITICAL"
    )


    ###### 4.7. Resolve Additional Metadata ####

    details = .anon_validate_warning_details(
        details
    )

    reserved = c(
        "variables",
        "severity",
        "category",
        "recommendation",
        "blocking"
    )

    details = details[
        !(names(details) %in% reserved)
    ]

    details = c(

        list(
            variables = variables,
            severity = severity,
            category = definition$category,
            recommendation = recommendation,
            blocking = blocking
        ),

        details
    )


    ###### 4.8. Construct Warning Object ####

    structure(

        list(
            code = code,

            message = message,

            severity = severity,

            category = definition$category,

            variables = variables,

            recommendation = recommendation,

            blocking = blocking,

            details = details
        ),

        class = c(
            "anonymiser_privacy_warning",
            "list"
        )
    )
}


#### 5. Warning Object Validation ####

.anon_validate_warning = function(
    warning
) {

    required = c(
        "code",
        "message",
        "severity",
        "category",
        "variables",
        "recommendation",
        "blocking",
        "details"
    )

    if (
        !inherits(
            warning,
            "anonymiser_privacy_warning"
        ) ||
        !is.list(warning) ||
        !all(required %in% names(warning))
    ) {

        .anon_error(
            message = "Invalid AnonymiseR privacy warning object.",
            code = "ANON-G009"
        )

    }

    definition = .anon_warning_definition(
        warning$code
    )

    .anon_validate_condition(
        message = warning$message,
        code = warning$code
    )

    .anon_validate_severity(
        warning$severity
    )

    .anon_validate_warning_variables(
        warning$variables
    )

    .anon_validate_recommendation(
        warning$recommendation
    )

    .anon_validate_logical(
        value = warning$blocking,
        argument = "blocking"
    )

    .anon_validate_warning_details(
        warning$details
    )

    if (
        !identical(
            warning$category,
            definition$category
        ) ||
        (
            (
                warning$severity == "CRITICAL" ||
                definition$blocking
            ) &&
            !warning$blocking
        )
    ) {

        .anon_error(
            message = paste0(
                "Privacy warning contains inconsistent ",
                "category or blocking information."
            ),
            code = "ANON-G009"
        )

    }

    metadata_fields = c(
        "severity",
        "category",
        "variables",
        "recommendation",
        "blocking"
    )

    consistent = vapply(

        metadata_fields,

        function(field) {

            identical(
                warning[[field]],
                warning$details[[field]]
            )

        },

        logical(1)
    )

    if (!all(consistent)) {

        .anon_error(
            message = "Privacy warning metadata are inconsistent.",
            code = "ANON-G009"
        )

    }

    invisible(TRUE)
}


#### 6. Warning Collection ####

###### 6.1. Validate Warning Collection ####

.anon_validate_warning_collection = function(
    warnings
) {

    if (
        !is.list(warnings) ||
        is.data.frame(warnings) ||
        inherits(
            warnings,
            "anonymiser_privacy_warning"
        )
    ) {

        .anon_error(
            message = "Warnings must be supplied as a list.",
            code = "ANON-G010"
        )

    }

    for (warning in warnings) {

        .anon_validate_warning(
            warning
        )

    }

    invisible(TRUE)
}


###### 6.2. Collect Warnings ####

.anon_collect_warnings = function(...) {

    inputs = list(...)

    result = list()

    for (input in inputs) {

        if (is.null(input)) {

            next

        }

        if (
            inherits(
                input,
                "anonymiser_privacy_warning"
            )
        ) {

            .anon_validate_warning(
                input
            )

            result[[length(result) + 1L]] =
                input

        } else {

            .anon_validate_warning_collection(
                input
            )

            result = c(
                result,
                input
            )

        }

    }

    unname(result)
}


#### 7. Warning Emission ####

###### 7.1. Emit Individual Warning ####

.anon_emit_warning = function(warning) {

    .anon_validate_warning(
        warning
    )

    display_message = paste0(
        "[",
        warning$severity,
        "] ",
        warning$message
    )

    if (
        warning$severity %in%
            c("INFO", "LOW") &&
        !warning$blocking
    ) {

        .anon_message(
            message = display_message,
            code = warning$code,
            details = warning$details
        )

    } else {

        .anon_warning(
            message = display_message,
            code = warning$code,
            details = warning$details
        )

    }

    invisible(warning)
}


###### 7.2. Emit Warning Collection ####

.anon_emit_warnings = function(
    warnings,
    emit = TRUE
) {

    .anon_validate_warning_collection(
        warnings
    )

    emit = .anon_validate_logical(
        value = emit,
        argument = "emit"
    )

    if (emit) {

        for (warning in warnings) {

            .anon_emit_warning(
                warning
            )

        }

    }

    invisible(warnings)
}


#### 8. Warning Filtering ####

.anon_filter_warnings = function(
    warnings,
    severity = NULL,
    category = NULL,
    variables = NULL,
    blocking = NULL
) {

    .anon_validate_warning_collection(
        warnings
    )

    keep = rep(
        TRUE,
        length(warnings)
    )


    ###### 8.1. Filter by Severity ####

    if (!is.null(severity)) {

        if (!is.character(severity)) {

            .anon_error(
                message = "Invalid severity filter.",
                code = "ANON-G004"
            )

        }

        for (level in severity) {

            .anon_validate_severity(
                level
            )

        }

        keep = keep & vapply(

            warnings,

            function(x) {

                x$severity %in% severity

            },

            logical(1)
        )

    }


    ###### 8.2. Filter by Category ####

    if (!is.null(category)) {

        if (
            !is.character(category) ||
            anyNA(category) ||
            any(
                !(category %in%
                    .anon_warning_registry()$category)
            )
        ) {

            .anon_error(
                message = "Invalid warning category filter.",
                code = "ANON-G011"
            )

        }

        keep = keep & vapply(

            warnings,

            function(x) {

                x$category %in% category

            },

            logical(1)
        )

    }


    ###### 8.3. Filter by Variable ####

    if (!is.null(variables)) {

        variables =
            .anon_validate_warning_variables(
                variables
            )

        keep = keep & vapply(

            warnings,

            function(x) {

                any(
                    x$variables %in% variables
                )

            },

            logical(1)
        )

    }


    ###### 8.4. Filter by Blocking Status ####

    if (!is.null(blocking)) {

        blocking = .anon_validate_logical(
            value = blocking,
            argument = "blocking"
        )

        keep = keep & vapply(

            warnings,

            function(x) {

                identical(
                    x$blocking,
                    blocking
                )

            },

            logical(1)
        )

    }

    warnings[keep]
}


#### 9. Warning Sorting ####

.anon_sort_warnings = function(
    warnings,
    decreasing = TRUE
) {

    .anon_validate_warning_collection(
        warnings
    )

    decreasing = .anon_validate_logical(
        value = decreasing,
        argument = "decreasing"
    )

    if (length(warnings) <= 1L) {

        return(warnings)

    }

    ranks = vapply(

        warnings,

        function(x) {

            .anon_severity_rank(
                x$severity
            )

        },

        integer(1)
    )

    warnings[
        order(
            ranks,
            decreasing = decreasing,
            method = "radix"
        )
    ]
}


#### 10. Warning Deduplication ####

.anon_deduplicate_warnings = function(
    warnings
) {

    .anon_validate_warning_collection(
        warnings
    )

    if (length(warnings) <= 1L) {

        return(warnings)

    }

    # Only remove exact duplicates.
    # Different metadata must not be discarded
    # merely because two warnings share a code.

    warnings[
        !duplicated(warnings)
    ]
}


#### 11. Warning Summary ####

###### 11.1. Maximum Severity ####

.anon_max_severity = function(
    warnings
) {

    .anon_validate_warning_collection(
        warnings
    )

    if (length(warnings) == 0L) {

        return(NA_character_)

    }

    ranks = vapply(

        warnings,

        function(x) {

            .anon_severity_rank(
                x$severity
            )

        },

        integer(1)
    )

    .anon_warning_levels()[
        max(ranks)
    ]
}


###### 11.2. Blocking Warning Detection ####

.anon_has_blocking_warnings = function(
    warnings
) {

    .anon_validate_warning_collection(
        warnings
    )

    any(

        vapply(

            warnings,

            function(x) {

                x$blocking

            },

            logical(1)
        )

    )
}


###### 11.3. Export Status ####

.anon_export_status = function(
    warnings,
    assessment_complete = FALSE
) {

    .anon_validate_warning_collection(
        warnings
    )

    assessment_complete =
        .anon_validate_logical(
            value = assessment_complete,
            argument = "assessment_complete"
        )

    if (
        .anon_has_blocking_warnings(
            warnings
        )
    ) {

        return("BLOCKED")

    }

    maximum = .anon_max_severity(
        warnings
    )

    if (
        !is.na(maximum) &&
        maximum == "HIGH"
    ) {

        return("RESTRICTED")

    }

    if (
        !is.na(maximum) &&
        maximum == "MEDIUM"
    ) {

        return("REVIEW_REQUIRED")

    }

    if (!assessment_complete) {

        return("NOT_ASSESSED")

    }

    "NO_BLOCKING_WARNINGS"
}


###### 11.4. Comprehensive Warning Summary ####

.anon_warning_summary = function(
    warnings,
    assessment_complete = FALSE
) {

    .anon_validate_warning_collection(
        warnings
    )

    severities = vapply(

        warnings,

        function(x) {

            x$severity

        },

        character(1)
    )

    counts = table(

        factor(
            severities,
            levels = .anon_warning_levels()
        )

    )

    blocking_count = sum(

        vapply(

            warnings,

            function(x) {

                x$blocking

            },

            logical(1)
        )

    )

    list(

        total = length(warnings),

        info = as.integer(counts["INFO"]),

        low = as.integer(counts["LOW"]),

        medium = as.integer(counts["MEDIUM"]),

        high = as.integer(counts["HIGH"]),

        critical = as.integer(counts["CRITICAL"]),

        blocking = blocking_count,

        maximum_severity =
            .anon_max_severity(warnings),

        assessment_complete =
            assessment_complete,

        export_status =
            .anon_export_status(
                warnings = warnings,
                assessment_complete =
                    assessment_complete
            )
    )
}


#### 12. Warning Tables ####

.anon_warning_table = function(
    warnings,
    sort = TRUE
) {

    .anon_validate_warning_collection(
        warnings
    )

    sort = .anon_validate_logical(
        value = sort,
        argument = "sort"
    )

    if (length(warnings) == 0L) {

        return(

            data.frame(

                code = character(0),

                severity = character(0),

                category = character(0),

                variables = character(0),

                message = character(0),

                recommendation = character(0),

                blocking = logical(0),

                stringsAsFactors = FALSE
            )

        )

    }

    if (sort) {

        warnings = .anon_sort_warnings(
            warnings
        )

    }

    rows = lapply(

        warnings,

        function(x) {

            data.frame(

                code = x$code,

                severity = x$severity,

                category = x$category,

                variables = paste(
                    x$variables,
                    collapse = ", "
                ),

                message = x$message,

                recommendation = if (
                    is.null(x$recommendation)
                ) {

                    NA_character_

                } else {

                    x$recommendation

                },

                blocking = x$blocking,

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


#### 13. Preliminary Privacy Assessment ####

###### 13.1. Potential Direct Identifier Names ####

.anon_direct_identifier_name = function(
    variable
) {

    variable = .anon_normalise_variable_name(
        variable
    )

    grepl(

        paste0(
            "(^|_)",
            "(",
            paste(
                c(
                    "email",
                    "ssn",
                    "passport",
                    "phone",
                    "telephone",
                    "tax_id",
                    "social_security",
                    "first_name",
                    "last_name",
                    "full_name",
                    "street_address"
                ),
                collapse = "|"
            ),
            ")",
            "(_|$)"
        ),

        variable
    )
}


###### 13.2. Assess Individual Variable ####

.anon_assess_variable_privacy = function(
    selection,
    classification
) {

    warnings = list()

    variable = classification$variable

    characteristics =
        classification$characteristics

    action = selection$action


    # Excluded variables are not part of the output.

    if (action == "exclude") {

        return(warnings)

    }


    ###### 13.2.1. Preserved Direct Identifier Candidates ####

    if (
        action == "preserve" &&
        .anon_direct_identifier_name(variable)
    ) {

        warnings = .anon_collect_warnings(

            warnings,

            .anon_create_warning(

                code = "ANON-P101",

                message = paste0(
                    "Potential direct identifier selected ",
                    "for preservation: ",
                    variable,
                    "."
                ),

                variables = variable,

                recommendation = paste0(
                    "Exclude the variable or replace it ",
                    "using an appropriate synthetic ",
                    "identifier mechanism."
                )
            )
        )

    } else if (
        action == "preserve" &&
        classification$potential_identifier
    ) {

        warnings = .anon_collect_warnings(

            warnings,

            .anon_create_warning(

                code = "ANON-P105",

                message = paste0(
                    "Potential identifier selected ",
                    "for preservation: ",
                    variable,
                    "."
                ),

                variables = variable,

                recommendation = paste0(
                    "Review the variable and consider ",
                    "exclusion or synthetic replacement."
                )
            )
        )

    }


    ###### 13.2.2. Preserved Free Text ####

    if (
        action == "preserve" &&
        classification$type == "text"
    ) {

        warnings = .anon_collect_warnings(

            warnings,

            .anon_create_warning(

                code = "ANON-P106",

                message = paste0(
                    "Free-text information will be ",
                    "preserved: ",
                    variable,
                    "."
                ),

                variables = variable,

                recommendation = paste0(
                    "Exclude free text or use safe ",
                    "synthetic placeholders."
                )
            )
        )

    }


    ###### 13.2.3. Preserved High-Cardinality Categories ####

    if (
        action == "preserve" &&
        classification$type %in%
            c("nominal", "ordinal", "binary") &&
        characteristics$high_cardinality
    ) {

        warnings = .anon_collect_warnings(

            warnings,

            .anon_create_warning(

                code = "ANON-P107",

                message = paste0(
                    "High-cardinality categorical ",
                    "information will be retained: ",
                    variable,
                    "."
                ),

                variables = variable,

                recommendation = paste0(
                    "Review rare categories and consider ",
                    "aggregation or synthetic generation."
                )
            )
        )

    }


    ###### 13.2.4. Ambiguous Statistical Classification ####

    if (
        action == "anonymise" &&
        classification$ambiguous &&
        classification$type != "unknown"
    ) {

        warnings = .anon_collect_warnings(

            warnings,

            .anon_create_warning(

                code = "ANON-P108",

                message = paste0(
                    "Statistical classification is ",
                    "ambiguous for variable: ",
                    variable,
                    ". Detected type: ",
                    classification$type,
                    "."
                ),

                variables = variable,

                recommendation = paste0(
                    "Review the detected statistical ",
                    "type or provide a manual override."
                ),

                details = list(
                    detected_type =
                        classification$type,

                    alternatives =
                        classification$alternatives
                )
            )
        )

    }


    ###### 13.2.5. Unknown Statistical Classification ####

    if (
        action == "anonymise" &&
        classification$type == "unknown"
    ) {

        warnings = .anon_collect_warnings(

            warnings,

            .anon_create_warning(

                code = "ANON-P109",

                message = paste0(
                    "The statistical type could not ",
                    "be established for variable: ",
                    variable,
                    "."
                ),

                variables = variable,

                recommendation = paste0(
                    "Provide an appropriate manual ",
                    "type or exclude the variable."
                )
            )
        )

    }


    ###### 13.2.6. Constant Variables ####

    if (
        action %in% c(
            "preserve",
            "anonymise"
        ) &&
        characteristics$constant
    ) {

        warnings = .anon_collect_warnings(

            warnings,

            .anon_create_warning(

                code = "ANON-P110",

                message = paste0(
                    "Variable contains a single ",
                    "distinct observed value: ",
                    variable,
                    "."
                ),

                variables = variable,

                recommendation = paste0(
                    "Review whether the constant ",
                    "value contains sensitive ",
                    "information."
                )
            )
        )

    }


    ###### 13.2.7. Preserved Unique Values ####

    if (
        action == "preserve" &&
        characteristics$unique &&
        characteristics$n_observed > 1L
    ) {

        warnings = .anon_collect_warnings(

            warnings,

            .anon_create_warning(

                code = "ANON-P111",

                message = paste0(
                    "Preserved variable contains ",
                    "unique observed values: ",
                    variable,
                    "."
                ),

                variables = variable,

                recommendation = paste0(
                    "Review possible singling-out ",
                    "or linkage risks."
                )
            )
        )

    }


    ###### 13.2.8. Unverified Transformations ####

    if (action == "transform") {

        warnings = .anon_collect_warnings(

            warnings,

            .anon_create_warning(

                code = "ANON-P112",

                message = paste0(
                    "Privacy properties of the ",
                    "selected transformation have ",
                    "not yet been verified for ",
                    variable,
                    "."
                ),

                variables = variable,

                recommendation = paste0(
                    "Evaluate the transformed values ",
                    "before external disclosure."
                ),

                details = list(
                    method = selection$method
                )
            )
        )

    }

    warnings
}


###### 13.3. Combined Preliminary Privacy Assessment ####

.anon_assess_preliminary_privacy = function(
    selection,
    types,
    warn = TRUE
) {

    warn = .anon_validate_logical(
        value = warn,
        argument = "warn"
    )

    if (
        !is.list(selection) ||
        !is.data.frame(selection$selection) ||
        !all(
            c(
                "variable",
                "action",
                "explicit",
                "method"
            ) %in% names(selection$selection)
        ) ||
        !is.list(types) ||
        !is.list(types$details)
    ) {

        .anon_error(
            message = paste0(
                "Invalid selection or type ",
                "classification object."
            ),
            code = "ANON-G012"
        )

    }

    selection_table = selection$selection

    if (
        anyDuplicated(selection_table$variable) > 0L ||
        !setequal(
            selection_table$variable,
            names(types$details)
        )
    ) {

        .anon_error(
            message = paste0(
                "Selection and type classification ",
                "contain inconsistent variables."
            ),
            code = "ANON-G012"
        )

    }


    ###### 13.3.1. Collect Existing Selection Warnings ####

    warnings = .anon_collect_warnings(
        selection$warnings
    )


    ###### 13.3.2. Assess Individual Variables ####

    for (
        index in seq_len(
            nrow(selection_table)
        )
    ) {

        variable =
            selection_table$variable[index]

        variable_selection =
            selection_table[
                index,
                ,
                drop = FALSE
            ]

        classification =
            types$details[[variable]]

        variable_warnings =
            .anon_assess_variable_privacy(

                selection = variable_selection,

                classification = classification
            )

        warnings = .anon_collect_warnings(

            warnings,

            variable_warnings
        )

    }


    ###### 13.3.3. Consolidate Warnings ####

    warnings = .anon_deduplicate_warnings(
        warnings
    )

    warnings = .anon_sort_warnings(
        warnings
    )


    ###### 13.3.4. Construct Summary ####

    summary = .anon_warning_summary(

        warnings = warnings,

        assessment_complete = FALSE
    )

    warning_table = .anon_warning_table(
        warnings
    )


    ###### 13.3.5. Emit Warnings ####

    .anon_emit_warnings(

        warnings = warnings,

        emit = warn
    )


    ###### 13.3.6. Return Preliminary Assessment ####

    structure(

        list(

            warnings = warnings,

            table = warning_table,

            summary = summary,

            assessment = "preliminary",

            assessment_complete = FALSE,

            export_status =
                summary$export_status
        ),

        class = c(
            "anonymiser_privacy_assessment",
            "list"
        )
    )
}