######################################### AnonymiseR #########################################
##############################################################################################


#### 1. Constraint Configuration ####

.anon_constraints_config = function(
    max_batches = 5L,
    batch_factor = 2,
    tolerance = 1e-8,
    missing = "fail",
    on_failure = "error"
) {

    .anon_validate_numeric(
        value = max_batches,
        argument = "max_batches",
        minimum = 1,
        integer = TRUE
    )

    .anon_validate_numeric(
        value = batch_factor,
        argument = "batch_factor",
        minimum = 1
    )

    .anon_validate_numeric(
        value = tolerance,
        argument = "tolerance",
        minimum = .Machine$double.eps,
        maximum = 0.01
    )

    .anon_validate_choice(
        value = missing,
        choices = c("fail", "ignore"),
        argument = "missing"
    )

    .anon_validate_choice(
        value = on_failure,
        choices = c("error", "partial"),
        argument = "on_failure"
    )

    list(
        max_batches = max_batches,
        batch_factor = batch_factor,
        tolerance = tolerance,
        missing = missing,
        on_failure = on_failure
    )
}


#### 2. Supported Constraint Types ####

###### 2.1. Variable-Specific Constraints ####

.anon_constraints_variable_types = function() {

    c(
        "min",
        "max",
        "integer",
        "values"
    )
}


###### 2.2. Cross-Variable Constraints ####

.anon_constraints_rule_types = function() {

    c(
        "relation",
        "sum",
        "conditional"
    )
}


###### 2.3. Relational Operators ####

.anon_constraints_operators = function() {

    c(
        "<",
        "<=",
        ">",
        ">=",
        "==",
        "!="
    )
}


#### 3. Constraint Input Validation ####

###### 3.1. Named List Validation ####

.anon_constraints_named_list = function(
    x,
    argument
) {

    if (!is.list(x)) {

        stop(
            paste0(
                argument,
                " must be a named list."
            ),
            call. = FALSE
        )
    }

    if (length(x) == 0L) {

        return(invisible(TRUE))
    }

    if (
        is.null(names(x)) ||
        anyNA(names(x)) ||
        any(names(x) == "") ||
        anyDuplicated(names(x))
    ) {

        stop(
            paste0(
                argument,
                " must have valid and unique names."
            ),
            call. = FALSE
        )
    }

    invisible(TRUE)
}


###### 3.2. Constraint Field Validation ####

.anon_constraints_fields = function(
    specification,
    allowed
) {

    .anon_constraints_named_list(
        specification,
        "Constraint specification"
    )

    unknown = setdiff(
        names(specification),
        allowed
    )

    if (length(unknown) > 0L) {

        stop(
            paste0(
                "Unknown constraint fields: ",
                paste(
                    unknown,
                    collapse = ", "
                ),
                "."
            ),
            call. = FALSE
        )
    }

    invisible(TRUE)
}


###### 3.3. Variable Reference Validation ####

.anon_constraints_column = function(
    variable,
    data
) {

    if (
        !is.character(variable) ||
        length(variable) != 1L ||
        is.na(variable) ||
        !variable %in% names(data)
    ) {

        stop(
            "Constraint references an unknown or invalid variable.",
            call. = FALSE
        )
    }

    invisible(TRUE)
}


###### 3.4. Variable Family Detection ####

.anon_constraints_family = function(x) {

    if (inherits(x, "Date")) {

        return("date")
    }

    if (inherits(x, "POSIXt")) {

        return("datetime")
    }

    if (inherits(x, "difftime")) {

        return("duration")
    }

    if (is.factor(x) || is.character(x)) {

        return("categorical")
    }

    if (is.logical(x)) {

        return("logical")
    }

    if (is.numeric(x)) {

        return("numeric")
    }

    "unsupported"
}


###### 3.5. Ordered Numerical Families ####

.anon_constraints_ordered_families = function() {

    c(
        "numeric",
        "date",
        "datetime",
        "duration"
    )
}


###### 3.6. Valid Observation Detection ####

.anon_constraints_valid = function(x) {

    family = .anon_constraints_family(x)

    if (
        family %in%
            .anon_constraints_ordered_families()
    ) {

        return(
            !is.na(x) &
                is.finite(as.numeric(x))
        )
    }

    !is.na(x)
}


###### 3.7. Constraint Value Validation ####

.anon_constraints_validate_value = function(
    value,
    template,
    scalar = TRUE
) {

    if (
        length(value) == 0L ||
        (scalar && length(value) != 1L)
    ) {

        stop(
            "Invalid constraint value length.",
            call. = FALSE
        )
    }

    value_family =
        .anon_constraints_family(value)

    template_family =
        .anon_constraints_family(template)

    if (
        template_family == "unsupported" ||
        value_family != template_family
    ) {

        stop(
            "Constraint value has an incompatible variable type.",
            call. = FALSE
        )
    }

    if (
        !all(
            .anon_constraints_valid(value)
        )
    ) {

        stop(
            "Constraint values must not be missing or infinite.",
            call. = FALSE
        )
    }

    invisible(TRUE)
}


#### 4. Variable-Specific Constraint Validation ####

.anon_constraints_validate_variable = function(
    specification,
    template
) {

    .anon_constraints_fields(
        specification = specification,

        allowed =
            .anon_constraints_variable_types()
    )

    family =
        .anon_constraints_family(template)

    ordered_family = family %in%
        .anon_constraints_ordered_families()

    if (
        !is.null(specification$min)
    ) {

        if (!ordered_family) {

            stop(
                "Minimum constraints require ordered numerical variables.",
                call. = FALSE
            )
        }

        .anon_constraints_validate_value(
            value = specification$min,
            template = template
        )
    }

    if (
        !is.null(specification$max)
    ) {

        if (!ordered_family) {

            stop(
                "Maximum constraints require ordered numerical variables.",
                call. = FALSE
            )
        }

        .anon_constraints_validate_value(
            value = specification$max,
            template = template
        )
    }

    if (
        !is.null(specification$min) &&
        !is.null(specification$max) &&
        specification$min > specification$max
    ) {

        stop(
            "The minimum constraint cannot exceed the maximum.",
            call. = FALSE
        )
    }

    if (
        !is.null(specification$integer)
    ) {

        .anon_validate_logical(
            value = specification$integer,
            argument = "integer"
        )

        if (
            specification$integer &&
            family != "numeric"
        ) {

            stop(
                "Integer constraints require numerical variables.",
                call. = FALSE
            )
        }
    }

    if (
        !is.null(specification$values)
    ) {

        .anon_constraints_validate_value(
            value = specification$values,
            template = template,
            scalar = FALSE
        )

        values = specification$values

        if (is.factor(values)) {

            values = as.character(values)
        }

        if (
            !is.null(specification$min)
        ) {

            values = values[
                values >= specification$min
            ]
        }

        if (
            !is.null(specification$max)
        ) {

            values = values[
                values <= specification$max
            ]
        }

        if (
            isTRUE(specification$integer)
        ) {

            values = values[
                values == floor(values)
            ]
        }

        if (length(values) == 0L) {

            stop(
                "The allowed values conflict with other constraints.",
                call. = FALSE
            )
        }
    }

    invisible(TRUE)
}


#### 5. Cross-Variable Constraint Validation ####

###### 5.1. Relational Constraint Validation ####

.anon_constraints_validate_relation = function(
    rule,
    data
) {

    .anon_constraints_fields(
        specification = rule,

        allowed = c(
            "type",
            "left",
            "right",
            "operator"
        )
    )

    .anon_constraints_column(
        rule$left,
        data
    )

    .anon_constraints_column(
        rule$right,
        data
    )

    .anon_validate_choice(
        value = rule$operator,

        choices =
            .anon_constraints_operators(),

        argument = "operator"
    )

    left_family = .anon_constraints_family(
        data[[rule$left]]
    )

    right_family = .anon_constraints_family(
        data[[rule$right]]
    )

    if (
        left_family != right_family ||
        !left_family %in%
            .anon_constraints_ordered_families()
    ) {

        stop(
            paste0(
                "Relational constraints require compatible ",
                "ordered numerical variables."
            ),
            call. = FALSE
        )
    }

    invisible(TRUE)
}


###### 5.2. Accounting and Composition Validation ####

.anon_constraints_validate_sum = function(
    rule,
    data
) {

    .anon_constraints_fields(
        specification = rule,

        allowed = c(
            "type",
            "components",
            "target",
            "total",
            "tolerance",
            "repair"
        )
    )

    components = rule$components

    if (
        !is.character(components) ||
        length(components) < 2L ||
        anyNA(components) ||
        anyDuplicated(components) ||
        !all(components %in% names(data))
    ) {

        stop(
            paste0(
                "Sum constraints require at least two ",
                "distinct existing component variables."
            ),
            call. = FALSE
        )
    }

    families = vapply(
        data[components],
        .anon_constraints_family,
        character(1)
    )

    if (!all(families == "numeric")) {

        stop(
            "Sum constraints require numerical components.",
            call. = FALSE
        )
    }

    has_target = !is.null(rule$target)

    has_total = !is.null(rule$total)

    if (has_target == has_total) {

        stop(
            "A sum constraint requires either target or total.",
            call. = FALSE
        )
    }

    if (has_target) {

        .anon_constraints_column(
            rule$target,
            data
        )

        if (
            rule$target %in% components ||
            .anon_constraints_family(
                data[[rule$target]]
            ) != "numeric"
        ) {

            stop(
                "Invalid accounting identity target.",
                call. = FALSE
            )
        }
    }

    if (has_total) {

        .anon_validate_numeric(
            value = rule$total,
            argument = "total"
        )
    }

    if (!is.null(rule$tolerance)) {

        .anon_validate_numeric(
            value = rule$tolerance,
            argument = "tolerance",
            minimum = 0
        )
    }

    if (!is.null(rule$repair)) {

        .anon_validate_logical(
            value = rule$repair,
            argument = "repair"
        )
    }

    if (
        isTRUE(rule$repair) &&
        !has_target
    ) {

        stop(
            paste0(
                "Deterministic sum repair requires ",
                "a target variable."
            ),
            call. = FALSE
        )
    }

    invisible(TRUE)
}


###### 5.3. Conditional Constraint Validation ####

.anon_constraints_validate_conditional = function(
    rule,
    data
) {

    .anon_constraints_fields(
        specification = rule,

        allowed = c(
            "type",
            "when",
            "equals",
            "target",
            "value",
            "repair"
        )
    )

    .anon_constraints_column(
        rule$when,
        data
    )

    .anon_constraints_column(
        rule$target,
        data
    )

    .anon_constraints_validate_value(
        value = rule$equals,
        template = data[[rule$when]]
    )

    .anon_constraints_validate_value(
        value = rule$value,
        template = data[[rule$target]]
    )

    if (!is.null(rule$repair)) {

        .anon_validate_logical(
            value = rule$repair,
            argument = "repair"
        )
    }

    if (
        isTRUE(rule$repair) &&
        identical(rule$when, rule$target)
    ) {

        stop(
            "Conditional repair cannot modify its own condition.",
            call. = FALSE
        )
    }

    if (
        isTRUE(rule$repair) &&
        is.factor(data[[rule$target]]) &&
        !as.character(rule$value) %in%
            levels(data[[rule$target]])
    ) {

        stop(
            "Conditional repair cannot introduce an undefined factor level.",
            call. = FALSE
        )
    }

    invisible(TRUE)
}


###### 5.4. Cross-Variable Constraint Dispatch ####

.anon_constraints_validate_rule = function(
    rule,
    data
) {

    .anon_constraints_named_list(
        rule,
        "Constraint rule"
    )

    .anon_validate_choice(
        value = rule$type,

        choices =
            .anon_constraints_rule_types(),

        argument = "type"
    )

    switch(
        rule$type,

        relation =
            .anon_constraints_validate_relation(
                rule,
                data
            ),

        sum =
            .anon_constraints_validate_sum(
                rule,
                data
            ),

        conditional =
            .anon_constraints_validate_conditional(
                rule,
                data
            )
    )

    invisible(TRUE)
}


#### 6. Complete Constraint Specification ####

.anon_constraints_validate_specification = function(
    data,
    constraints = list(),
    rules = list()
) {

    .anon_validate_data(data)

    .anon_constraints_named_list(
        constraints,
        "constraints"
    )

    .anon_constraints_named_list(
        rules,
        "rules"
    )

    for (variable in names(constraints)) {

        .anon_constraints_column(
            variable,
            data
        )

        .anon_constraints_validate_variable(
            specification =
                constraints[[variable]],

            template =
                data[[variable]]
        )
    }

    for (rule in rules) {

        .anon_constraints_validate_rule(
            rule,
            data
        )
    }

    structure(

        list(
            constraints = constraints,
            rules = rules,
            validated = TRUE
        ),

        class = "anonymiser_constraints"
    )
}


#### 7. Individual Constraint Evaluation ####

###### 7.1. Comparison Evaluation ####

.anon_constraints_compare = function(
    x,
    y,
    operator
) {

    if (is.factor(x)) {

        x = as.character(x)
    }

    if (is.factor(y)) {

        y = as.character(y)
    }

    valid = .anon_constraints_valid(x) &
        .anon_constraints_valid(y)

    result = switch(
        operator,

        "<" = x < y,

        "<=" = x <= y,

        ">" = x > y,

        ">=" = x >= y,

        "==" = x == y,

        "!=" = x != y
    )

    result[!valid] = NA

    unname(result)
}


###### 7.2. Variable-Specific Evaluation ####

.anon_constraints_check_variable = function(
    x,
    specification,
    tolerance = 1e-8
) {

    result = list()

    valid = .anon_constraints_valid(x)

    if (!is.null(specification$min)) {

        result$min =
            .anon_constraints_compare(
                x,
                specification$min,
                ">="
            )
    }

    if (!is.null(specification$max)) {

        result$max =
            .anon_constraints_compare(
                x,
                specification$max,
                "<="
            )
    }

    if (isTRUE(specification$integer)) {

        integer_result = rep(
            NA,
            length(x)
        )

        integer_result[valid] = abs(
            x[valid] -
                round(x[valid])
        ) <= tolerance

        result$integer = integer_result
    }

    if (!is.null(specification$values)) {

        values = specification$values

        observed = x

        if (is.factor(values)) {

            values = as.character(values)
        }

        if (is.factor(observed)) {

            observed = as.character(observed)
        }

        allowed =
            observed %in% values

        allowed[!valid] = NA

        result$values = allowed
    }

    result
}


###### 7.3. Relational Constraint Evaluation ####

.anon_constraints_check_relation = function(
    data,
    rule
) {

    .anon_constraints_compare(
        x = data[[rule$left]],
        y = data[[rule$right]],
        operator = rule$operator
    )
}


###### 7.4. Accounting and Composition Evaluation ####

.anon_constraints_check_sum = function(
    data,
    rule,
    tolerance = 1e-8
) {

    components = as.matrix(
        data[rule$components]
    )

    sums = rowSums(components)

    target = if (
        !is.null(rule$target)
    ) {

        data[[rule$target]]

    } else {

        rep(
            rule$total,
            nrow(data)
        )
    }

    if (
        !is.null(rule$tolerance)
    ) {

        tolerance =
            rule$tolerance
    }

    valid = is.finite(sums) &
        is.finite(target)

    result = rep(
        NA,
        nrow(data)
    )

    result[valid] = abs(
        sums[valid] -
            target[valid]
    ) <= tolerance

    result
}


###### 7.5. Conditional Constraint Evaluation ####

.anon_constraints_check_conditional = function(
    data,
    rule
) {

    condition =
        .anon_constraints_compare(
            x = data[[rule$when]],
            y = rule$equals,
            operator = "=="
        )

    target =
        .anon_constraints_compare(
            x = data[[rule$target]],
            y = rule$value,
            operator = "=="
        )

    result = rep(
        NA,
        nrow(data)
    )

    inactive = !is.na(condition) &
        !condition

    active = !is.na(condition) &
        condition

    result[inactive] = TRUE

    result[active] = target[active]

    result
}


###### 7.6. Cross-Variable Evaluation Dispatch ####

.anon_constraints_check_rule = function(
    data,
    rule,
    tolerance
) {

    switch(
        rule$type,

        relation =
            .anon_constraints_check_relation(
                data,
                rule
            ),

        sum =
            .anon_constraints_check_sum(
                data,
                rule,
                tolerance
            ),

        conditional =
            .anon_constraints_check_conditional(
                data,
                rule
            )
    )
}


#### 8. Constraint Diagnostics ####

###### 8.1. Empty Diagnostic Table ####

.anon_constraints_empty_summary = function() {

    data.frame(
        constraint = character(0),
        n_total = integer(0),
        n_passed = integer(0),
        n_violated = integer(0),
        n_unknown = integer(0),
        violation_rate = numeric(0),
        stringsAsFactors = FALSE
    )
}


###### 8.2. Individual Constraint Summary ####

.anon_constraints_summarise_check = function(
    name,
    check
) {

    n = length(check)

    violations = sum(
        !check,
        na.rm = TRUE
    )

    assessed = sum(
        !is.na(check)
    )

    data.frame(
        constraint = name,
        n_total = n,

        n_passed = sum(
            check,
            na.rm = TRUE
        ),

        n_violated = violations,

        n_unknown = sum(
            is.na(check)
        ),

        violation_rate = if (
            assessed > 0L
        ) {

            violations / assessed

        } else {

            NA_real_
        },

        stringsAsFactors = FALSE
    )
}


#### 9. Complete Constraint Assessment ####

.anon_check_constraints = function(
    data,
    constraints = list(),
    rules = list(),
    config = .anon_constraints_config()
) {

    config = do.call(
        .anon_constraints_config,
        config
    )

    specification =
        .anon_constraints_validate_specification(
            data = data,
            constraints = constraints,
            rules = rules
        )

    checks = list()

    for (
        variable in names(
            specification$constraints
        )
    ) {

        result =
            .anon_constraints_check_variable(
                x = data[[variable]],

                specification =
                    specification$constraints[[variable]],

                tolerance =
                    config$tolerance
            )

        for (
            constraint in names(result)
        ) {

            name = paste(
                "variable",
                variable,
                constraint,
                sep = ":"
            )

            checks[[name]] =
                result[[constraint]]
        }
    }

    for (
        rule in names(
            specification$rules
        )
    ) {

        name = paste0(
            "rule:",
            rule
        )

        checks[[name]] =
            .anon_constraints_check_rule(
                data = data,

                rule =
                    specification$rules[[rule]],

                tolerance =
                    config$tolerance
            )
    }

    row_valid = rep(
        TRUE,
        nrow(data)
    )

    summary =
        .anon_constraints_empty_summary()

    if (length(checks) > 0L) {

        rows = lapply(
            names(checks),

            function(name) {

                .anon_constraints_summarise_check(
                    name = name,
                    check = checks[[name]]
                )
            }
        )

        summary = do.call(
            rbind,
            rows
        )

        rownames(summary) = NULL

        for (check in checks) {

            check[is.na(check)] =
                config$missing == "ignore"

            row_valid =
                row_valid & check
        }
    }

    structure(

        list(
            status = if (all(row_valid)) {

                "satisfied"

            } else {

                "violations_detected"
            },

            satisfied = all(row_valid),

            row_valid = row_valid,

            summary = summary,

            counts = list(
                n_total = nrow(data),

                n_accepted =
                    sum(row_valid),

                n_rejected =
                    sum(!row_valid),

                n_constraints =
                    length(checks),

                n_unknown_checks =
                    sum(summary$n_unknown)
            ),

            configuration = config,

            privacy = list(
                local_only = TRUE,
                disclosure_risk_assessed = FALSE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_constraint_assessment"
    )
}


#### 10. Deterministic Constraint Repair ####

###### 10.1. Accounting Identity Repair ####

.anon_constraints_repair_sum = function(
    data,
    rule
) {

    components = as.matrix(
        data[rule$components]
    )

    derived = rowSums(
        components
    )

    valid = is.finite(derived)

    original =
        data[[rule$target]]

    changed = valid & (
        is.na(original) |
            original != derived
    )

    changed[is.na(changed)] = FALSE

    data[[rule$target]][valid] =
        derived[valid]

    list(
        data = data,
        n_changed = sum(changed)
    )
}


###### 10.2. Conditional Constraint Repair ####

.anon_constraints_repair_conditional = function(
    data,
    rule
) {

    condition =
        .anon_constraints_compare(
            x = data[[rule$when]],
            y = rule$equals,
            operator = "=="
        )

    active = which(
        !is.na(condition) &
            condition
    )

    target =
        data[[rule$target]]

    equal =
        .anon_constraints_compare(
            x = target,
            y = rule$value,
            operator = "=="
        )

    changed = active[
        is.na(equal[active]) |
            !equal[active]
    ]

    value = rule$value

    if (is.factor(value)) {

        value = as.character(value)
    }

    data[[rule$target]][active] =
        value

    list(
        data = data,
        n_changed = length(changed)
    )
}


###### 10.3. Complete Deterministic Repair ####

.anon_repair_constraints = function(
    data,
    constraints = list(),
    rules = list(),
    config = .anon_constraints_config()
) {

    .anon_constraints_validate_specification(
        data = data,
        constraints = constraints,
        rules = rules
    )

    before =
        .anon_check_constraints(
            data = data,
            constraints = constraints,
            rules = rules,
            config = config
        )

    repaired = as.data.frame(data)

    repairs = data.frame(
        rule = character(0),
        target = character(0),
        n_changed = integer(0),
        stringsAsFactors = FALSE
    )

    for (name in names(rules)) {

        rule = rules[[name]]

        if (!isTRUE(rule$repair)) {

            next
        }

        result = switch(
            rule$type,

            sum =
                .anon_constraints_repair_sum(
                    repaired,
                    rule
                ),

            conditional =
                .anon_constraints_repair_conditional(
                    repaired,
                    rule
                )
        )

        repaired = result$data

        repairs = rbind(

            repairs,

            data.frame(
                rule = name,
                target = rule$target,
                n_changed = result$n_changed,
                stringsAsFactors = FALSE
            )
        )
    }

    after = .anon_check_constraints(
        data = repaired,
        constraints = constraints,
        rules = rules,
        config = config
    )

    structure(

        list(
            data = repaired,

            before = before,

            after = after,

            repairs = repairs,

            n_cell_repairs = sum(
                repairs$n_changed
            ),

            satisfied = after$satisfied
        ),

        class = "anonymiser_constraint_repair"
    )
}


#### 11. Constraint-Based Rejection ####

.anon_reject_invalid = function(
    data,
    constraints = list(),
    rules = list(),
    config = .anon_constraints_config()
) {

    repaired =
        .anon_repair_constraints(
            data = data,
            constraints = constraints,
            rules = rules,
            config = config
        )

    valid =
        repaired$after$row_valid

    accepted = repaired$data[
        valid,
        ,
        drop = FALSE
    ]

    rownames(accepted) = NULL

    list(
        data = accepted,

        assessment =
            repaired$after,

        repairs =
            repaired$repairs,

        n_cell_repairs =
            repaired$n_cell_repairs,

        n_accepted =
            sum(valid),

        n_rejected =
            sum(!valid)
    )
}


#### 12. Constraint Enforcement Batch Management ####

###### 12.1. Synthetic Batch Size ####

.anon_constraints_batch_size = function(
    remaining,
    batch_factor
) {

    n = ceiling(
        remaining *
            batch_factor
    )

    .anon_univariate_validate_n(n)

    n
}


###### 12.2. Empty Attempt Diagnostics ####

.anon_constraints_empty_attempts = function() {

    data.frame(
        batch = integer(0),
        n_requested = integer(0),
        n_generated = integer(0),
        n_accepted = integer(0),
        n_rejected = integer(0),
        n_cell_repairs = integer(0),
        acceptance_rate = numeric(0),
        stringsAsFactors = FALSE
    )
}


#### 13. Constraint-Based Regeneration ####

.anon_enforce_constraints = function(
    generator,
    n,
    constraints = list(),
    rules = list(),
    seed = NULL,
    config = .anon_constraints_config()
) {

    if (!is.function(generator)) {

        stop(
            "generator must be a function.",
            call. = FALSE
        )
    }

    .anon_univariate_validate_n(n)

    .anon_validate_seed(seed)

    config = do.call(
        .anon_constraints_config,
        config
    )

    .anon_constraints_named_list(
        constraints,
        "constraints"
    )

    .anon_constraints_named_list(
        rules,
        "rules"
    )

    generated =
        .anon_univariate_with_seed(
            seed = seed,

            fun = function() {

                accepted = list()

                attempts =
                    .anon_constraints_empty_attempts()

                n_accepted = 0L

                schema = NULL

                empty_data = data.frame()

                for (
                    batch in seq_len(
                        config$max_batches
                    )
                ) {

                    remaining =
                        n - n_accepted

                    if (remaining <= 0L) {

                        break
                    }

                    batch_n =
                        .anon_constraints_batch_size(
                            remaining = remaining,

                            batch_factor =
                                config$batch_factor
                        )

                    candidate =
                        generator(batch_n)

                    if (!is.data.frame(candidate)) {

                        stop(
                            "The generator must return a data frame.",
                            call. = FALSE
                        )
                    }

                    if (nrow(candidate) == 0L) {

                        break
                    }

                    if (
                        nrow(candidate) != batch_n
                    ) {

                        stop(
                            "The generator returned an unexpected sample size.",
                            call. = FALSE
                        )
                    }

                    if (is.null(schema)) {

                        schema =
                            names(candidate)

                        empty_data =
                            candidate[0, , drop = FALSE]

                    } else if (
                        !identical(
                            names(candidate),
                            schema
                        )
                    ) {

                        stop(
                            "Generated column structure changed between batches.",
                            call. = FALSE
                        )
                    }

                    filtered =
                        .anon_reject_invalid(
                            data = candidate,
                            constraints = constraints,
                            rules = rules,
                            config = config
                        )

                    attempts = rbind(

                        attempts,

                        data.frame(
                            batch = batch,

                            n_requested =
                                batch_n,

                            n_generated =
                                nrow(candidate),

                            n_accepted =
                                filtered$n_accepted,

                            n_rejected =
                                filtered$n_rejected,

                            n_cell_repairs =
                                filtered$n_cell_repairs,

                            acceptance_rate =
                                filtered$n_accepted /
                                    nrow(candidate),

                            stringsAsFactors = FALSE
                        )
                    )

                    if (
                        filtered$n_accepted > 0L
                    ) {

                        accepted[[length(accepted) + 1L]] =
                            filtered$data

                        n_accepted =
                            n_accepted +
                                filtered$n_accepted
                    }
                }

                synthetic = if (
                    length(accepted) > 0L
                ) {

                    do.call(
                        rbind,
                        accepted
                    )

                } else {

                    empty_data
                }

                if (nrow(synthetic) > n) {

                    synthetic = synthetic[
                        seq_len(n),
                        ,
                        drop = FALSE
                    ]
                }

                rownames(synthetic) = NULL

                list(
                    data = synthetic,
                    attempts = attempts
                )
            }
        )

    synthetic = generated$data

    achieved = nrow(synthetic)

    if (
        achieved < n &&
        config$on_failure == "error"
    ) {

        stop(
            paste0(
                "Constraint enforcement generated ",
                achieved,
                " valid observations instead of ",
                n,
                " after the permitted attempts."
            ),
            call. = FALSE
        )
    }

    assessment = NULL

    if (achieved > 0L) {

        assessment =
            .anon_check_constraints(
                data = synthetic,
                constraints = constraints,
                rules = rules,
                config = config
            )

        if (!assessment$satisfied) {

            stop(
                "Final synthetic data failed constraint validation.",
                call. = FALSE
            )
        }
    }

    status = if (achieved == n) {

        "generated"

    } else if (achieved > 0L) {

        "partially_generated"

    } else {

        "not_generated"
    }

    structure(

        list(
            status = status,

            data = synthetic,

            assessment = assessment,

            attempts =
                generated$attempts,

            counts = list(
                n_requested = n,

                n_generated =
                    achieved,

                n_batches =
                    nrow(generated$attempts),

                n_candidates_generated = sum(
                    generated$attempts$n_generated
                ),

                n_candidates_accepted = sum(
                    generated$attempts$n_accepted
                ),

                n_candidates_rejected = sum(
                    generated$attempts$n_rejected
                ),

                n_cell_repairs = sum(
                    generated$attempts$n_cell_repairs
                )
            ),

            configuration = config,

            privacy = list(
                local_only = TRUE,
                differential_privacy = FALSE,
                guaranteed_anonymous = FALSE,
                safe_for_external_release = FALSE
            )
        ),

        class = "anonymiser_constrained_generation"
    )
}


#### 14. Complete Constrained Synthetic Generation ####

.anon_generate_constrained = function(
    data,
    n = nrow(data),
    constraints = list(),
    rules = list(),
    variables = NULL,
    types = NULL,
    trials = NULL,
    compositions = list(),
    totals = 1,
    seed = NULL,
    assess_dependence = TRUE,

    config =
        .anon_constraints_config(),

    copula_config =
        .anon_copula_config(),

    fitting_config =
        .anon_fitting_config(),

    categorical_config =
        .anon_categorical_config(),

    compositional_config =
        .anon_compositional_config(),

    conditional_config =
        .anon_conditional_config(),

    dependence_config =
        .anon_dependence_config()
) {

    .anon_validate_data(data)

    .anon_univariate_validate_n(n)

    .anon_validate_seed(seed)

    .anon_validate_logical(
        value = assess_dependence,
        argument = "assess_dependence"
    )

    data = as.data.frame(data)

    requested =
        .anon_univariate_selection(
            data = data,
            variables = variables
        )

    if (
        length(requested) == 0L
    ) {

        stop(
            "Constrained generation requires selected variables.",
            call. = FALSE
        )
    }

    .anon_constraints_validate_specification(
        data = data[
            ,
            requested,
            drop = FALSE
        ],

        constraints = constraints,

        rules = rules
    )

    generator = function(batch_n) {

        generated =
            .anon_generate_multivariate_complete(
                data = data,
                n = batch_n,
                variables = requested,
                types = types,
                trials = trials,
                compositions = compositions,
                totals = totals,
                seed = NULL,
                assess_dependence = FALSE,

                copula_config =
                    copula_config,

                fitting_config =
                    fitting_config,

                categorical_config =
                    categorical_config,

                compositional_config =
                    compositional_config,

                conditional_config =
                    conditional_config
            )

        generated$data
    }

    result =
        .anon_enforce_constraints(
            generator = generator,
            n = n,
            constraints = constraints,
            rules = rules,
            seed = seed,
            config = config
        )

    result$dependence_utility = NULL

    if (assess_dependence) {

        result$dependence_utility =
            .anon_assess_dependence_utility(
                original = data,
                synthetic = result$data,
                types = types,

                config =
                    dependence_config
            )
    }

    result$omitted = setdiff(
        requested,
        names(result$data)
    )

    result$generation = list(
        method =
            "constrained_multivariate",

        constraints_assessed =
            !is.null(result$assessment),

        constraints_satisfied =
            !is.null(result$assessment) &&
                isTRUE(
                    result$assessment$satisfied
                ),

        dependence_preservation_assessed =
            !is.null(result$dependence_utility) &&
                isTRUE(
                    result$dependence_utility$assessed
                ),

        missingness_generated = FALSE,

        seed = seed
    )

    result
}
