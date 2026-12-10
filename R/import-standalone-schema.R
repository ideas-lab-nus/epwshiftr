# ---
# repo: hongyuanjia/schemate
# file: standalone-schema.R
# last-updated: 2026-12-09
# copyright: Copyright (c) 2026 Hongyuan Jia
# SPDX-License-Identifier: MIT
# license: MIT
# imports: [checkmate (>= 2.0.0), S7]
# optional: [jsonlite]
# source-commit: d0720c12ed6c0c91d0ae857afaa28307ee19a645
# ---
#
# # Standalone Changelog
# 
# ## 2026-12-08
# - Add bidirectional JSON Schema (Draft 2020-12) import and export via
#   `from_json_schema()` and `to_json_schema()`.
# - Extend `schema_read()` and `schema_write()` with `format` support for
#   schemate DSL JSON and JSON Schema (Draft 2020-12).
# 
# ## 2026-06-14
# - Add file-level copyright and SPDX license metadata to the generated bundle.
# - Improve validation diagnostics for `all`, `any`, `one`, and `not`
#   combinators.
# 
# ## 2026-06-13
# - Match S7 base classes in checkmate rules.
# 
# ## 2026-06-06
# - Rename missing-target controls from `error_if_missing` to
#   `missing = "error"` / `missing = "ignore"` across schema deletion and
#   predicate-based batch edit helpers.
# - Add public `schema_flatten()` for reusing flattened schemas across repeated
#   validation calls.
# - Speed up exact field validation for wide schemas and reduce key-copying
#   overhead while compacting grouped fields.
# - Speed up schema compaction's structural equality checks by comparing S7 slots
#   directly and normalizing `keys` rules consistently with `check_names()`.
# - Reduce intermediate S7 object construction while compiling grouped fields and
#   compacting container field groups.
# - Preserve grouped field bindings when predicate-based batch edits rewrite every
#   grouped field to structurally equivalent targets.
# - Cache fixed `schema_replace_where()` replacements, including cached flat
#   replacements for `SchemaFlat` inputs.
# - Run standalone local verification against a temporary copy of the full package
#   test suite, then remove the copied tests.
# - Use S7 double dispatch for compact structural comparisons.
# 
# ## 2026-06-05
# - Treat `fields`, `patterns`, and `positions` as optional child validators
#   during schema validation; use `keys` and `check` rules for required keys and
#   length constraints.
# 
# ## 2026-06-04
# - Add schema path query and batch edit helpers: `schema_paths()`,
#   `schema_find()`, `schema_modify_where()`, `schema_replace_where()`,
#   `schema_where_path()`, and `schema_where_check()`.
# - Cleanup roxygen2 documentation comments when bundling.
# - Share standalone DESCRIPTION generation logic between generation and local
#   tests, while preserving the source package DESCRIPTION.
# 
# ## 2026-06-03
# 
# - Initial standalone schema bundle for `schemate`.
# - Includes schema inference, schema editing, JSON reading/writing, and schema
#   validation in a single `standalone-schema.R` file.
# - Rename non-exported functions with consistent prefixes.
# - Add `patterns` and `rest` schema support, including `schema_set_rest()` and
#   `schema_del_rest()`.
# - Add `positions` schema support for unnamed list prefix validation, including
#   `schema_add_position()` and `schema_del_position()`.
# - Add `schema_infer(arrays = "rest")` and `schema_compact()` for compacting
#   inferred JSON array schemas.
# - Allow logical field edit paths to traverse grouped schema fields.
# - Allow `groups` entries to contain complete schema nodes for JSON round-trips.
# - Treat `jsonlite` as optional; JSON IO requires it at runtime, while printing
#   has a base R fallback.
# - Refactor schema compaction internals to use S7 dispatch.
# - Remove the unimplemented `defs` argument from `schema_compact()`.
# - Expand package documentation and examples for nested objects, data frames,
#   rest schemas, positions, and validation diagnostics.
# - Narrow the standalone changelog pre-commit reminder to source and standalone
#   tooling changes.
#
# nocov start

# -------------------- schema-utils.R
# shared utilities {{{
schema_utils__coalesce <- function(x, y) {
    if (is.null(x)) y else x
}

schema_utils__checkmate_result <- function(result, label = NULL) {
    if (isTRUE(result)) {
        return(NULL)
    }

    substr(result, 1L, 1L) <- tolower(substr(result, 1L, 1L))

    if (!is.null(label)) {
        return(sprintf("%s: %s", label, result))
    }

    result
}

schema_utils__formal_args <- function(def) {
    names(formals(def, envir = parent.frame()))
}

schema_utils__require_namespace <- function(pkg, reason) {
    if (requireNamespace(pkg, quietly = TRUE)) {
        return(invisible(TRUE))
    }

    stop(
        sprintf(
            "Package `%s` is required to %s. Install it with `install.packages(\"%s\")`.",
            pkg,
            reason,
            pkg
        ),
        call. = FALSE
    )
}

schema_utils__checkmate_fun_cache <- new.env(parent = emptyenv())

schema_utils__checkmate_fun <- function(kind) {
    checkmate::assert_string(kind)
    fun <- schema_utils__checkmate_fun_cache[[kind]]
    if (is.null(fun)) {
        fun <- utils::getFromNamespace(paste0("check_", kind), asNamespace("checkmate"))
        schema_utils__checkmate_fun_cache[[kind]] <- fun
    }

    fun
}

schema_utils__checkmate_args <- function(kind) {
    schema_utils__formal_args(schema_utils__checkmate_fun(kind))[-1L]
}

schema_utils__checkmate_validator <- function(check, ..., label = NULL) {
    checkmate::assert_function(check)

    args <- list(...)
    force(label)

    function(value) {
        schema_utils__checkmate_result(do.call(check, c(list(value), args)), label = label)
    }
}

schema_utils__checkmate_rule <- function(class, check, ..., label = NULL, branch = NULL) {
    checkmate::assert_function(check)
    checkmate::assert_string(label, null.ok = TRUE)
    checkmate::assert_string(branch, null.ok = TRUE)

    if (!isS4(class)) {
        checkmate::assert_multi_class(
            class,
            c("S7_class", "S7_base_class", "S7_S3_class", "S7_missing", "S7_any"),
            null.ok = TRUE
        )
    }

    structure(
        list(
            class = class,
            check = check,
            args = list(...),
            label = label,
            branch = branch
        ),
        class = "CheckmateRule"
    )
}

schema_utils__checkmate_any <- function(...) {
    rules <- list(...)
    checkmate::assert_list(rules, "CheckmateRule", any.missing = FALSE, min.len = 1L, null.ok = FALSE)

    structure(
        list(
            mode = "any",
            rules = rules,
            class = Reduce(`|`, lapply(rules, `[[`, "class"))
        ),
        class = c("CheckmateSpecAny", "CheckmateSpec")
    )
}

schema_utils__base_type <- function(value) {
    switch(
        typeof(value),
        closure = ,
        builtin = ,
        special = "function",
        language = "call",
        symbol = "name",
        typeof(value)
    )
}

schema_utils__match_class <- function(value, class) {
    if (is.null(class)) {
        return(is.null(value))
    }
    if (inherits(class, "S7_any")) {
        return(TRUE)
    }
    if (inherits(class, "S7_missing")) {
        return(missing(value))
    }
    if (inherits(class, "S7_base_class")) {
        return(identical(schema_utils__base_type(value), class$class))
    }
    if (inherits(class, "S7_union")) {
        return(any(vapply(class$classes, schema_utils__match_class, logical(1L), value = value)))
    }
    if (inherits(class, "S7_S3_class")) {
        return(!isS4(value) && all(class$class %in% class(value)))
    }
    if (inherits(class, "S7_class")) {
        return(S7::S7_inherits(value, class))
    }
    if (isS4(class)) {
        return(isS4(value) && inherits(value, class@className))
    }

    inherits(value, class)
}

schema_utils__checkmate_match_rule <- function(value, rules) {
    for (i in seq_along(rules)) {
        rule_class <- rules[[i]]$class

        if (schema_utils__match_class(value, rule_class)) {
            return(i)
        }
    }

    NA_integer_
}

schema_utils__checkmate_validate_rule <- function(value, rule) {
    msg <- schema_utils__checkmate_result(
        do.call(rule$check, c(list(value), rule$args)),
        label = rule$label
    )

    if (!is.null(msg) && !is.null(rule$branch)) {
        msg <- sprintf("[%s] %s", rule$branch, msg)
    }

    msg
}

schema_utils__checkmate_property <- function(
    class = S7::class_any,
    check,
    ...,
    getter = NULL,
    setter = NULL,
    default = NULL,
    name = NULL,
    label = NULL
) {
    if (inherits(class, "CheckmateSpec")) {
        spec <- class
        extra_args <- list(...)

        if (!missing(check)) {
            stop("When `class` is a `CheckmateSpec`, `check` must be omitted.", call. = FALSE)
        }
        if (length(extra_args)) {
            stop(
                "When `class` is a `CheckmateSpec`, checker arguments must be supplied in `schema_utils__checkmate_rule()`.",
                call. = FALSE
            )
        }
        if (!is.null(label)) {
            stop(
                "When `class` is a `CheckmateSpec`, `label` must be supplied in `schema_utils__checkmate_rule()`.",
                call. = FALSE
            )
        }

        return(S7::new_property(
            class = spec$class,
            getter = getter,
            setter = setter,
            validator = function(value) {
                idx <- schema_utils__checkmate_match_rule(value, spec$rules)

                if (is.na(idx)) {
                    return("No matching validation branch found.")
                }

                schema_utils__checkmate_validate_rule(value, spec$rules[[idx]])
            },
            default = default,
            name = name
        ))
    }

    if (missing(check)) {
        stop("`check` must be supplied unless `class` is a `CheckmateSpec`.")
    }

    S7::new_property(
        class = class,
        getter = getter,
        setter = setter,
        validator = schema_utils__checkmate_validator(check, ..., label = label),
        default = default,
        name = name
    )
}

schema_utils__convert <- S7::new_generic(
    "schema_utils__convert",
    "from",
    function(from, to, ...) S7::S7_dispatch()
)
# }}}

# schema_utils__prop {{{
schema_utils__prop <- function(class, check, null.ok = FALSE, ...) {
    checkmate::assert_flag(null.ok)

    if (null.ok) {
        if (!"null.ok" %in% schema_utils__formal_args(check)) {
            stop("input checkmate function does not support `null.ok` argument, but `null.ok = TRUE` was specified.")
        }
        class <- NULL | class
    }

    schema_utils__checkmate_property(
        class,
        check,
        null.ok = null.ok,
        ...
    )
}

schema_utils__prop_string <- function(min.chars = 1L, null.ok = TRUE, default = NULL, ...) {
    schema_utils__prop(
        S7::class_character,
        checkmate::check_string,
        null.ok = null.ok,
        min.chars = min.chars,
        default = default,
        ...
    )
}

schema_utils__prop_character <- function(any.missing = FALSE, min.chars = 1L, null.ok = FALSE, default = NULL, ...) {
    schema_utils__prop(
        S7::class_character,
        checkmate::check_character,
        null.ok = null.ok,
        any.missing = any.missing,
        min.chars = min.chars,
        default = default,
        ...
    )
}

schema_utils__prop_choice <- function(choices, null.ok = TRUE, default = NULL, ...) {
    schema_utils__prop(
        S7::class_character,
        checkmate::check_choice,
        choices = choices,
        null.ok = null.ok,
        default = default,
        ...
    )
}

schema_utils__prop_list <- function(types = character(), names = "unique", null.ok = TRUE, default = list(), ...) {
    if (length(types) && !is.null(utils::packageName())) {
        types <- unique(c(paste0(utils::packageName(), "::", types), types))
    }

    schema_utils__prop(
        S7::class_list,
        checkmate::check_list,
        types = types,
        names = names,
        null.ok = null.ok,
        default = default,
        ...
    )
}

schema_utils__prop_ref <- function(null.ok = TRUE) {
    schema_utils__prop_string(
        null.ok = null.ok,
        min.chars = 1L,
        pattern = "^#/\\$defs/[^/]+$"
    )
}
# }}}

schema_utils__as_json <- S7::new_generic("schema_utils__as_json", "x", function(x, ...) S7::S7_dispatch())

schema_utils__as_list_add_desc <- function(out, x) {
    if (is.null(x@desc)) {
        return(out)
    }

    c(list(description = x@desc), out)
}

schema_utils__as_list_nary <- function(x, operator) {
    out <- list()
    out[[operator]] <- lapply(x@branches, as.list)
    schema_utils__as_list_add_desc(out, x)
}

schema_utils__as_list_rule <- function(x) {
    c(list(kind = x@kind), unclass(x@args))
}

schema_utils__as_list_rule_names <- function(x, drop_kind = FALSE, empty_as_null = FALSE) {
    if (is.null(x)) {
        return(NULL)
    }

    args <- unclass(x@args)
    if (drop_kind) {
        args <- args[names(args) != "kind"]
    }
    if (empty_as_null && !length(args)) {
        return(NULL)
    }

    args
}

schema_utils__keys_as_list <- function(x, empty_as_null = TRUE) {
    schema_utils__as_list_rule_names(x, drop_kind = TRUE, empty_as_null = empty_as_null)
}

schema_utils__json_indent <- function(depth, pretty) {
    if (!pretty) {
        return("")
    }

    paste(rep("  ", depth), collapse = "")
}

schema_utils__json_quote <- function(x) {
    out <- encodeString(x, quote = "\"", justify = "none")
    out[is.na(x)] <- "null"
    out
}

schema_utils__json_convert <- function(x, depth = 0L, pretty = TRUE, auto_unbox = TRUE) {
    if (is.list(x)) {
        return(schema_utils__json_convert_list(x, depth = depth, pretty = pretty, auto_unbox = auto_unbox))
    }

    schema_utils__json_convert_atom(x, depth = depth, pretty = pretty, auto_unbox = auto_unbox)
}

schema_utils__json_convert_list <- function(x, depth, pretty, auto_unbox) {
    nms <- names(x)
    named <- !is.null(nms)
    indent <- schema_utils__json_indent(depth, pretty = pretty)
    child_indent <- schema_utils__json_indent(depth + 1L, pretty = pretty)
    newline <- if (pretty) "\n" else ""
    space <- if (pretty) " " else ""

    if (!length(x)) {
        return(if (named) "{}" else "[]")
    }

    values <- vapply(
        x,
        schema_utils__json_convert,
        character(1L),
        depth = depth + 1L,
        pretty = pretty,
        auto_unbox = auto_unbox,
        USE.NAMES = FALSE
    )

    if (!named) {
        if (!pretty) {
            return(paste0("[", paste(values, collapse = ","), "]"))
        }

        return(paste0(
            "[",
            newline,
            child_indent,
            paste(values, collapse = paste0(",", newline, child_indent)),
            newline,
            indent,
            "]"
        ))
    }

    keys <- schema_utils__json_quote(nms)
    entries <- paste0(keys, ":", space, values)
    if (!pretty) {
        return(paste0("{", paste(entries, collapse = ","), "}"))
    }

    paste0(
        "{",
        newline,
        child_indent,
        paste(entries, collapse = paste0(",", newline, child_indent)),
        newline,
        indent,
        "}"
    )
}

schema_utils__json_convert_atom <- function(x, depth, pretty, auto_unbox) {
    if (is.null(x)) {
        return("null")
    }

    if (!length(x)) {
        return("[]")
    }

    if (is.character(x)) {
        values <- schema_utils__json_quote(x)
    } else if (is.logical(x)) {
        values <- ifelse(x, "true", "false")
        values[is.na(x)] <- "null"
    } else if (is.numeric(x)) {
        values <- as.character(x)
        values[is.na(x) | !is.finite(x)] <- "null"
    } else {
        stop(sprintf("Cannot serialize object of type `%s` with base R JSON fallback.", typeof(x)), call. = FALSE)
    }

    if (auto_unbox && length(values) == 1L) {
        return(values[[1L]])
    }

    indent <- schema_utils__json_indent(depth, pretty = pretty)
    child_indent <- schema_utils__json_indent(depth + 1L, pretty = pretty)
    newline <- if (pretty) "\n" else ""

    if (!pretty) {
        return(paste0("[", paste(values, collapse = ","), "]"))
    }

    paste0(
        "[",
        newline,
        child_indent,
        paste(values, collapse = paste0(",", newline, child_indent)),
        newline,
        indent,
        "]"
    )
}

schema_utils__to_json_fallback <- function(x, pretty = TRUE, auto_unbox = TRUE) {
    if (is.object(x) && !is.list(x)) {
        x <- as.list(x)
    }

    schema_utils__json_convert(x, depth = 0L, pretty = pretty, auto_unbox = auto_unbox)
}

schema_utils__as_json_impl <- function(x, pretty = TRUE, auto_unbox = TRUE) {
    if (!requireNamespace("jsonlite", quietly = TRUE)) {
        return(schema_utils__to_json_fallback(x, pretty = pretty, auto_unbox = auto_unbox))
    }

    jsonlite::toJSON(
        as.list(x),
        pretty = pretty,
        auto_unbox = auto_unbox,
        null = "null",
        na = "null"
    )
}

schema_utils__cat_json <- function(x, ..., pretty = TRUE, auto_unbox = TRUE) {
    cat(schema_utils__as_json(x, pretty = pretty, auto_unbox = auto_unbox), "\n", sep = "")
    invisible(x)
}


# -------------------- schema-spec.R

SCHEMA_SPEC_KINDS <- sort(sub("^check_", "", grep("^check_", getNamespaceExports("checkmate"), value = TRUE)))
SCHEMA_SPEC_KINDS_CONTAINER <- c("list", "data_frame", "data_table", "tibble")
SCHEMA_SPEC_OPERATORS <- c("check", "$ref", "all", "any", "one", "not")
SCHEMA_SPEC_KEYWORDS <- c(SCHEMA_SPEC_OPERATORS, "fields", "groups", "patterns", "positions", "rest", "keys", "description", "$defs", "version")

# SchemaSpec {{{
# - node variants become distinct classes instead of a single tagged union
# - rule payload is represented by shared `SchemaRule*` classes
# - exact and pattern bindings are represented by separate classes
# - positions child list represents unnamed prefixItems semantics
# - rest child is made explicit
# - n-ary combinators share common abstract parents
schema_spec__kind_is_container <- function(kind) {
    kind %in% SCHEMA_SPEC_KINDS_CONTAINER
}

SchemaSpec <- S7::new_class("SchemaSpec", abstract = TRUE)

SchemaRule <- S7::new_class(
    "SchemaRule",
    parent = SchemaSpec,
    abstract = TRUE
)

SchemaRuleCheck <- S7::new_class(
    "SchemaRuleCheck",
    parent = SchemaRule,
    properties = list(
        kind = schema_utils__prop_choice(SCHEMA_SPEC_KINDS, null.ok = FALSE),
        args = schema_utils__prop_list(null.ok = FALSE, names = "unique", default = list())
    ),
    validator = function(self) {
        if (length(self@args)) {
            schema_utils__checkmate_result(
                checkmate::check_subset(
                    names(self@args),
                    schema_utils__checkmate_args(self@kind),
                    empty.ok = FALSE
                ),
                sprintf("invalid arguments for check kind `%s`", self@kind)
            )
        }
    }
)

SchemaRuleNames <- S7::new_class(
    "SchemaRuleNames",
    parent = SchemaRule,
    properties = list(
        args = schema_utils__prop_list(null.ok = FALSE, names = "unique", default = list())
    ),
    validator = function(self) {
        if (!length(self@args)) {
            return(NULL)
        }

        schema_utils__checkmate_result(
            checkmate::check_subset(names(self@args), schema_utils__formal_args(checkmate::check_names)[-1L]),
            "invalid arguments for `checkmate::check_names()`"
        )
    }
)

schema_spec__name_type <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }

    x@args$type
}

SchemaNode <- S7::new_class(
    "SchemaNode",
    parent = SchemaSpec,
    properties = list(desc = schema_utils__prop_string()),
    abstract = TRUE
)

SchemaBindingExact <- S7::new_class(
    "SchemaBindingExact",
    parent = SchemaSpec,
    abstract = TRUE,
    properties = list(
        keys = schema_utils__prop_character(any.missing = FALSE, min.len = 1L, unique = TRUE),
        target = S7::new_property(SchemaNode)
    )
)

SchemaBindingExactCmpt <- S7::new_class(
    "SchemaBindingExactCmpt",
    parent = SchemaBindingExact
)

SchemaBindingPattern <- S7::new_class(
    "SchemaBindingPattern",
    parent = SchemaSpec,
    abstract = TRUE,
    properties = list(
        pattern = schema_utils__prop_string(null.ok = FALSE, min.chars = 1L),
        target = S7::new_property(SchemaNode)
    ),
    validator = function(self) {
        ok <- tryCatch({
            grepl(self@pattern, "")
            TRUE
        }, error = function(e) FALSE)
        if (!ok) {
            return(sprintf("`pattern` must be a valid regular expression: %s", self@pattern))
        }
    }
)

SchemaBindingPatternCmpt <- S7::new_class(
    "SchemaBindingPatternCmpt",
    parent = SchemaBindingPattern
)

SchemaNodeCheck <- S7::new_class(
    "SchemaNodeCheck",
    parent = SchemaNode,
    properties = list(
        value = S7::new_property(SchemaRuleCheck),
        name = S7::new_property(
            NULL | SchemaRuleNames,
            default = NULL
        )
    ),
    abstract = TRUE
)

SchemaNodeLeaf <- S7::new_class(
    "SchemaNodeLeaf",
    parent = SchemaNodeCheck,
    validator = function(self) {
        if (schema_spec__kind_is_container(self@value@kind)) {
            return(sprintf(
                "`SchemaNodeLeaf` does not allow container kind `%s`; container kinds are: %s.",
                self@value@kind,
                paste0("'", SCHEMA_SPEC_KINDS_CONTAINER, "'", collapse = ", ")
            ))
        }
    }
)

SchemaNodeContainer <- S7::new_class(
    "SchemaNodeContainer",
    parent = SchemaNodeCheck,
    abstract = TRUE
)

SchemaNodeContainerCmpt <- S7::new_class(
    "SchemaNodeContainerCmpt",
    parent = SchemaNodeContainer,
    properties = list(
        exact = schema_utils__prop_list("SchemaBindingExactCmpt", names = "unnamed", default = list()),
        patterns = schema_utils__prop_list("SchemaBindingPatternCmpt", names = "unnamed", default = list()),
        positions = schema_utils__prop_list("SchemaNode", names = "unnamed", default = list()),
        rest = S7::new_property(NULL | SchemaNode, default = NULL)
    ),
    validator = function(self) {
        if (!schema_spec__kind_is_container(self@value@kind)) {
            return(sprintf(
                "@value requires a container kind; got `%s`. Allowed container kinds are: %s.",
                self@value@kind,
                paste0("'", SCHEMA_SPEC_KINDS_CONTAINER, "'", collapse = ", ")
            ))
        }

        if (length(self@exact)) {
            keys <- unlist(lapply(self@exact, function(x) x@keys), use.names = FALSE)
            msg <- schema_utils__checkmate_result(checkmate::check_character(keys, unique = TRUE), label = "@exact")
            if (!is.null(msg)) {
                return(sprintf("%s ('%s')", msg, keys[duplicated(keys)][[1L]]))
            }
        }

        if (length(self@positions) && !identical(schema_spec__name_type(self@name), "unnamed")) {
            return("`positions` requires `keys$type = 'unnamed'`.")
        }

        if (identical(schema_spec__name_type(self@name), "unnamed") && (length(self@exact) || length(self@patterns))) {
            return("`keys$type = 'unnamed'` only allows `positions` and `rest` constraints.")
        }
    }
)

SchemaNodeRef <- S7::new_class(
    "SchemaNodeRef",
    parent = SchemaNode,
    properties = list(
        ref = schema_utils__prop_ref(null.ok = FALSE)
    )
)

SchemaNodeNary <- S7::new_class(
    "SchemaNodeNary",
    parent = SchemaNode,
    abstract = TRUE
)

SchemaNodeNaryCmpt <- S7::new_class(
    "SchemaNodeNaryCmpt",
    parent = SchemaNodeNary,
    properties = list(
        branches = schema_utils__prop_list("SchemaNode", names = "unnamed", min.len = 1L, default = list())
    ),
    abstract = TRUE
)

SchemaNodeAllCmpt <- S7::new_class(
    "SchemaNodeAllCmpt",
    parent = SchemaNodeNaryCmpt
)

SchemaNodeAnyCmpt <- S7::new_class(
    "SchemaNodeAnyCmpt",
    parent = SchemaNodeNaryCmpt
)

SchemaNodeOneCmpt <- S7::new_class(
    "SchemaNodeOneCmpt",
    parent = SchemaNodeNaryCmpt
)

SchemaNodeNot <- S7::new_class(
    "SchemaNodeNot",
    parent = SchemaNode,
    abstract = TRUE
)

SchemaNodeNotCmpt <- S7::new_class(
    "SchemaNodeNotCmpt",
    parent = SchemaNodeNot,
    properties = list(
        branch = S7::new_property(SchemaNode)
    )
)
# }}}

# schame_spec_node {{{
schema_spec__error <- function(path, message) {
    stop(sprintf("Path at '%s' is invalid:\n- %s", path, message), call. = FALSE)
}

schema_spec__assert <- function(path, what, check) {
    if (!isTRUE(check)) {
        schema_spec__error(path, sprintf("%s: %s", what, check))
    }
}

schema_spec__assert_list <- function(path, what, x, names = "unique", ...) {
    schema_spec__assert(path, what, checkmate::check_list(x, names = names, ...))
}

schema_spec__assert_names <- function(path, what, x, ...) {
    schema_spec__assert(path, what, checkmate::check_names(names(x), ...))
}

schema_spec__rule <- function(x, path) {
    schema_spec__assert_list(path, "'check' rule", x)
    schema_spec__assert_names(path, "'check' rule", x, must.include = "kind")

    args <- if (any(names(x) != "kind")) {
        unclass(x[names(x) != "kind"])
    } else {
        list()
    }

    SchemaRuleCheck(
        kind = x$kind,
        args = args
    )
}

schema_spec__name_rule <- function(x, path) {
    schema_spec__assert_list(path, "'keys' rule", x)
    SchemaRuleNames(args = unclass(x))
}

schema_spec__node_check <- function(x, path, defs, root = FALSE) {
    schema_spec__assert_list(path, "'check'", x)
    schema_spec__assert_names(
        path,
        "'check'",
        x,
        must.include = "check",
        subset.of = c("check", "keys", "fields", "groups", "patterns", "positions", "rest", "description")
    )

    parts <- list(desc = x$description)
    parts$value <- schema_spec__rule(x$check, paste0(path, "$check"))
    if (!is.null(x$keys)) {
        parts$name <- schema_spec__name_rule(x$keys, paste0(path, "$keys"))
    }

    if (!schema_spec__kind_is_container(parts$value@kind)) {
        if (!is.null(x$fields)) {
            schema_spec__error(path, "'fields' is only allowed on container check nodes.")
        }
        if (!is.null(x$groups)) {
            schema_spec__error(path, "'groups' is only allowed on container 'check' nodes.")
        }
        if (!is.null(x$patterns)) {
            schema_spec__error(path, "'patterns' is only allowed on container 'check' nodes.")
        }
        if (!is.null(x$positions)) {
            schema_spec__error(path, "'positions' is only allowed on container 'check' nodes.")
        }
        if (!is.null(x$rest)) {
            schema_spec__error(path, "'rest' is only allowed on container 'check' nodes.")
        }

        return(do.call(SchemaNodeLeaf, parts))
    }

    parts$exact <- c(
        schema_spec__binding_fields(x$fields, paste0(path, "$fields"), defs),
        schema_spec__binding_groups(x$groups, paste0(path, "$groups"), defs)
    )
    parts$patterns <- schema_spec__binding_patterns(x$patterns, paste0(path, "$patterns"), defs)
    parts$positions <- schema_spec__positions(x$positions, paste0(path, "$positions"), defs)

    if (!is.null(x$rest)) {
        parts$rest <- schema_spec__node(x$rest, paste0(path, "$rest"), defs)
    }

    do.call(SchemaNodeContainerCmpt, parts)
}

schema_spec__has_operator <- function(x) {
    any(names(x) %in% SCHEMA_SPEC_OPERATORS)
}

schema_spec__operator <- function(x, path) {
    op <- names(x)
    op <- op[op %in% SCHEMA_SPEC_OPERATORS]

    if (length(op) == 0L) {
        schema_spec__error(
            path,
            sprintf(
                "primary operator: Must be element of set {%s}, but is missing.",
                paste0("'", SCHEMA_SPEC_OPERATORS, "'", collapse = ", ")
            )
        )
    } else if (length(op) > 1L) {
        schema_spec__error(
            path,
            sprintf(
                "primary operator: Must be element of set {%s}, but multiple found: {%s}.",
                paste0("'", SCHEMA_SPEC_OPERATORS, "'", collapse = ", "),
                paste0("'", op, "'", collapse = ", ")
            )
        )
    }

    op
}

schema_spec__binding_fields <- function(fields, path, defs) {
    if (is.null(fields)) {
        return(NULL)
    }

    schema_spec__assert_list(path, "'fields'", fields, types = "list")

    lapply(names(fields), function(name) {
        SchemaBindingExactCmpt(
            keys = name,
            target = schema_spec__node(
                x = fields[[name]],
                path = paste0(path, "$", name),
                defs = defs,
                root = FALSE
            )
        )
    })
}

schema_spec__binding_groups <- function(groups, path, defs) {
    if (is.null(groups)) {
        return(NULL)
    }

    schema_spec__assert_list(path, "'groups'", groups, types = "list", names = "unnamed")

    lapply(seq_along(groups), function(i) {
        group <- groups[[i]]
        loc <- paste0(path, "[", i, "]")

        schema_spec__assert_list(loc, "group item", group)

        schema_spec__assert_names(
            loc,
            "group item",
            group,
            type = "unique",
            must.include = "names",
            subset.of = c("names", setdiff(SCHEMA_SPEC_KEYWORDS, c("version", "$defs")))
        )

        target <- group[names(group) != "names"]
        SchemaBindingExactCmpt(
            keys = group$names,
            target = schema_spec__node(
                x = target,
                path = loc,
                defs = defs,
                root = FALSE
            )
        )
    })
}

schema_spec__binding_patterns <- function(patterns, path, defs) {
    if (is.null(patterns)) {
        return(NULL)
    }

    schema_spec__assert_list(path, "'patterns'", patterns, types = "list", names = "unique")

    lapply(names(patterns), function(pattern) {
        SchemaBindingPatternCmpt(
            pattern = pattern,
            target = schema_spec__node(
                x = patterns[[pattern]],
                path = paste0(path, "$", pattern),
                defs = defs,
                root = FALSE
            )
        )
    })
}

schema_spec__positions <- function(positions, path, defs) {
    if (is.null(positions)) {
        return(NULL)
    }

    schema_spec__assert_list(path, "'positions'", positions, types = "list", names = "unnamed")

    lapply(seq_along(positions), function(i) {
        schema_spec__node(
            x = positions[[i]],
            path = paste0(path, "[", i, "]"),
            defs = defs,
            root = FALSE
        )
    })
}

schema_spec__node_ref <- function(x, path, defs, root = FALSE) {
    schema_spec__assert_list(path, "$`$ref`", x, types = "character")
    schema_spec__assert_names(path, "$`$ref`", x, must.include = "$ref", subset.of = c("$ref", "description"))

    checkmate::assert_character(defs, any.missing = FALSE, min.chars = 1L, names = "unnamed", null.ok = TRUE)
    if (!is.null(defs)) {
        def_name <- sub("^#/\\$defs/", "", x$`$ref`)
        schema_spec__assert(
            path,
            "'$ref' target",
            checkmate::check_choice(def_name, defs)
        )
    }

    SchemaNodeRef(ref = x$`$ref`, desc = x$description)
}

schema_spec__node_branch <- function(x, path, defs, operator) {
    schema_spec__assert_list(path, "branch node", x)

    if (schema_spec__has_operator(x)) {
        schema_spec__node(x, path = path, defs = defs, root = FALSE)
    } else if ("kind" %in% names(x)) {
        if (any(SCHEMA_SPEC_KEYWORDS %in% names(x))) {
            schema_spec__error(
                path,
                sprintf(
                    "- @branches in shorthand check node format must not contain reserved node-level keys or any primary operator, but {%s} %s found.",
                    paste0("'", SCHEMA_SPEC_KEYWORDS[SCHEMA_SPEC_KEYWORDS %in% names(x)], "'", collapse = ","),
                    if (sum(SCHEMA_SPEC_KEYWORDS %in% names(x)) > 1L) "were" else "was"
                )
            )
        }

        schema_spec__node_check(list(check = x), path = path, defs = defs, root = FALSE)
    } else {
        schema_spec__error(
            path,
            "branch node must be a valid schema node with a primary operator or a shorthand 'check' rule"
        )
    }
}

schema_spec__node_nary <- function(x, path, defs, operator, constructor, root = FALSE) {
    schema_spec__assert_list(path, sprintf("'%s' node", operator), x, types = c("list", "character"))
    schema_spec__assert_names(
        path,
        sprintf("'%s' node", operator),
        x,
        type = "unique",
        must.include = operator,
        subset.of = c("description", operator)
    )
    schema_spec__assert_names(
        sprintf("%s$%s", path, operator),
        sprintf("'%s' node", operator),
        x[[operator]],
        type = "unnamed"
    )

    do.call(
        constructor,
        list(
            branches = lapply(seq_along(x[[operator]]), function(i) {
                schema_spec__node_branch(
                    x[[operator]][[i]],
                    path = sprintf("%s$%s[%d]", path, operator, i),
                    defs = defs,
                    operator = operator
                )
            }),
            desc = x$description
        )
    )
}

schema_spec__node_not <- function(x, path, defs, root = FALSE) {
    schema_spec__assert_list(path, "'not' node", x, types = c("list", "character"))
    schema_spec__assert_names(
        path,
        sprintf("'%s' node", "not"),
        x,
        type = "unique",
        must.include = "not",
        subset.of = c("description", "not")
    )

    do.call(
        SchemaNodeNotCmpt,
        list(
            branch = schema_spec__node_branch(
                x$not,
                paste0(path, "$not"),
                defs = defs,
                operator = "not"
            ),
            desc = x$description
        )
    )
}

schema_spec__node <- function(x, path = "$", defs = character(), root = FALSE) {
    if (S7::S7_inherits(x, SchemaNode)) {
        return(x)
    }

    schema_spec__assert_list(path, "schema node", x)
    schema_spec__assert_names(path, "schema node", x)
    if (!root && !is.null(x$`$defs`)) {
        schema_spec__error(path, "`$defs` is only allowed at the root schema document.")
    }

    switch(
        schema_spec__operator(x, path),
        check = schema_spec__node_check(x, path, defs = defs, root = root),
        `$ref` = schema_spec__node_ref(x, path, defs = defs, root = root),
        all = schema_spec__node_nary(
            x,
            path,
            defs = defs,
            operator = "all",
            constructor = SchemaNodeAllCmpt,
            root = root
        ),
        any = schema_spec__node_nary(
            x,
            path,
            defs = defs,
            operator = "any",
            constructor = SchemaNodeAnyCmpt,
            root = root
        ),
        one = schema_spec__node_nary(
            x,
            path,
            defs = defs,
            operator = "one",
            constructor = SchemaNodeOneCmpt,
            root = root
        ),
        not = schema_spec__node_not(x, path, defs = defs, root = root),
        schema_spec__error(path, "unsupported primary operator.")
    )
}
# }}}

# as.list.SchemaSpec {{{
S7::method(as.list, SchemaBindingExact) <- function(x, ...) {
    out <- list()
    if (length(x@keys) == 1L) {
        out$fields <- list()
        out$fields[[x@keys]] <- as.list(x@target)
    } else {
        out$groups <- c(list(names = x@keys), as.list(x@target))
    }
    out
}

S7::method(as.list, SchemaBindingPattern) <- function(x, ...) {
    out <- list(patterns = list())
    out$patterns[[x@pattern]] <- as.list(x@target)
    out
}

S7::method(as.list, SchemaRuleCheck) <- function(x, ...) {
    schema_utils__as_list_rule(x)
}

S7::method(as.list, SchemaRuleNames) <- function(x, ...) {
    schema_utils__as_list_rule_names(x)
}

S7::method(as.list, SchemaNodeLeaf) <- function(x, ...) {
    out <- list(check = as.list(x@value))
    keys <- schema_utils__keys_as_list(x@name)
    if (!is.null(keys)) {
        out$keys <- keys
    }
    schema_utils__as_list_add_desc(out, x)
}

S7::method(as.list, SchemaNodeContainerCmpt) <- function(x, ...) {
    out <- list(check = as.list(x@value))
    keys <- schema_utils__keys_as_list(x@name)
    if (!is.null(keys)) {
        out$keys <- keys
    }

    bindings <- lapply(x@exact, as.list)
    fields <- unlist(lapply(bindings, "[[", "fields"), recursive = FALSE)
    groups <- lapply(bindings, "[[", "groups")
    groups <- groups[!vapply(groups, is.null, logical(1L))]
    if (length(fields)) {
        out$fields <- fields
    }
    if (length(groups)) {
        out$groups <- groups
    }
    patterns <- unlist(lapply(lapply(x@patterns, as.list), "[[", "patterns"), recursive = FALSE)
    if (length(patterns)) {
        out$patterns <- patterns
    }
    if (length(x@positions)) {
        out$positions <- lapply(x@positions, as.list)
    }
    if (!is.null(x@rest)) {
        out$rest <- as.list(x@rest)
    }

    schema_utils__as_list_add_desc(out, x)
}

S7::method(as.list, SchemaNodeRef) <- function(x, ...) {
    out <- list()
    out[["$ref"]] <- x@ref
    schema_utils__as_list_add_desc(out, x)
}

S7::method(as.list, SchemaNodeAllCmpt) <- function(x, ...) {
    schema_utils__as_list_nary(x, "all")
}

S7::method(as.list, SchemaNodeAnyCmpt) <- function(x, ...) {
    schema_utils__as_list_nary(x, "any")
}

S7::method(as.list, SchemaNodeOneCmpt) <- function(x, ...) {
    schema_utils__as_list_nary(x, "one")
}

S7::method(as.list, SchemaNodeNotCmpt) <- function(x, ...) {
    out <- list(not = as.list(x@branch))
    schema_utils__as_list_add_desc(out, x)
}
# }}}

# schema_utils__as_json.SchemaSpec {{{
S7::method(schema_utils__as_json, SchemaSpec) <- function(x, pretty = TRUE, auto_unbox = TRUE) {
    schema_utils__as_json_impl(x, pretty = pretty, auto_unbox = auto_unbox)
}
# }}}

S7::method(print, SchemaSpec) <- function(x, ..., pretty = TRUE, auto_unbox = TRUE) {
    schema_utils__cat_json(x, ..., pretty = pretty, auto_unbox = auto_unbox)
}


# -------------------- schema-doc.R

# SchemaDoc {{{
SchemaDoc <- S7::new_class(
    "SchemaDoc",
    parent = SchemaSpec,
    properties = list(
        version = schema_utils__prop_string(null.ok = TRUE),
        path = schema_utils__prop_string(),
        root = S7::new_property(SchemaNode),
        defs = schema_utils__prop_list("SchemaNode")
    )
)
# }}}

# schema_doc {{{
schema_doc__defs <- function(x, path = "$`$defs`") {
    if (!length(x)) {
        return(stats::setNames(list(), character()))
    }

    schema_spec__assert_list(path, "'$defs'", x, types = "list", names = "unique")
    nms <- names(x)
    if (any(grepl("/", nms, fixed = TRUE))) {
        schema_spec__error(path, "'$defs': Names must not contain '/'.")
    }

    stats::setNames(
        lapply(nms, function(name) {
            schema_spec__node(
                x[[name]],
                path = sprintf("%s[['%s']]", path, name),
                defs = nms,
                root = FALSE
            )
        }),
        nms
    )
}

#' Parse schema documents
#'
#' `schema_doc()` parses a schema DSL list into a schemate schema document
#' object.
#'
#' Normal users usually create schema documents with `schema_infer()`,
#' `schema_read()`, or the edit helpers. Use `schema_doc()` when you are
#' hand-authoring a schema as an R list.
#'
#' @param x A schema DSL list or an existing schemate schema document.
#' @param path Optional source path stored as runtime metadata.
#'
#' @return A schemate schema document object.
#'
#' @examples
#' doc <- schema_doc(list(check = list(kind = "string", min.chars = 1)))
#' doc
#'
#' schema_validate(doc, "ok")
#' schema_validate(doc, 1L, mode = "check")
#'
#' @noRd
schema_doc <- function(x, path = NULL) {
    if (S7::S7_inherits(x, SchemaDoc)) {
        return(x)
    }

    schema_spec__assert_list("$", "schema document", x, names = "unique")
    schema_spec__assert_names("$", "schema document", x, subset.of = SCHEMA_SPEC_KEYWORDS)

    defs <- schema_doc__defs(x$`$defs`)

    root <- x[!names(x) %in% c("$defs", "version")]
    if (!length(root)) {
        schema_spec__error("$", "'root': Schema document must contain a root schema node.")
    }

    SchemaDoc(
        path = path,
        version = x$version,
        root = schema_spec__node(root, path = "$", defs = names(defs), root = TRUE),
        defs = defs
    )
}
# }}}

# as.list.SchemaDoc {{{
S7::method(as.list, SchemaDoc) <- function(x, ...) {
    # Top-level serialization contract for SchemaDoc:
    # 1. `version` first when present
    # 2. root `description` next when present
    # 3. `$defs` next when present
    # 4. serialized root operator-specific entries last
    # `path` is runtime metadata and is intentionally excluded.
    out <- list()
    root <- as.list(x@root)

    if (!is.null(x@version)) {
        out$version <- x@version
    }

    if ("description" %in% names(root)) {
        out$description <- root$description
        root$description <- NULL
    }

    if (length(x@defs)) {
        defs <- stats::setNames(lapply(x@defs, as.list), names(x@defs))
        out$`$defs` <- defs
    }

    out <- c(out, root)

    out
}
# }}}


# -------------------- schema-compact.R

schema_compact__normalize_checkmate_args <- function(fun, args) {
    if (!length(args)) {
        return(list())
    }

    defaults <- as.list(formals(fun))
    matched <- match.call(
        definition = fun,
        call = as.call(c(list(quote(check), quote(.x)), args)),
        expand.dots = TRUE
    )
    matched <- as.list(matched)[-1L]
    matched$x <- NULL

    out <- list()
    for (name in names(matched)) {
        if (name %in% names(defaults) && identical(matched[[name]], defaults[[name]])) {
            next
        }
        out[[name]] <- matched[[name]]
    }

    out
}

schema_compact__normalize_check_args <- function(kind, args) {
    fun <- tryCatch(
        schema_utils__checkmate_fun(kind),
        error = function(e) NULL
    )
    if (is.null(fun)) {
        return(args)
    }

    schema_compact__normalize_checkmate_args(fun, args)
}

schema_compact__normalize_check_rule <- function(x) {
    if (!is.list(x) || is.null(x$kind)) {
        return(x)
    }

    c(
        list(kind = x$kind),
        schema_compact__normalize_check_args(
            kind = x$kind,
            args = x[names(x) != "kind"]
        )
    )
}

schema_compact__normalize_names_args <- function(args) {
    schema_compact__normalize_checkmate_args(checkmate::check_names, args)
}

schema_compact__normalize_names_rule <- function(x) {
    if (!is.list(x)) {
        return(x)
    }

    schema_compact__normalize_names_args(x)
}

schema_compact__normalize_schema_list <- function(x) {
    if (!is.list(x)) {
        return(x)
    }

    out <- lapply(x, schema_compact__normalize_schema_list)
    if (!is.null(out$check)) {
        out$check <- schema_compact__normalize_check_rule(out$check)
    }
    if (!is.null(out$keys)) {
        out$keys <- schema_compact__normalize_names_rule(out$keys)
    }
    out
}

schema_compact__dedupe_equivalent_nodes <- function(x) {
    if (!length(x)) {
        return(x)
    }

    x[!duplicated(lapply(x, function(node) schema_compact__normalize_schema_list(as.list(node))))]
}

schema_compact__same <- S7::new_generic(
    "schema_compact__same",
    c("x", "y"),
    function(x, y) S7::S7_dispatch()
)

schema_compact__same_list <- function(x, y) {
    if (length(x) != length(y)) {
        return(FALSE)
    }

    if (!length(x)) {
        return(TRUE)
    }

    all(vapply(
        seq_along(x),
        function(i) schema_compact__same(x[[i]], y[[i]]),
        logical(1L)
    ))
}

schema_compact__same_optional <- function(x, y) {
    if (is.null(x) || is.null(y)) {
        return(is.null(x) && is.null(y))
    }

    schema_compact__same(x, y)
}

schema_compact__same_leaf <- function(x, y) {
    identical(x@desc, y@desc) &&
        schema_compact__same(x@value, y@value) &&
        schema_compact__same_optional(x@name, y@name)
}

schema_compact__same_ref <- function(x, y) {
    identical(x@desc, y@desc) &&
        identical(x@ref, y@ref)
}

schema_compact__same_container <- function(x, y) {
    identical(x@desc, y@desc) &&
        schema_compact__same(x@value, y@value) &&
        schema_compact__same_optional(x@name, y@name) &&
        schema_compact__same_list(x@exact, y@exact) &&
        schema_compact__same_list(x@patterns, y@patterns) &&
        schema_compact__same_list(x@positions, y@positions) &&
        schema_compact__same_optional(x@rest, y@rest)
}

schema_compact__same_nary <- function(x, y) {
    identical(x@desc, y@desc) &&
        schema_compact__same_list(x@branches, y@branches)
}

schema_compact__same_not <- function(x, y) {
    identical(x@desc, y@desc) &&
        schema_compact__same(x@branch, y@branch)
}

S7::method(schema_compact__same, list(SchemaSpec, SchemaSpec)) <- function(x, y) FALSE
S7::method(schema_compact__same, list(SchemaRuleCheck, SchemaRuleCheck)) <- function(x, y) {
    if (!identical(x@kind, y@kind)) {
        return(FALSE)
    }
    if (identical(x@args, y@args)) {
        return(TRUE)
    }

    identical(
        schema_compact__normalize_check_args(x@kind, x@args),
        schema_compact__normalize_check_args(y@kind, y@args)
    )
}
S7::method(schema_compact__same, list(SchemaRuleNames, SchemaRuleNames)) <- function(x, y) {
    if (identical(x@args, y@args)) {
        return(TRUE)
    }

    identical(
        schema_compact__normalize_names_args(x@args),
        schema_compact__normalize_names_args(y@args)
    )
}
S7::method(schema_compact__same, list(SchemaBindingExactCmpt, SchemaBindingExactCmpt)) <- function(x, y) {
    identical(x@keys, y@keys) &&
        schema_compact__same(x@target, y@target)
}
S7::method(schema_compact__same, list(SchemaBindingPatternCmpt, SchemaBindingPatternCmpt)) <- function(x, y) {
    identical(x@pattern, y@pattern) &&
        schema_compact__same(x@target, y@target)
}
S7::method(schema_compact__same, list(SchemaNodeLeaf, SchemaNodeLeaf)) <- schema_compact__same_leaf
S7::method(schema_compact__same, list(SchemaNodeRef, SchemaNodeRef)) <- schema_compact__same_ref
S7::method(schema_compact__same, list(SchemaNodeContainerCmpt, SchemaNodeContainerCmpt)) <-
    schema_compact__same_container
S7::method(schema_compact__same, list(SchemaNodeAllCmpt, SchemaNodeAllCmpt)) <- schema_compact__same_nary
S7::method(schema_compact__same, list(SchemaNodeAnyCmpt, SchemaNodeAnyCmpt)) <- schema_compact__same_nary
S7::method(schema_compact__same, list(SchemaNodeOneCmpt, SchemaNodeOneCmpt)) <- schema_compact__same_nary
S7::method(schema_compact__same, list(SchemaNodeNotCmpt, SchemaNodeNotCmpt)) <- schema_compact__same_not

schema_compact__find_exact_group <- function(grouped, target) {
    for (i in seq_along(grouped)) {
        if (schema_compact__same(grouped[[i]]$target, target)) {
            return(i)
        }
    }

    NA_integer_
}

schema_compact__materialize_exact_groups <- function(grouped) {
    unname(lapply(grouped, function(group) {
        SchemaBindingExactCmpt(
            keys = unique(unlist(group$keys, use.names = FALSE)),
            target = group$target
        )
    }))
}

schema_compact__group_exact_bindings <- function(exact) {
    grouped <- list()
    for (binding in exact) {
        index <- schema_compact__find_exact_group(grouped, binding@target)
        if (is.na(index)) {
            grouped[[length(grouped) + 1L]] <- list(keys = list(), target = binding@target)
            index <- length(grouped)
        }
        grouped[[index]]$keys[[length(grouped[[index]]$keys) + 1L]] <- binding@keys
    }

    schema_compact__materialize_exact_groups(grouped)
}

schema_compact__compact_exact_bindings <- function(exact, arrays, groups, name) {
    if (!length(exact)) {
        return(list())
    }

    should_group <- groups && !identical(schema_compact__name_type(name), "unnamed")
    if (!should_group) {
        out <- vector("list", length(exact))
        for (i in seq_along(exact)) {
            binding <- exact[[i]]
            out[[i]] <- SchemaBindingExactCmpt(
                keys = binding@keys,
                target = schema_compact__node(binding@target, arrays = arrays, groups = groups)
            )
        }
        return(out)
    }

    grouped <- list()
    for (binding in exact) {
        target <- schema_compact__node(binding@target, arrays = arrays, groups = groups)
        index <- schema_compact__find_exact_group(grouped, target)
        if (is.na(index)) {
            grouped[[length(grouped) + 1L]] <- list(keys = list(), target = target)
            index <- length(grouped)
        }
        grouped[[index]]$keys[[length(grouped[[index]]$keys) + 1L]] <- binding@keys
    }

    schema_compact__materialize_exact_groups(grouped)
}

schema_compact__name_type <- function(x) {
    if (is.null(x)) {
        return(NA_character_)
    }

    schema_utils__coalesce(x@args$type, NA_character_)
}

schema_compact__name_required <- function(x) {
    if (is.null(x)) {
        return(character())
    }

    if (!is.null(x@args$identical.to)) {
        return(x@args$identical.to)
    }

    schema_utils__coalesce(x@args$must.include, character())
}

schema_compact__names_mergeable <- function(x) {
    types <- vapply(x, schema_compact__name_type, character(1L), USE.NAMES = FALSE)
    types <- types[!is.na(types)]

    if (!length(types)) {
        return(TRUE)
    }

    all(types == types[[1L]])
}

schema_compact__merge_name <- function(x) {
    x <- Filter(Negate(is.null), x)
    if (!length(x)) {
        return(NULL)
    }

    types <- vapply(x, schema_compact__name_type, character(1L), USE.NAMES = FALSE)
    types <- types[!is.na(types)]
    if (length(types) && all(types == types[[1L]]) && identical(types[[1L]], "unnamed")) {
        return(SchemaRuleNames(args = list(type = "unnamed")))
    }

    exact <- lapply(x, function(rule) rule@args$identical.to)
    if (all(!vapply(exact, is.null, logical(1L))) && all(vapply(exact[-1L], identical, logical(1L), exact[[1L]]))) {
        return(SchemaRuleNames(args = list(identical.to = exact[[1L]])))
    }

    required <- lapply(x, schema_compact__name_required)
    must_include <- Reduce(intersect, required)
    args <- list(type = "named")
    if (length(must_include)) {
        args$must.include <- must_include
    }
    SchemaRuleNames(args = args)
}

schema_compact__binding_field_map <- function(exact) {
    out <- list()
    for (binding in exact) {
        for (key in binding@keys) {
            out[[key]] <- binding@target
        }
    }

    out
}

schema_compact__merge_node_options <- function(nodes, arrays, groups) {
    nodes <- schema_compact__dedupe_equivalent_nodes(nodes)
    if (!length(nodes)) {
        return(NULL)
    }
    if (length(nodes) == 1L) {
        return(nodes[[1L]])
    }

    schema_compact__compact_any(nodes, desc = NULL, arrays = arrays, groups = groups)
}

schema_compact__merge_field_maps <- function(maps, arrays, groups) {
    keys <- unique(unlist(lapply(maps, names), use.names = FALSE))
    if (!length(keys)) {
        return(list())
    }

    unname(lapply(keys, function(key) {
        targets <- Filter(
            Negate(is.null),
            lapply(maps, function(map) map[[key]])
        )
        SchemaBindingExactCmpt(
            keys = key,
            target = schema_compact__merge_node_options(targets, arrays = arrays, groups = groups)
        )
    }))
}

schema_compact__merge_rest <- function(x, arrays, groups) {
    rest <- Filter(Negate(is.null), lapply(x, function(node) node@rest))
    if (!length(rest)) {
        return(NULL)
    }

    schema_compact__merge_node_options(rest, arrays = arrays, groups = groups)
}

schema_compact__containers_can_merge <- function(x, y) {
    schema_compact__same(x@value, y@value) &&
        schema_compact__names_mergeable(list(x@name, y@name)) &&
        schema_compact__same_list(x@patterns, y@patterns) &&
        schema_compact__same_list(x@positions, y@positions)
}

schema_compact__merge_containers <- function(x, arrays, groups) {
    first <- x[[1L]]
    exact <- schema_compact__merge_field_maps(
        lapply(x, function(node) schema_compact__binding_field_map(node@exact)),
        arrays = arrays,
        groups = groups
    )

    node <- SchemaNodeContainerCmpt(
        value = first@value,
        name = schema_compact__merge_name(lapply(x, function(node) node@name)),
        exact = exact,
        patterns = first@patterns,
        positions = first@positions,
        rest = schema_compact__merge_rest(x, arrays = arrays, groups = groups),
        # Descriptions are not part of merge compatibility; keep the first one.
        desc = first@desc
    )

    schema_compact__compact_container_groups(node, groups = groups)
}

schema_compact__merge_compatible_containers <- function(branches, arrays, groups) {
    used <- rep(FALSE, length(branches))
    out <- list()

    for (i in seq_along(branches)) {
        if (used[[i]]) {
            next
        }

        branch <- branches[[i]]
        if (!S7::S7_inherits(branch, SchemaNodeContainerCmpt)) {
            out[[length(out) + 1L]] <- branch
            used[[i]] <- TRUE
            next
        }

        idx <- i
        if (i < length(branches)) {
            for (j in seq.int(i + 1L, length(branches))) {
                if (
                    !used[[j]] &&
                        S7::S7_inherits(branches[[j]], SchemaNodeContainerCmpt) &&
                        schema_compact__containers_can_merge(branch, branches[[j]])
                ) {
                    idx <- c(idx, j)
                }
            }
        }

        used[idx] <- TRUE
        out[[length(out) + 1L]] <- if (length(idx) == 1L) {
            branch
        } else {
            schema_compact__merge_containers(branches[idx], arrays = arrays, groups = groups)
        }
    }

    out
}

schema_compact__compact_any <- function(branches, desc, arrays, groups) {
    branches <- schema_compact__dedupe_equivalent_nodes(branches)
    if (arrays) {
        branches <- schema_compact__merge_compatible_containers(branches, arrays = arrays, groups = groups)
        branches <- schema_compact__dedupe_equivalent_nodes(branches)
    }

    if (length(branches) == 1L && is.null(desc)) {
        return(branches[[1L]])
    }

    SchemaNodeAnyCmpt(branches = branches, desc = desc)
}

schema_compact__compact_container_groups <- function(node, groups) {
    if (!groups || !length(node@exact) || identical(schema_compact__name_type(node@name), "unnamed")) {
        return(node)
    }

    S7::set_props(node, exact = schema_compact__group_exact_bindings(node@exact))
}

schema_compact__node <- S7::new_generic(
    "schema_compact__node",
    "node",
    function(node, arrays, groups) S7::S7_dispatch()
)

S7::method(schema_compact__node, SchemaNodeLeaf) <- function(node, arrays, groups) {
    node
}

S7::method(schema_compact__node, SchemaNodeRef) <- function(node, arrays, groups) {
    node
}

S7::method(schema_compact__node, SchemaNodeContainerCmpt) <- function(node, arrays, groups) {
    exact <- schema_compact__compact_exact_bindings(
        node@exact,
        arrays = arrays,
        groups = groups,
        name = node@name
    )
    patterns <- lapply(node@patterns, function(binding) {
        SchemaBindingPatternCmpt(
            pattern = binding@pattern,
            target = schema_compact__node(binding@target, arrays = arrays, groups = groups)
        )
    })
    positions <- lapply(node@positions, schema_compact__node, arrays = arrays, groups = groups)
    rest <- if (is.null(node@rest)) {
        NULL
    } else {
        schema_compact__node(node@rest, arrays = arrays, groups = groups)
    }

    SchemaNodeContainerCmpt(
        value = node@value,
        name = node@name,
        exact = exact,
        patterns = patterns,
        positions = positions,
        rest = rest,
        desc = node@desc
    )
}

S7::method(schema_compact__node, SchemaNodeAllCmpt) <- function(node, arrays, groups) {
    SchemaNodeAllCmpt(
        branches = lapply(node@branches, schema_compact__node, arrays = arrays, groups = groups),
        desc = node@desc
    )
}

S7::method(schema_compact__node, SchemaNodeAnyCmpt) <- function(node, arrays, groups) {
    branches <- lapply(node@branches, schema_compact__node, arrays = arrays, groups = groups)
    schema_compact__compact_any(branches, desc = node@desc, arrays = arrays, groups = groups)
}

S7::method(schema_compact__node, SchemaNodeOneCmpt) <- function(node, arrays, groups) {
    SchemaNodeOneCmpt(
        branches = lapply(node@branches, schema_compact__node, arrays = arrays, groups = groups),
        desc = node@desc
    )
}

S7::method(schema_compact__node, SchemaNodeNotCmpt) <- function(node, arrays, groups) {
    SchemaNodeNotCmpt(
        branch = schema_compact__node(node@branch, arrays = arrays, groups = groups),
        desc = node@desc
    )
}

S7::method(schema_compact__node, SchemaNode) <- function(node, arrays, groups) {
    stop("Unsupported schema node.", call. = FALSE)
}

S7::method(schema_compact__node, S7::class_any) <- function(node, arrays, groups) {
    stop("Unsupported schema node.", call. = FALSE)
}

#' Compact a schema document
#'
#' `schema_compact()` simplifies schema documents produced by inference or
#' hand-authoring. It can merge observed array element alternatives and group
#' sibling fields that share identical schemas.
#'
#' @param x A `SchemaDoc` or raw schema DSL list.
#' @param arrays Whether to merge compatible `any` branches, especially the
#'   observed element alternatives produced by `schema_infer(arrays = "rest")`.
#' @param groups Whether to combine sibling fields with identical schemas into
#'   `groups`.
#'
#' @return A compacted `SchemaDoc`.
#'
#' @examples
#' schema <- schema_infer(
#'     list(items = list(list(id = 1L, name = "a"), list(id = 2L, label = "b"))),
#'     keys = "named",
#'     arrays = "rest"
#' )
#' schema
#'
#' schema_compact(schema)
#'
#' @noRd
schema_compact <- function(x, arrays = TRUE, groups = TRUE) {
    checkmate::assert_flag(arrays)
    checkmate::assert_flag(groups)

    doc <- schema_doc(x)
    defs <- lapply(doc@defs, schema_compact__node, arrays = arrays, groups = groups)

    SchemaDoc(
        version = doc@version,
        path = doc@path,
        root = schema_compact__node(doc@root, arrays = arrays, groups = groups),
        defs = defs
    )
}


# -------------------- schema-edit.R

SCHEMA_EDIT_RESERVED_TOKENS <- c(
    "fields",
    "defs",
    "all",
    "any",
    "one",
    "not",
    "groups",
    "patterns",
    "positions",
    "rest",
    "check",
    "keys",
    "description",
    "version"
)

schema_edit__is_reserved_token <- function(token) {
    checkmate::test_choice(token, SCHEMA_EDIT_RESERVED_TOKENS)
}

schema_edit__quote_segment <- function(x) {
    x <- gsub("\\", "\\\\", x, fixed = TRUE)
    x <- gsub("`", "\\`", x, fixed = TRUE)
    paste0("`", x, "`")
}

schema_edit__path_segment <- function(x) {
    checkmate::assert_string(x, min.chars = 1L)
    if (grepl("^[A-Za-z.][A-Za-z0-9_.]*$", x, useBytes = TRUE)) {
        return(x)
    }

    schema_edit__quote_segment(x)
}

schema_edit__path_append <- function(path, ...) {
    tokens <- list(...)
    if (!length(tokens)) {
        return(path)
    }

    for (token in tokens) {
        segment <- schema_edit__path_segment(token)
        if (identical(path, "$")) {
            path <- paste0("$", segment)
        } else {
            path <- paste0(path, "$", segment)
        }
    }

    path
}

schema_edit__path_append_field <- function(path, name) {
    if (schema_edit__is_reserved_token(name)) {
        return(schema_edit__path_append(path, "fields", name))
    }

    schema_edit__path_append(path, name)
}

schema_edit__path_append_index <- function(path, token, index) {
    paste0(schema_edit__path_append(path, token), "[", index, "]")
}

schema_edit__parse_quoted_segment <- function(path, pos) {
    n <- nchar(path)
    chars <- character()
    pos <- pos + 1L

    while (pos <= n) {
        chr <- substring(path, pos, pos)

        if (identical(chr, "`")) {
            segment <- paste0(chars, collapse = "")
            if (!nzchar(segment)) {
                stop(sprintf("`path` contains an empty quoted segment near `%s`.", substring(path, pos)), call. = FALSE)
            }
            return(list(segment = segment, pos = pos + 1L))
        }

        if (identical(chr, "\\")) {
            if (pos == n) {
                stop(sprintf("Unsupported path escape near `%s`.", substring(path, pos)), call. = FALSE)
            }
            next_chr <- substring(path, pos + 1L, pos + 1L)
            if (!next_chr %in% c("`", "\\")) {
                stop(sprintf("Unsupported path escape near `%s`.", substring(path, pos)), call. = FALSE)
            }
            chars[[length(chars) + 1L]] <- next_chr
            pos <- pos + 2L
            next
        }

        chars[[length(chars) + 1L]] <- chr
        pos <- pos + 1L
    }

    stop(sprintf("Unterminated quoted path segment near `%s`.", substring(path, pos)), call. = FALSE)
}

schema_edit__parse_path <- function(path) {
    checkmate::assert_string(path, min.chars = 1L)
    if (!startsWith(path, "$")) {
        stop("`path` must start with `$`.", call. = FALSE)
    }
    if (identical(path, "$")) {
        return(list())
    }

    tokens <- list()
    pos <- 2L
    n <- nchar(path)

    while (pos <= n) {
        chr <- substring(path, pos, pos)

        if (identical(chr, "$")) {
            if (pos == 2L || pos == n || substring(path, pos + 1L, pos + 1L) %in% c("$", "[")) {
                stop(sprintf("`path` contains an empty segment near `%s`.", substring(path, pos)), call. = FALSE)
            }
            pos <- pos + 1L
            next
        }

        if (identical(chr, "`")) {
            quoted <- schema_edit__parse_quoted_segment(path, pos)
            tokens[[length(tokens) + 1L]] <- quoted$segment
            pos <- quoted$pos
            if (pos <= n && !(substring(path, pos, pos) %in% c("$", "["))) {
                stop(sprintf("Unsupported path segment near `%s`.", substring(path, pos)), call. = FALSE)
            }
            next
        }

        if (identical(chr, "[")) {
            if (!length(tokens)) {
                stop(sprintf("Unsupported path index near `%s`.", substring(path, pos)), call. = FALSE)
            }
            index_text <- substring(path, pos)
            match <- regexec("^\\[([0-9]+)\\]", index_text)
            hit <- regmatches(index_text, match)[[1L]]
            if (!length(hit)) {
                stop(sprintf("Unsupported path index near `%s`.", substring(path, pos)), call. = FALSE)
            }
            tokens[[length(tokens) + 1L]] <- as.integer(hit[[2L]])
            pos <- pos + nchar(hit[[1L]])
            next
        }

        start <- pos
        while (pos <= n && !(substring(path, pos, pos) %in% c("$", "["))) {
            pos <- pos + 1L
        }
        segment <- substring(path, start, pos - 1L)
        if (!nzchar(segment)) {
            stop(sprintf("Unsupported path segment near `%s`.", substring(path, start)), call. = FALSE)
        }
        tokens[[length(tokens) + 1L]] <- segment
    }

    tokens
}

schema_edit__ref_value <- function(x) {
    checkmate::assert_string(x, min.chars = 1L)

    if (grepl("^#/\\$defs/[^/]+$", x)) {
        return(x)
    }

    if (grepl("/", x, fixed = TRUE)) {
        stop("`name` must be a definition name or a local ref of the form `#/$defs/name`.", call. = FALSE)
    }

    paste0("#/$defs/", x)
}

schema_edit__abort_with_context <- function(context, error) {
    message <- conditionMessage(error)
    if (startsWith(message, context)) {
        stop(message, call. = FALSE)
    }
    stop(sprintf("%s\n%s", context, message), call. = FALSE)
}

schema_edit__as_node <- function(x, defs, path, context = sprintf("Invalid schema fragment at path `%s`.", path)) {
    tryCatch(
        {
            if (S7::S7_inherits(x, SchemaNode)) {
                return(x)
            }
            schema_spec__node(x, path = path, defs = defs, root = FALSE)
        },
        error = function(e) {
            schema_edit__abort_with_context(context, e)
        }
    )
}

schema_edit__as_group_binding <- function(
    x,
    defs,
    path,
    context = sprintf("Invalid schema group at path `%s`.", path)
) {
    tryCatch(
        schema_spec__binding_groups(list(x), path = path, defs = defs)[[1L]],
        error = function(e) {
            schema_edit__abort_with_context(context, e)
        }
    )
}

schema_edit__field_binding_index <- function(bindings, name) {
    idx <- which(vapply(
        bindings,
        function(binding) name %in% binding@keys,
        logical(1L)
    ))

    if (!length(idx)) {
        return(NA_integer_)
    }

    idx[[1L]]
}

schema_edit__exact_slice <- function(bindings, from, to) {
    if (from > to) {
        return(list())
    }

    bindings[from:to]
}

schema_edit__exact_binding <- function(keys, target) {
    if (!length(keys)) {
        return(NULL)
    }

    list(SchemaBindingExactCmpt(keys = keys, target = target))
}

schema_edit__replace_field_binding <- function(bindings, index, name, target) {
    binding <- bindings[[index]]
    pos <- match(name, binding@keys)
    if (is.na(pos)) {
        stop(sprintf("Field `%s` does not exist.", name), call. = FALSE)
    }

    remaining <- binding@keys[-pos]
    shared <- schema_edit__exact_binding(remaining, binding@target)
    field <- schema_edit__exact_binding(name, target)

    c(
        schema_edit__exact_slice(bindings, 1L, index - 1L),
        shared,
        field,
        schema_edit__exact_slice(bindings, index + 1L, length(bindings))
    )
}

schema_edit__delete_field_binding <- function(bindings, index, name) {
    binding <- bindings[[index]]
    pos <- match(name, binding@keys)
    if (is.na(pos)) {
        stop(sprintf("Field `%s` does not exist.", name), call. = FALSE)
    }

    remaining <- binding@keys[-pos]
    replacement <- schema_edit__exact_binding(remaining, binding@target)
    c(
        schema_edit__exact_slice(bindings, 1L, index - 1L),
        replacement,
        schema_edit__exact_slice(bindings, index + 1L, length(bindings))
    )
}

schema_edit__node_refs <- function(node) {
    if (S7::S7_inherits(node, SchemaNodeRef)) {
        return(node@ref)
    }
    if (S7::S7_inherits(node, SchemaNodeContainerCmpt)) {
        refs <- unlist(
            lapply(node@exact, function(binding) schema_edit__node_refs(binding@target)),
            use.names = FALSE
        )
        refs <- c(
            refs,
            unlist(lapply(node@patterns, function(binding) schema_edit__node_refs(binding@target)), use.names = FALSE)
        )
        refs <- c(refs, unlist(lapply(node@positions, schema_edit__node_refs), use.names = FALSE))
        if (!is.null(node@rest)) {
            refs <- c(refs, schema_edit__node_refs(node@rest))
        }
        return(refs)
    }
    if (S7::S7_inherits(node, SchemaNodeNaryCmpt)) {
        return(unlist(lapply(node@branches, schema_edit__node_refs), use.names = FALSE))
    }
    if (S7::S7_inherits(node, SchemaNodeNotCmpt)) {
        return(schema_edit__node_refs(node@branch))
    }

    character()
}

schema_edit__update_node <- function(node, ...) {
    S7::set_props(node, ...)
}

schema_edit__path_not_found <- function(path) {
    stop(sprintf("`path` does not exist: %s", path), call. = FALSE)
}

schema_edit__modify_container_child <- function(node, kind, key, tokens, fn, path) {
    checkmate::assert_choice(kind, c("field", "group"))

    if (identical(kind, "field")) {
        if (!is.character(key)) {
            schema_edit__path_not_found(path)
        }

        index <- schema_edit__field_binding_index(node@exact, key)
        if (is.na(index)) {
            schema_edit__path_not_found(path)
        }
    } else {
        if (!is.numeric(key)) {
            schema_edit__path_not_found(path)
        }

        group_index <- which(vapply(node@exact, function(binding) length(binding@keys) > 1L, logical(1L)))
        if (key < 1L || key > length(group_index)) {
            schema_edit__path_not_found(path)
        }
        index <- group_index[[key]]
    }

    exact <- node@exact
    target <- schema_edit__modify_tree(exact[[index]]@target, tokens, fn, path)
    exact <- if (identical(kind, "field")) {
        schema_edit__replace_field_binding(exact, index, key, target)
    } else {
        exact[[index]] <- SchemaBindingExactCmpt(
            keys = exact[[index]]@keys,
            target = target
        )
        exact
    }
    schema_edit__update_node(node, exact = exact)
}

schema_edit__modify_tree <- S7::new_generic(
    "schema_edit__modify_tree",
    "node",
    function(node, tokens, fn, path) {
        if (!length(tokens)) {
            return(fn(node))
        }
        S7::S7_dispatch()
    }
)

S7::method(schema_edit__modify_tree, SchemaNode) <- function(node, tokens, fn, path) {
    schema_edit__path_not_found(path)
}

S7::method(schema_edit__modify_tree, SchemaNodeContainerCmpt) <- function(node, tokens, fn, path) {
    token <- tokens[[1L]]
    rest <- tokens[-1L]

    if (is.character(token) && token %in% c("fields", "groups")) {
        kind <- if (identical(token, "fields")) "field" else "group"
        if (!length(rest) || (identical(kind, "field") && !is.character(rest[[1L]]))) {
            schema_edit__path_not_found(path)
        }
        return(schema_edit__modify_container_child(node, kind, rest[[1L]], rest[-1L], fn, path))
    }

    if (is.character(token) && identical(token, "rest")) {
        if (is.null(node@rest)) {
            schema_edit__path_not_found(path)
        }
        return(schema_edit__update_node(
            node,
            rest = schema_edit__modify_tree(node@rest, rest, fn, path)
        ))
    }

    if (is.character(token) && identical(token, "patterns")) {
        if (!length(rest) || !is.character(rest[[1L]])) {
            schema_edit__path_not_found(path)
        }
        pattern <- rest[[1L]]
        index <- which(vapply(node@patterns, function(binding) identical(binding@pattern, pattern), logical(1L)))
        if (!length(index)) {
            schema_edit__path_not_found(path)
        }

        patterns <- node@patterns
        patterns[[index[[1L]]]] <- SchemaBindingPatternCmpt(
            pattern = patterns[[index[[1L]]]]@pattern,
            target = schema_edit__modify_tree(patterns[[index[[1L]]]]@target, rest[-1L], fn, path)
        )
        return(schema_edit__update_node(node, patterns = patterns))
    }

    if (is.character(token) && identical(token, "positions")) {
        if (!length(rest) || !is.numeric(rest[[1L]])) {
            schema_edit__path_not_found(path)
        }
        index <- rest[[1L]]
        if (index < 1L || index > length(node@positions)) {
            schema_edit__path_not_found(path)
        }

        positions <- node@positions
        positions[[index]] <- schema_edit__modify_tree(positions[[index]], rest[-1L], fn, path)
        return(schema_edit__update_node(node, positions = positions))
    }

    if (is.character(token) && !schema_edit__is_reserved_token(token)) {
        return(schema_edit__modify_container_child(node, "field", token, rest, fn, path))
    }

    schema_edit__path_not_found(path)
}

S7::method(schema_edit__modify_tree, SchemaNodeNaryCmpt) <- function(node, tokens, fn, path) {
    token <- tokens[[1L]]
    rest <- tokens[-1L]
    operator <- if (S7::S7_inherits(node, SchemaNodeAllCmpt)) {
        "all"
    } else if (S7::S7_inherits(node, SchemaNodeAnyCmpt)) {
        "any"
    } else if (S7::S7_inherits(node, SchemaNodeOneCmpt)) {
        "one"
    } else {
        stop("Unsupported n-ary schema node type.", call. = FALSE)
    }

    if (!is.character(token) || !identical(token, operator) || !length(rest) || !is.numeric(rest[[1L]])) {
        schema_edit__path_not_found(path)
    }

    index <- rest[[1L]]
    if (index < 1L || index > length(node@branches)) {
        schema_edit__path_not_found(path)
    }

    branches <- node@branches
    branches[[index]] <- schema_edit__modify_tree(branches[[index]], rest[-1L], fn, path)
    schema_edit__update_node(node, branches = branches)
}

S7::method(schema_edit__modify_tree, SchemaNodeNotCmpt) <- function(node, tokens, fn, path) {
    token <- tokens[[1L]]
    if (!is.character(token) || !identical(token, "not")) {
        schema_edit__path_not_found(path)
    }

    schema_edit__update_node(
        node,
        branch = schema_edit__modify_tree(node@branch, tokens[-1L], fn, path)
    )
}

schema_edit__modify_doc <- function(x, path, fn) {
    doc <- x
    tokens <- schema_edit__parse_path(path)

    if (!length(tokens)) {
        return(schema_edit__update_node(doc, root = fn(doc@root)))
    }

    if (is.character(tokens[[1L]]) && identical(tokens[[1L]], "defs")) {
        if (length(tokens) < 2L || !is.character(tokens[[2L]])) {
            stop(sprintf("`path` does not exist: %s", path), call. = FALSE)
        }
        name <- tokens[[2L]]
        if (is.null(doc@defs[[name]])) {
            stop(sprintf("`path` does not exist: %s", path), call. = FALSE)
        }

        defs_list <- doc@defs
        defs_list[[name]] <- schema_edit__modify_tree(defs_list[[name]], tokens[-c(1L, 2L)], fn, path)
        return(schema_edit__update_node(doc, defs = defs_list))
    }

    schema_edit__update_node(doc, root = schema_edit__modify_tree(doc@root, tokens, fn, path))
}

schema_edit__normalize_fragment <- function(x, what) {
    if (S7::S7_inherits(x, SchemaNode)) {
        return(as.list(x))
    }

    if (is.list(x)) {
        return(x)
    }

    stop(sprintf("Expected %s or `SchemaNode` object.", what), call. = FALSE)
}

schema_edit__combinator <- function(operator, branches, description = NULL) {
    checkmate::assert_choice(operator, c("all", "any", "one"))
    checkmate::assert_string(description, null.ok = TRUE)
    if (!length(branches)) {
        stop(sprintf("`schema_%s()` requires at least one branch.", operator), call. = FALSE)
    }
    if (!is.null(names(branches)) && any(nzchar(names(branches)))) {
        stop(sprintf("`schema_%s()` branches must be unnamed.", operator), call. = FALSE)
    }

    out <- list()
    out[[operator]] <- lapply(
        branches,
        schema_edit__normalize_fragment,
        what = "a schema branch fragment"
    )
    if (!is.null(description)) {
        out <- c(list(description = description), out)
    }
    out
}

schema_edit__group_value <- function(value, description = NULL) {
    value <- schema_edit__normalize_fragment(value, "a schema node fragment")
    operators <- names(value)[names(value) %in% SCHEMA_SPEC_OPERATORS]
    if (length(operators) != 1L) {
        stop("`value` must contain exactly one primary schema operator.", call. = FALSE)
    }

    desc <- schema_utils__coalesce(description, value$description)
    value <- value[names(value) != "description"]
    if (!is.null(desc)) {
        value <- c(list(description = desc), value)
    }
    value
}

#' Create a schema check fragment
#'
#' `schema_check()` creates a raw schema fragment with a `check` operator. The
#' helper performs only lightweight structural validation; semantic validation of
#' `kind` and check arguments is handled by `schema_doc()` and schema edit verbs.
#'
#' @param kind Check kind string.
#' @param ... Additional named checkmate arguments stored inside `check`.
#' @param description Optional node description.
#'
#' @return A raw schema fragment accepted by `schema_doc()` and schema edit verbs.
#'
#' @examples
#' schema_check("string", min.chars = 1)
#' schema <- schema_doc(schema_check("string", min.chars = 1))
#' schema
#'
#' @noRd
schema_check <- function(kind, ..., description = NULL) {
    checkmate::assert_string(kind, min.chars = 1L)
    checkmate::assert_string(description, null.ok = TRUE)
    dots <- list(...)
    if (length(dots)) {
        dot_names <- names(dots)
        if (is.null(dot_names) || !all(nzchar(dot_names))) {
            stop("`kind` must be supplied once; `...` must be named and must not include `kind`.", call. = FALSE)
        }
        if ("kind" %in% dot_names) {
            stop("`...` must not include `kind`.", call. = FALSE)
        }
        checkmate::assert_names(dot_names, type = "named")
        if (anyDuplicated(dot_names)) {
            stop("`...` must use unique names.", call. = FALSE)
        }
    }

    out <- list(check = c(list(kind = kind), dots))
    if (!is.null(description)) {
        out <- c(list(description = description), out)
    }
    out
}

#' Create a schema reference fragment
#'
#' `schema_ref()` creates a local `$defs` reference fragment. `name` may be
#' either a bare definition name such as `"text"` or a local ref string of the
#' form `"#/$defs/text"`.
#'
#' @param name Definition name or local `$defs` ref string.
#' @param description Optional node description.
#'
#' @return A raw schema fragment accepted by `schema_doc()` and schema edit verbs.
#'
#' @examples
#' schema <- schema_doc(list(
#'     `$defs` = list(text = schema_check("string")),
#'     `$ref` = "#/$defs/text"
#' ))
#' schema
#'
#' schema_validate(schema, "ok", mode = "test")
#' schema_ref("text")
#'
#' @noRd
schema_ref <- function(name, description = NULL) {
    checkmate::assert_string(description, null.ok = TRUE)

    out <- list(`$ref` = schema_edit__ref_value(name))
    if (!is.null(description)) {
        out <- c(list(description = description), out)
    }
    out
}

#' Create an `all` schema combinator fragment
#'
#' @param ... Branch schema fragments.
#' @param description Optional node description.
#'
#' @return A raw schema fragment accepted by `schema_doc()` and schema edit verbs.
#'
#' @examples
#' schema <- schema_doc(schema_all(
#'     schema_check("string"),
#'     schema_check("string", min.chars = 1)
#' ))
#' schema
#'
#' schema_validate(schema, "ok", mode = "test")
#'
#' @noRd
schema_all <- function(..., description = NULL) {
    schema_edit__combinator("all", list(...), description = description)
}

#' Create an `any` schema combinator fragment
#'
#' @param ... Branch schema fragments.
#' @param description Optional node description.
#'
#' @return A raw schema fragment accepted by `schema_doc()` and schema edit verbs.
#'
#' @examples
#' schema <- schema_doc(schema_any(schema_check("int"), schema_check("string")))
#' schema
#'
#' schema_validate(schema, "ok", mode = "test")
#'
#' @noRd
schema_any <- function(..., description = NULL) {
    schema_edit__combinator("any", list(...), description = description)
}

#' Create a `one` schema combinator fragment
#'
#' @param ... Branch schema fragments.
#' @param description Optional node description.
#'
#' @return A raw schema fragment accepted by `schema_doc()` and schema edit verbs.
#'
#' @examples
#' schema <- schema_doc(schema_one(schema_check("int"), schema_check("string")))
#' schema
#'
#' schema_validate(schema, "ok", mode = "test")
#'
#' @noRd
schema_one <- function(..., description = NULL) {
    schema_edit__combinator("one", list(...), description = description)
}

#' Create a `not` schema combinator fragment
#'
#' @param branch Branch schema fragment.
#' @param description Optional node description.
#'
#' @return A raw schema fragment accepted by `schema_doc()` and schema edit verbs.
#'
#' @examples
#' schema <- schema_doc(schema_not(schema_check("null")))
#' schema
#'
#' schema_validate(schema, "ok", mode = "test")
#'
#' @noRd
schema_not <- function(branch, description = NULL) {
    checkmate::assert_string(description, null.ok = TRUE)

    out <- list(not = schema_edit__normalize_fragment(branch, "a schema branch fragment"))
    if (!is.null(description)) {
        out <- c(list(description = description), out)
    }
    out
}

#' Create a schema group fragment
#'
#' @param names Field names covered by the group.
#' @param value Schema node fragment containing exactly one primary operator.
#' @param description Optional group description.
#'
#' @return A raw schema group fragment accepted in a schema document `groups`
#'   list or by `schema_add_group()`.
#'
#' @examples
#' schema <- schema_doc(list(
#'     check = list(kind = "list"),
#'     groups = list(schema_group(c("x", "y"), schema_check("number")))
#' ))
#' schema
#'
#' schema_validate(schema, list(x = 1, y = 2), mode = "test")
#'
#' @noRd
schema_group <- function(names, value, description = NULL) {
    checkmate::assert_character(names, any.missing = FALSE, min.len = 1L, unique = TRUE)

    c(list(names = names), schema_edit__group_value(value, description = description))
}

#' Replace a schema node
#'
#' @param x A `SchemaDoc`.
#' @param path Path to the target schema node. Use `$` for the root node. Bare
#'   field segments such as `$id` implicitly traverse container `fields`. Use
#'   `$fields$id` to write the explicit field path. Backtick-quote field names
#'   that contain path operators, for example ``$`a$b` ``.
#' @param value Replacement schema fragment using the same list syntax accepted
#'   by `schema_doc()`, or a fragment produced by helpers such as
#'   `schema_check()` or `schema_ref()`.
#'
#' @return A modified `SchemaDoc`.
#'
#' @examples
#' schema <- schema_doc(list(
#'     check = list(kind = "list"),
#'     fields = list(id = schema_check("int"))
#' ))
#' schema <- schema_replace(schema, "$id", schema_check("int", lower = 1))
#' schema
#'
#' schema_validate(schema, list(id = 1L), mode = "test")
#'
#' @noRd
schema_replace <- S7::new_generic(
    "schema_replace",
    "x",
    function(x, path = "$", value) {
        S7::S7_dispatch()
    }
)

S7::method(schema_replace, SchemaDoc) <- function(x, path = "$", value) {
    schema_edit__modify_doc(x, path, function(node) {
        schema_edit__as_node(
            value,
            defs = names(x@defs),
            path = path,
            context = sprintf("Invalid replacement at path `%s`.", path)
        )
    })
}

#' Set or remove a schema node description
#'
#' @param x A `SchemaDoc`.
#' @param path Path to the target schema node. Use `$` for the root node. Bare
#'   field segments such as `$id` implicitly traverse container `fields`. Use
#'   `$fields$id` to write the explicit field path. Backtick-quote field names
#'   that contain path operators, for example ``$`a$b` ``.
#' @param description Optional description string. Use `NULL` to remove the
#'   description.
#'
#' @return A modified `SchemaDoc`.
#'
#' @examples
#' schema <- schema_doc(schema_check("string"))
#' schema_set_desc(schema, "$", "A non-empty label.")
#'
#' @noRd
schema_set_desc <- S7::new_generic(
    "schema_set_desc",
    "x",
    function(x, path = "$", description = NULL) {
        S7::S7_dispatch()
    }
)

S7::method(schema_set_desc, SchemaDoc) <- function(x, path = "$", description = NULL) {
    checkmate::assert_string(description, null.ok = TRUE)

    schema_edit__modify_doc(x, path, function(node) {
        schema_edit__update_node(node, desc = description)
    })
}

#' Set a schema node keys rule
#'
#' @param x A `SchemaDoc`.
#' @param path Path to the target schema node. Use `$` for the root node. Bare
#'   field segments such as `$id` implicitly traverse container `fields`. Use
#'   `$fields$id` to write the explicit field path. Backtick-quote field names
#'   that contain path operators, for example ``$`a$b` ``.
#' @param ... Named `keys` rule arguments passed through to the schema DSL.
#'
#' @return A modified `SchemaDoc`.
#'
#' @examples
#' schema <- schema_doc(list(check = list(kind = "list")))
#' schema
#' schema_validate(schema, list(id = 1L), mode = "test")
#'
#' schema <- schema_set_keys(schema, type = "named", must.include = "id")
#' schema
#' schema_validate(schema, list(id = 1L), mode = "assert")
#'
#' @noRd
schema_set_keys <- S7::new_generic(
    "schema_set_keys",
    "x",
    function(x, path = "$", ...) {
        S7::S7_dispatch()
    }
)

S7::method(schema_set_keys, SchemaDoc) <- function(x, path = "$", ...) {
    dots <- list(...)

    if (!length(dots)) {
        stop("Supply at least one keys-rule argument.", call. = FALSE)
    }

    schema_edit__modify_doc(x, path, function(node) {
        if (!S7::S7_inherits(node, SchemaNodeCheck)) {
            stop("`keys` is only allowed on check nodes.", call. = FALSE)
        }
        rule <- schema_spec__name_rule(dots, paste0(path, "$keys"))
        schema_edit__update_node(node, name = rule)
    })
}

#' Delete a schema node keys rule
#'
#' @param x A `SchemaDoc`.
#' @param path Path to the target schema node. Use `$` for the root node. Bare
#'   field segments such as `$id` implicitly traverse container `fields`. Use
#'   `$fields$id` to write the explicit field path. Backtick-quote field names
#'   that contain path operators, for example ``$`a$b` ``.
#' @param missing Missing-target behavior. Use `"error"` to raise an error or
#'   `"ignore"` to leave the schema unchanged.
#'
#' @return A modified `SchemaDoc`.
#'
#' @examples
#' schema <- schema_doc(list(check = list(kind = "list"), keys = list(type = "named")))
#' schema <- schema_del_keys(schema)
#' schema
#'
#' as.list(schema)$keys
#'
#' @noRd
schema_del_keys <- S7::new_generic(
    "schema_del_keys",
    "x",
    function(x, path = "$", missing = "error") {
        S7::S7_dispatch()
    }
)

S7::method(schema_del_keys, SchemaDoc) <- function(x, path = "$", missing = "error") {
    missing <- match.arg(missing, c("error", "ignore"))

    schema_edit__modify_doc(x, path, function(node) {
        if (!S7::S7_inherits(node, SchemaNodeCheck)) {
            stop("`keys` is only allowed on check nodes.", call. = FALSE)
        }
        if (is.null(node@name)) {
            if (identical(missing, "error")) {
                stop(sprintf("`keys` does not exist at `%s`.", path), call. = FALSE)
            }
            return(node)
        }
        schema_edit__update_node(node, name = NULL)
    })
}

#' Add a field schema to a container node
#'
#' @param x A `SchemaDoc`.
#' @param name Field name to add.
#' @param field Schema fragment using the same list syntax accepted by
#'   `schema_doc()`, or a fragment produced by helpers such as `schema_check()`.
#' @param path Path to the target container node. Use `$` for the root node.
#'   Bare field segments such as `$id` implicitly traverse container `fields`. Use
#'   `$fields$id` to write the explicit field path. Backtick-quote field names
#'   that contain path operators, for example ``$`a$b` ``.
#' @param overwrite Logical flag indicating whether an existing field of the same
#'   name should be replaced.
#'
#' @return A modified `SchemaDoc`.
#'
#' @examples
#' schema <- schema_doc(list(check = list(kind = "list")))
#' schema
#' schema <- schema_add_field(schema, "id", schema_check("int", lower = 1))
#' schema
#'
#' schema_validate(schema, list(id = 1L), mode = "test")
#'
#' @noRd
schema_add_field <- S7::new_generic(
    "schema_add_field",
    "x",
    function(x, name, field, path = "$", overwrite = FALSE) {
        S7::S7_dispatch()
    }
)

S7::method(schema_add_field, SchemaDoc) <- function(x, name, field, path = "$", overwrite = FALSE) {
    checkmate::assert_string(name, min.chars = 1L)
    checkmate::assert_flag(overwrite)
    doc <- x

    schema_edit__modify_doc(doc, path, function(node) {
        if (!S7::S7_inherits(node, SchemaNodeContainerCmpt)) {
            stop(sprintf("`path` does not identify a container node: %s", path), call. = FALSE)
        }

        idx <- schema_edit__field_binding_index(node@exact, name)
        if (!overwrite && !is.na(idx)) {
            stop(sprintf("Field `%s` already exists at `%s`.", name, path), call. = FALSE)
        }

        field <- schema_edit__as_node(
            field,
            defs = names(doc@defs),
            path = paste0(path, "$fields$", name),
            context = sprintf("Invalid field schema `%s` at path `%s`.", name, path)
        )

        binding <- SchemaBindingExactCmpt(keys = name, target = field)
        exact <- node@exact
        if (is.na(idx)) {
            exact[[length(exact) + 1L]] <- binding
        } else {
            exact <- schema_edit__replace_field_binding(exact, idx, name, field)
        }
        schema_edit__update_node(node, exact = exact)
    })
}

#' Add a schema group to a container node
#'
#' @param x A `SchemaDoc`.
#' @param group Schema group fragment using the same list syntax accepted by
#'   `schema_doc()`, or a fragment produced by `schema_group()`.
#' @param path Path to the target container node. Use `$` for the root node.
#'   Bare field segments such as `$id` implicitly traverse container `fields`. Use
#'   `$fields$id` to write the explicit field path. Backtick-quote field names
#'   that contain path operators, for example ``$`a$b` ``.
#'
#' @return A modified `SchemaDoc`.
#'
#' @examples
#' schema <- schema_doc(list(check = list(kind = "list")))
#' schema
#' schema <- schema_add_group(schema, schema_group(c("x", "y"), schema_check("number")))
#' schema
#'
#' schema_validate(schema, list(x = 1, y = 2), mode = "test")
#'
#' @noRd
schema_add_group <- S7::new_generic(
    "schema_add_group",
    "x",
    function(x, group, path = "$") {
        S7::S7_dispatch()
    }
)

S7::method(schema_add_group, SchemaDoc) <- function(x, group, path = "$") {
    doc <- x

    schema_edit__modify_doc(doc, path, function(node) {
        if (!S7::S7_inherits(node, SchemaNodeContainerCmpt)) {
            stop(sprintf("`path` does not identify a container node: %s", path), call. = FALSE)
        }
        group <- schema_edit__as_group_binding(
            group,
            defs = names(doc@defs),
            path = paste0(path, "$groups"),
            context = sprintf("Invalid group schema at path `%s`.", path)
        )
        schema_edit__update_node(node, exact = c(node@exact, list(group)))
    })
}

#' Set or replace a container rest schema
#'
#' @param x A `SchemaDoc`.
#' @param field Schema fragment using the same list syntax accepted by
#'   `schema_doc()`, or a fragment produced by helpers such as `schema_check()`,
#'   to store as the `rest` schema.
#' @param path Path to the target container node. Use `$` for the root node.
#'   Bare field segments such as `$id` implicitly traverse container `fields`. Use
#'   `$fields$id` to write the explicit field path. Backtick-quote field names
#'   that contain path operators, for example ``$`a$b` ``.
#'
#' @return A modified `SchemaDoc`.
#'
#' @examples
#' schema <- schema_doc(list(
#'     check = list(kind = "list"),
#'     keys = list(type = "unnamed")
#' ))
#' schema <- schema_set_rest(schema, schema_check("string"))
#' schema
#'
#' schema_validate(schema, list("a", "b"), mode = "test")
#'
#' @noRd
schema_set_rest <- S7::new_generic(
    "schema_set_rest",
    "x",
    function(x, field, path = "$") {
        S7::S7_dispatch()
    }
)

S7::method(schema_set_rest, SchemaDoc) <- function(x, field, path = "$") {
    doc <- x

    schema_edit__modify_doc(doc, path, function(node) {
        if (!S7::S7_inherits(node, SchemaNodeContainerCmpt)) {
            stop(sprintf("`path` does not identify a container node: %s", path), call. = FALSE)
        }
        field <- schema_edit__as_node(
            field,
            defs = names(doc@defs),
            path = paste0(path, "$rest"),
            context = sprintf("Invalid rest schema at path `%s`.", path)
        )
        schema_edit__update_node(node, rest = field)
    })
}

#' Add a position schema to an unnamed container node
#'
#' @param x A `SchemaDoc`.
#' @param index 1-based insertion index. `1` inserts at the front and
#'   `length(positions) + 1` appends.
#' @param value Schema fragment using the same list syntax accepted by
#'   `schema_doc()`, or a fragment produced by helpers such as `schema_check()`.
#' @param path Path to the target unnamed container node. Use `$` for the root
#'   node.
#'
#' @return A modified `SchemaDoc`.
#'
#' @examples
#' schema <- schema_doc(list(
#'     check = list(kind = "list"),
#'     keys = list(type = "unnamed")
#' ))
#' schema <- schema_add_position(schema, 1, schema_check("string"))
#' schema <- schema_add_position(schema, 2, schema_check("int"))
#' schema
#'
#' schema_validate(schema, list("a", 1L), mode = "test")
#'
#' @noRd
schema_add_position <- S7::new_generic(
    "schema_add_position",
    "x",
    function(x, index, value, path = "$") {
        S7::S7_dispatch()
    }
)

S7::method(schema_add_position, SchemaDoc) <- function(x, index, value, path = "$") {
    checkmate::assert_count(index, positive = TRUE)
    doc <- x

    schema_edit__modify_doc(doc, path, function(node) {
        if (!S7::S7_inherits(node, SchemaNodeContainerCmpt)) {
            stop(sprintf("`path` does not identify a container node: %s", path), call. = FALSE)
        }
        if (!identical(schema_spec__name_type(node@name), "unnamed")) {
            stop("`positions` requires `keys$type = 'unnamed'`.", call. = FALSE)
        }
        if (index > length(node@positions) + 1L) {
            stop(sprintf("`index` must be at most %d at `%s`.", length(node@positions) + 1L, path), call. = FALSE)
        }

        value <- schema_edit__as_node(
            value,
            defs = names(doc@defs),
            path = sprintf("%s$positions[%d]", path, index),
            context = sprintf("Invalid position schema %d at path `%s`.", index, path)
        )

        positions <- append(node@positions, list(value), after = index - 1L)
        schema_edit__update_node(node, positions = positions)
    })
}

#' Delete a field schema from a container node
#'
#' @param x A `SchemaDoc`.
#' @param name Field name to remove.
#' @param path Path to the target container node. Use `$` for the root node.
#'   Bare field segments such as `$id` implicitly traverse container `fields`. Use
#'   `$fields$id` to write the explicit field path. Backtick-quote field names
#'   that contain path operators, for example ``$`a$b` ``.
#' @param missing Missing-target behavior. Use `"error"` to raise an error or
#'   `"ignore"` to leave the schema unchanged.
#'
#' @return A modified `SchemaDoc`.
#'
#' @examples
#' schema <- schema_doc(list(check = list(kind = "list")))
#' schema
#' schema <- schema_add_field(schema, "id", schema_check("int"))
#' schema
#' schema <- schema_del_field(schema, "id")
#' schema
#'
#' @noRd
schema_del_field <- S7::new_generic(
    "schema_del_field",
    "x",
    function(x, name, path = "$", missing = "error") {
        S7::S7_dispatch()
    }
)

S7::method(schema_del_field, SchemaDoc) <- function(x, name, path = "$", missing = "error") {
    checkmate::assert_string(name, min.chars = 1L)
    missing <- match.arg(missing, c("error", "ignore"))

    schema_edit__modify_doc(x, path, function(node) {
        if (!S7::S7_inherits(node, SchemaNodeContainerCmpt)) {
            if (identical(missing, "error")) {
                stop(sprintf("Field `%s` does not exist at `%s`.", name, path), call. = FALSE)
            }
            return(node)
        }

        idx <- schema_edit__field_binding_index(node@exact, name)
        if (is.na(idx)) {
            if (identical(missing, "error")) {
                stop(sprintf("Field `%s` does not exist at `%s`.", name, path), call. = FALSE)
            }
            return(node)
        }

        exact <- node@exact
        exact <- schema_edit__delete_field_binding(exact, idx, name)
        schema_edit__update_node(node, exact = exact)
    })
}

#' Delete a schema group from a container node
#'
#' @param x A `SchemaDoc`.
#' @param index 1-based group index to remove.
#' @param path Path to the target container node. Use `$` for the root node.
#'   Bare field segments such as `$id` implicitly traverse container `fields`. Use
#'   `$fields$id` to write the explicit field path. Backtick-quote field names
#'   that contain path operators, for example ``$`a$b` ``.
#' @param missing Missing-target behavior. Use `"error"` to raise an error or
#'   `"ignore"` to leave the schema unchanged.
#'
#' @return A modified `SchemaDoc`.
#'
#' @examples
#' schema <- schema_doc(list(
#'     check = list(kind = "list"),
#'     groups = list(schema_group(c("x", "y"), schema_check("number")))
#' ))
#' schema
#'
#' schema_del_group(schema, 1)
#'
#' @noRd
schema_del_group <- S7::new_generic(
    "schema_del_group",
    "x",
    function(x, index, path = "$", missing = "error") {
        S7::S7_dispatch()
    }
)

S7::method(schema_del_group, SchemaDoc) <- function(x, index, path = "$", missing = "error") {
    checkmate::assert_count(index, positive = TRUE)
    missing <- match.arg(missing, c("error", "ignore"))

    schema_edit__modify_doc(x, path, function(node) {
        if (!S7::S7_inherits(node, SchemaNodeContainerCmpt)) {
            if (identical(missing, "error")) {
                stop(sprintf("Group %d does not exist at `%s`.", index, path), call. = FALSE)
            }
            return(node)
        }

        group_idx <- which(vapply(node@exact, function(binding) length(binding@keys) > 1L, logical(1L)))
        if (index > length(group_idx)) {
            if (identical(missing, "error")) {
                stop(sprintf("Group %d does not exist at `%s`.", index, path), call. = FALSE)
            }
            return(node)
        }

        exact <- node@exact
        exact[[group_idx[[index]]]] <- NULL
        schema_edit__update_node(node, exact = exact)
    })
}

#' Delete a container rest schema
#'
#' @param x A `SchemaDoc`.
#' @param path Path to the target container node. Use `$` for the root node.
#'   Bare field segments such as `$id` implicitly traverse container `fields`. Use
#'   `$fields$id` to write the explicit field path. Backtick-quote field names
#'   that contain path operators, for example ``$`a$b` ``.
#' @param missing Missing-target behavior. Use `"error"` to raise an error or
#'   `"ignore"` to leave the schema unchanged.
#'
#' @return A modified `SchemaDoc`.
#'
#' @examples
#' schema <- schema_doc(list(check = list(kind = "list")))
#' schema <- schema_set_rest(schema, schema_check("string"))
#' schema <- schema_del_rest(schema)
#' schema
#'
#' as.list(schema)$rest
#'
#' @noRd
schema_del_rest <- S7::new_generic(
    "schema_del_rest",
    "x",
    function(x, path = "$", missing = "error") {
        S7::S7_dispatch()
    }
)

S7::method(schema_del_rest, SchemaDoc) <- function(x, path = "$", missing = "error") {
    missing <- match.arg(missing, c("error", "ignore"))

    schema_edit__modify_doc(x, path, function(node) {
        if (!S7::S7_inherits(node, SchemaNodeContainerCmpt) || is.null(node@rest)) {
            if (identical(missing, "error")) {
                stop(sprintf("Rest schema does not exist at `%s`.", path), call. = FALSE)
            }
            return(node)
        }

        schema_edit__update_node(node, rest = NULL)
    })
}

#' Delete a position schema from an unnamed container node
#'
#' @param x A `SchemaDoc`.
#' @param index 1-based position index to remove.
#' @param path Path to the target unnamed container node. Use `$` for the root
#'   node.
#' @param missing Missing-target behavior. Use `"error"` to raise an error or
#'   `"ignore"` to leave the schema unchanged.
#'
#' @return A modified `SchemaDoc`.
#'
#' @examples
#' schema <- schema_doc(list(check = list(kind = "list"), keys = list(type = "unnamed")))
#' schema <- schema_add_position(schema, 1, schema_check("string"))
#' schema <- schema_del_position(schema, 1)
#' schema
#'
#' as.list(schema)$positions
#'
#' @noRd
schema_del_position <- S7::new_generic(
    "schema_del_position",
    "x",
    function(x, index, path = "$", missing = "error") {
        S7::S7_dispatch()
    }
)

S7::method(schema_del_position, SchemaDoc) <- function(x, index, path = "$", missing = "error") {
    checkmate::assert_count(index, positive = TRUE)
    missing <- match.arg(missing, c("error", "ignore"))

    schema_edit__modify_doc(x, path, function(node) {
        if (!S7::S7_inherits(node, SchemaNodeContainerCmpt) || index > length(node@positions)) {
            if (identical(missing, "error")) {
                stop(sprintf("Position %d does not exist at `%s`.", index, path), call. = FALSE)
            }
            return(node)
        }

        positions <- node@positions
        positions[[index]] <- NULL
        schema_edit__update_node(node, positions = positions)
    })
}

#' Add a schema definition
#'
#' @param x A `SchemaDoc`.
#' @param name Definition name to add.
#' @param value Schema fragment using the same list syntax accepted by
#'   `schema_doc()`, or a fragment produced by helpers such as `schema_check()`,
#'   to store in `$defs`.
#' @param overwrite Logical flag indicating whether an existing definition of the
#'   same name should be replaced.
#'
#' @return A modified `SchemaDoc`.
#'
#' @examples
#' schema <- schema_doc(schema_check("string"))
#' schema <- schema_add_def(schema, "text", schema_check("string"))
#' schema
#'
#' names(as.list(schema)$`$defs`)
#'
#' @noRd
schema_add_def <- S7::new_generic(
    "schema_add_def",
    "x",
    function(x, name, value, overwrite = FALSE) {
        S7::S7_dispatch()
    }
)

S7::method(schema_add_def, SchemaDoc) <- function(x, name, value, overwrite = FALSE) {
    checkmate::assert_string(name, min.chars = 1L)
    checkmate::assert_flag(overwrite)
    doc <- x
    if (grepl("/", name, fixed = TRUE)) {
        stop("`name` must not contain `/`.", call. = FALSE)
    }
    if (!overwrite && !is.null(doc@defs[[name]])) {
        stop(sprintf("Definition `%s` already exists.", name), call. = FALSE)
    }

    defs_names <- names(doc@defs)
    if (!name %in% defs_names) {
        defs_names <- c(defs_names, name)
    }
    value <- schema_edit__as_node(
        value,
        defs = defs_names,
        path = sprintf("$`$defs`[['%s']]", name),
        context = sprintf("Invalid schema definition `%s`.", name)
    )

    defs <- doc@defs
    defs[[name]] <- value
    schema_edit__update_node(doc, defs = defs)
}

#' Delete a schema definition
#'
#' @param x A `SchemaDoc`.
#' @param name Definition name to remove.
#' @param missing Missing-target behavior. Use `"error"` to raise an error or
#'   `"ignore"` to leave the schema unchanged.
#'
#' @return A modified `SchemaDoc`.
#'
#' @examples
#' schema <- schema_doc(schema_check("string"))
#' schema <- schema_add_def(schema, "text", schema_check("string"))
#' schema <- schema_del_def(schema, "text")
#' schema
#'
#' as.list(schema)$`$defs`
#'
#' @noRd
schema_del_def <- S7::new_generic(
    "schema_del_def",
    "x",
    function(x, name, missing = "error") {
        S7::S7_dispatch()
    }
)

S7::method(schema_del_def, SchemaDoc) <- function(x, name, missing = "error") {
    checkmate::assert_string(name, min.chars = 1L)
    missing <- match.arg(missing, c("error", "ignore"))

    doc <- x
    if (is.null(doc@defs[[name]])) {
        if (identical(missing, "error")) {
            stop(sprintf("Definition `%s` does not exist.", name), call. = FALSE)
        }
        return(doc)
    }

    defs <- doc@defs
    defs[[name]] <- NULL

    refs <- c(schema_edit__node_refs(doc@root), unlist(lapply(defs, schema_edit__node_refs), use.names = FALSE))
    missing_refs <- setdiff(sub("^#/\\$defs/", "", refs), names(defs))
    if (length(missing_refs)) {
        stop(sprintf("Definition `%s` is still referenced.", missing_refs[[1L]]), call. = FALSE)
    }

    schema_edit__update_node(doc, defs = defs)
}


# -------------------- schema-flat.R

# SchemaFlat {{{
schema_flat__node_is_flat <- function(x) {
    S7::S7_inherits(x, SchemaNodeLeaf) ||
        S7::S7_inherits(x, SchemaNodeContainerFlat) ||
        S7::S7_inherits(x, SchemaNodeNaryFlat) ||
        S7::S7_inherits(x, SchemaNodeNotFlat)
}

schema_flat__binding_name <- function(x) {
    x@keys[[1L]]
}

schema_flat__binding_names <- function(x) {
    vapply(x, schema_flat__binding_name, character(1L))
}

SchemaBindingExactFlat <- S7::new_class(
    "SchemaBindingExactFlat",
    parent = SchemaBindingExact,
    validator = function(self) {
        if (length(self@keys) != 1L) {
            return("@keys requires exactly one key.")
        }

        if (!schema_flat__node_is_flat(self@target)) {
            return("@target must be a flat schema node.")
        }
    }
)

SchemaBindingPatternFlat <- S7::new_class(
    "SchemaBindingPatternFlat",
    parent = SchemaBindingPattern,
    validator = function(self) {
        if (!schema_flat__node_is_flat(self@target)) {
            return("@target must be a flat schema node.")
        }
    }
)

SchemaNodeContainerFlat <- S7::new_class(
    "SchemaNodeContainerFlat",
    parent = SchemaNodeContainer,
    properties = list(
        exact = schema_utils__prop_list(
            "SchemaBindingExactFlat",
            names = "unnamed",
            default = list()
        ),
        patterns = schema_utils__prop_list(
            "SchemaBindingPatternFlat",
            names = "unnamed",
            default = list()
        ),
        positions = schema_utils__prop_list(
            "SchemaNode",
            names = "unnamed",
            default = list()
        ),
        rest = S7::new_property(
            NULL | SchemaNode,
            default = NULL
        )
    ),
    validator = function(self) {
        if (!schema_spec__kind_is_container(self@value@kind)) {
            return(sprintf(
                "@value requires a container kind; got `%s`. Allowed container kinds are: %s.",
                self@value@kind,
                paste0("'", SCHEMA_SPEC_KINDS_CONTAINER, "'", collapse = ", ")
            ))
        }

        if (!is.null(self@rest) && !schema_flat__node_is_flat(self@rest)) {
            return("@rest must be a flat schema node.")
        }

        if (length(self@positions)) {
            bad <- !vapply(self@positions, schema_flat__node_is_flat, logical(1L))
            if (any(bad)) {
                return("@positions must all be flat schema nodes.")
            }
        }

        if (length(self@exact) > 0L) {
            keys <- vapply(self@exact, function(x) x@keys, character(1L))
            msg <- schema_utils__checkmate_result(checkmate::check_character(keys, unique = TRUE), label = "@exact")
            if (!is.null(msg)) {
                return(sprintf("%s ('%s')", msg, keys[duplicated(keys)][[1L]]))
            }
        }

        if (length(self@positions) && !identical(schema_spec__name_type(self@name), "unnamed")) {
            return("`positions` requires `keys$type = 'unnamed'`.")
        }

        if (identical(schema_spec__name_type(self@name), "unnamed") && (length(self@exact) || length(self@patterns))) {
            return("`keys$type = 'unnamed'` only allows `positions` and `rest` constraints.")
        }
    }
)

SchemaNodeNaryFlat <- S7::new_class(
    "SchemaNodeNaryFlat",
    parent = SchemaNodeNary,
    properties = list(
        branches = schema_utils__prop_list(
            "SchemaNode",
            names = "unnamed",
            min.len = 1L,
            default = list()
        )
    ),
    validator = function(self) {
        bad <- !vapply(self@branches, schema_flat__node_is_flat, logical(1L))
        if (any(bad)) {
            return("@branches must all be flat schema nodes.")
        }
    },
    abstract = TRUE
)

SchemaNodeAllFlat <- S7::new_class("SchemaNodeAllFlat", parent = SchemaNodeNaryFlat)
SchemaNodeAnyFlat <- S7::new_class("SchemaNodeAnyFlat", parent = SchemaNodeNaryFlat)
SchemaNodeOneFlat <- S7::new_class("SchemaNodeOneFlat", parent = SchemaNodeNaryFlat)

SchemaNodeNotFlat <- S7::new_class(
    "SchemaNodeNotFlat",
    parent = SchemaNodeNot,
    properties = list(
        branch = S7::new_property(
            SchemaNode,
            validator = function(value) {
                if (!schema_flat__node_is_flat(value)) {
                    return("@branch must be a flat schema node.")
                }
            }
        )
    )
)

SchemaFlat <- S7::new_class(
    "SchemaFlat",
    parent = SchemaSpec,
    properties = list(
        path = schema_utils__prop_string(null.ok = TRUE, default = NULL),
        version = schema_utils__prop_string(null.ok = TRUE),
        root = S7::new_property(
            SchemaNode,
            validator = function(value) {
                if (!schema_flat__node_is_flat(value)) {
                    return("@root must be a flat schema node.")
                }
            }
        )
    )
)
# }}}

S7::method(schema_compact__same, list(SchemaBindingExactFlat, SchemaBindingExactFlat)) <- function(x, y) {
    identical(x@keys, y@keys) &&
        schema_compact__same(x@target, y@target)
}
S7::method(schema_compact__same, list(SchemaBindingPatternFlat, SchemaBindingPatternFlat)) <- function(x, y) {
    identical(x@pattern, y@pattern) &&
        schema_compact__same(x@target, y@target)
}
S7::method(schema_compact__same, list(SchemaNodeContainerFlat, SchemaNodeContainerFlat)) <-
    schema_compact__same_container
S7::method(schema_compact__same, list(SchemaNodeAllFlat, SchemaNodeAllFlat)) <- schema_compact__same_nary
S7::method(schema_compact__same, list(SchemaNodeAnyFlat, SchemaNodeAnyFlat)) <- schema_compact__same_nary
S7::method(schema_compact__same, list(SchemaNodeOneFlat, SchemaNodeOneFlat)) <- schema_compact__same_nary
S7::method(schema_compact__same, list(SchemaNodeNotFlat, SchemaNodeNotFlat)) <- schema_compact__same_not

# as.list.Schema {{{
S7::method(as.list, SchemaNodeContainerFlat) <- function(x, ...) {
    out <- list(check = as.list(x@value))
    keys <- schema_utils__keys_as_list(x@name)
    if (!is.null(keys)) {
        out$keys <- keys
    }
    if (length(x@exact)) {
        fields <- stats::setNames(
            lapply(x@exact, function(binding) as.list(binding@target)),
            vapply(x@exact, function(binding) binding@keys, character(1L))
        )
        out$fields <- fields
    }
    if (length(x@patterns)) {
        out$patterns <- stats::setNames(
            lapply(x@patterns, function(binding) as.list(binding@target)),
            vapply(x@patterns, function(binding) binding@pattern, character(1L))
        )
    }
    if (length(x@positions)) {
        out$positions <- lapply(x@positions, as.list)
    }
    if (!is.null(x@rest)) {
        out$rest <- as.list(x@rest)
    }
    schema_utils__as_list_add_desc(out, x)
}

S7::method(as.list, SchemaNodeAllFlat) <- function(x, ...) {
    schema_utils__as_list_nary(x, "all")
}

S7::method(as.list, SchemaNodeAnyFlat) <- function(x, ...) {
    schema_utils__as_list_nary(x, "any")
}

S7::method(as.list, SchemaNodeOneFlat) <- function(x, ...) {
    schema_utils__as_list_nary(x, "one")
}

S7::method(as.list, SchemaNodeNotFlat) <- function(x, ...) {
    schema_utils__as_list_add_desc(list(not = as.list(x@branch)), x)
}

S7::method(as.list, SchemaFlat) <- function(x, ...) {
    # Top-level serialization contract for SchemaFlat:
    # 1. `version` first when present
    # 2. root `description` next when present
    # 3. serialized root operator-specific entries last
    # 4. `path` is compile metadata and is intentionally excluded
    # Root node serialization itself follows the shared contract that
    # `description` appears before all operator-specific entries.
    out <- list()
    if (!is.null(x@version)) {
        out$version <- x@version
    }
    c(out, as.list(x@root))
}
# }}}

# schema_flatten {{{
#' Flatten a schema for repeated validation
#'
#' `schema_flatten()` converts a schema document, raw schema DSL list, or flat
#' runtime schema node into a `SchemaFlat`. Reuse the flattened schema when
#' validating many inputs against the same schema.
#'
#' @param x A schema document, raw schema DSL list, `SchemaFlat`, or flattened
#'   flat schema node.
#'
#' @return A flattened `SchemaFlat`.
#'
#' @examples
#' schema <- schema_doc(list(
#'     check = list(kind = "list"),
#'     fields = list(id = list(check = list(kind = "int", lower = 1)))
#' ))
#'
#' flat <- schema_flatten(schema)
#' schema_validate(flat, list(id = 1L), mode = "test")
#'
#' @noRd
schema_flatten <- function(x) {
    if (
        S7::S7_inherits(x, SchemaDoc) ||
            S7::S7_inherits(x, SchemaFlat) ||
            S7::S7_inherits(x, SchemaNode)
    ) {
        return(schema_flat__compile(x))
    }

    schema_flat__compile(schema_doc(x))
}
# }}}

# schema_flat__compile {{{
schema_flat__rule_check <- function(x) {
    if (!length(x@args)) {
        return(SchemaRuleCheck(kind = x@kind))
    }

    SchemaRuleCheck(kind = x@kind, args = x@args)
}

schema_flat__rule_names <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }
    SchemaRuleNames(args = x@args)
}

schema_flat__ref_name <- function(ref) {
    sub("^#/\\$defs/", "", ref)
}

schema_flat__context <- function(defs = list()) {
    ctx <- new.env(parent = emptyenv())
    ctx$defs <- defs
    ctx$cache <- list()
    ctx$stack <- character()
    ctx
}

schema_flat__overlay_desc <- S7::new_generic(
    "schema_flat__overlay_desc",
    "x",
    function(x, desc) S7::S7_dispatch()
)

S7::method(schema_flat__overlay_desc, SchemaNodeLeaf) <- function(x, desc) {
    if (is.null(desc)) {
        return(x)
    }

    SchemaNodeLeaf(value = x@value, name = x@name, desc = desc)
}

S7::method(schema_flat__overlay_desc, SchemaNodeContainerFlat) <- function(x, desc) {
    if (is.null(desc)) {
        return(x)
    }

    SchemaNodeContainerFlat(
        value = x@value,
        name = x@name,
        exact = x@exact,
        patterns = x@patterns,
        positions = x@positions,
        rest = x@rest,
        desc = desc
    )
}

S7::method(schema_flat__overlay_desc, SchemaNodeAllFlat) <- function(x, desc) {
    if (is.null(desc)) {
        return(x)
    }

    SchemaNodeAllFlat(branches = x@branches, desc = desc)
}

S7::method(schema_flat__overlay_desc, SchemaNodeAnyFlat) <- function(x, desc) {
    if (is.null(desc)) {
        return(x)
    }

    SchemaNodeAnyFlat(branches = x@branches, desc = desc)
}

S7::method(schema_flat__overlay_desc, SchemaNodeOneFlat) <- function(x, desc) {
    if (is.null(desc)) {
        return(x)
    }

    SchemaNodeOneFlat(branches = x@branches, desc = desc)
}

S7::method(schema_flat__overlay_desc, SchemaNodeNotFlat) <- function(x, desc) {
    if (is.null(desc)) {
        return(x)
    }

    SchemaNodeNotFlat(branch = x@branch, desc = desc)
}

S7::method(schema_flat__overlay_desc, SchemaNode) <- function(x, desc) {
    if (is.null(desc)) {
        return(x)
    }

    stop("unsupported flattened schema node.", call. = FALSE)
}

schema_flat__def <- function(name, ctx) {
    if (is.null(ctx$defs[[name]])) {
        stop(sprintf("`$ref` target `#/$defs/%s` is not available during flattening.", name), call. = FALSE)
    }

    if (name %in% ctx$stack) {
        stop(
            sprintf(
                "circular `$ref` detected while compiling: %s.",
                paste(c(ctx$stack, name), collapse = " -> ")
            ),
            call. = FALSE
        )
    }

    if (!is.null(ctx$cache[[name]])) {
        return(ctx$cache[[name]])
    }

    ctx$stack <- c(ctx$stack, name)
    on.exit(
        {
            ctx$stack <- utils::head(ctx$stack, -1L)
        },
        add = TRUE
    )

    compiled <- schema_flat__node(ctx$defs[[name]], ctx)
    ctx$cache[[name]] <- compiled
    compiled
}

schema_flat__ref <- function(x, ctx) {
    schema_flat__overlay_desc(schema_flat__def(schema_flat__ref_name(x@ref), ctx), x@desc)
}

S7::method(schema_utils__convert, SchemaBindingExactCmpt) <- function(from, to, ...) {
    if (!identical(to, SchemaBindingExactFlat)) {
        stop("`SchemaBindingExactCmpt` can only be converted to `SchemaBindingExactFlat`.", call. = FALSE)
    }
    if (length(from@keys) != 1L) {
        stop("`SchemaBindingExactCmpt` must contain exactly one key to convert to `SchemaBindingExactFlat`.", call. = FALSE)
    }

    SchemaBindingExactFlat(keys = from@keys, target = from@target)
}

schema_flat__bindings <- function(bindings, ctx) {
    if (!length(bindings)) {
        return(list())
    }

    compiled <- vector("list", sum(vapply(bindings, function(binding) length(binding@keys), integer(1L))))
    pos <- 1L
    for (binding in bindings) {
        target <- schema_flat__node(binding@target, ctx)
        for (key in binding@keys) {
            compiled[[pos]] <- SchemaBindingExactFlat(keys = key, target = target)
            pos <- pos + 1L
        }
    }

    if (length(compiled)) {
        keys <- schema_flat__binding_names(compiled)
        dup_keys <- unique(keys[duplicated(keys)])
        if (length(dup_keys)) {
            stop(sprintf("duplicate compiled field key(s): %s.", paste(dup_keys, collapse = ", ")), call. = FALSE)
        }
    }

    compiled
}

schema_flat__pattern <- function(binding, ctx) {
    SchemaBindingPatternFlat(
        pattern = binding@pattern,
        target = schema_flat__node(binding@target, ctx)
    )
}

schema_flat__patterns <- function(patterns, ctx) {
    lapply(patterns, schema_flat__pattern, ctx = ctx)
}

schema_flat__positions <- function(positions, ctx) {
    lapply(positions, schema_flat__node, ctx = ctx)
}

schema_flat__branches <- function(branches, ctx) {
    lapply(branches, schema_flat__node, ctx = ctx)
}

schema_flat__doc <- function(x) {
    ctx <- schema_flat__context(x@defs)

    SchemaFlat(
        path = x@path,
        version = x@version,
        root = schema_flat__node(x@root, ctx)
    )
}

schema_flat__node <- S7::new_generic(
    "schema_flat__node",
    "x",
    function(x, ctx) S7::S7_dispatch()
)

S7::method(schema_flat__node, SchemaNodeLeaf) <- function(x, ctx) {
    SchemaNodeLeaf(
        value = schema_flat__rule_check(x@value),
        name = schema_flat__rule_names(x@name),
        desc = x@desc
    )
}

S7::method(schema_flat__node, SchemaNodeContainerCmpt) <- function(x, ctx) {
    exact <- schema_flat__bindings(x@exact, ctx)
    patterns <- schema_flat__patterns(x@patterns, ctx)
    positions <- schema_flat__positions(x@positions, ctx)
    rest <- if (is.null(x@rest)) NULL else schema_flat__node(x@rest, ctx)

    SchemaNodeContainerFlat(
        value = schema_flat__rule_check(x@value),
        name = schema_flat__rule_names(x@name),
        exact = exact,
        patterns = patterns,
        positions = positions,
        rest = rest,
        desc = x@desc
    )
}

S7::method(schema_flat__node, SchemaNodeRef) <- function(x, ctx) {
    schema_flat__ref(x, ctx)
}

S7::method(schema_flat__node, SchemaNodeAllCmpt) <- function(x, ctx) {
    SchemaNodeAllFlat(branches = schema_flat__branches(x@branches, ctx), desc = x@desc)
}

S7::method(schema_flat__node, SchemaNodeAnyCmpt) <- function(x, ctx) {
    SchemaNodeAnyFlat(branches = schema_flat__branches(x@branches, ctx), desc = x@desc)
}

S7::method(schema_flat__node, SchemaNodeOneCmpt) <- function(x, ctx) {
    SchemaNodeOneFlat(branches = schema_flat__branches(x@branches, ctx), desc = x@desc)
}

S7::method(schema_flat__node, SchemaNodeNotCmpt) <- function(x, ctx) {
    SchemaNodeNotFlat(branch = schema_flat__node(x@branch, ctx), desc = x@desc)
}

S7::method(schema_flat__node, SchemaNode) <- function(x, ctx) {
    stop("unsupported authoring schema node.", call. = FALSE)
}

S7::method(schema_flat__node, S7::class_any) <- function(x, ctx) {
    stop("unsupported authoring schema node.", call. = FALSE)
}

schema_flat__compile <- S7::new_generic("schema_flat__compile", "x", function(x) S7::S7_dispatch())

S7::method(schema_flat__compile, SchemaFlat) <- function(x) {
    x
}

S7::method(schema_flat__compile, SchemaNodeLeaf) <- function(x) {
    SchemaFlat(root = x)
}

S7::method(schema_flat__compile, SchemaNodeContainerFlat) <- function(x) {
    SchemaFlat(root = x)
}

S7::method(schema_flat__compile, SchemaNodeAllFlat) <- function(x) {
    SchemaFlat(root = x)
}

S7::method(schema_flat__compile, SchemaNodeAnyFlat) <- function(x) {
    SchemaFlat(root = x)
}

S7::method(schema_flat__compile, SchemaNodeOneFlat) <- function(x) {
    SchemaFlat(root = x)
}

S7::method(schema_flat__compile, SchemaNodeNotFlat) <- function(x) {
    SchemaFlat(root = x)
}

S7::method(schema_flat__compile, SchemaDoc) <- function(x) {
    schema_flat__doc(x)
}

S7::method(schema_flat__compile, S7::class_any) <- function(x) {
    stop(
        paste(
            "`schema_flatten()` only accepts a schema document, raw schema DSL list, `SchemaFlat`, or flat runtime `SchemaNode`.",
            "Use `schema_flat__node()` internally for authoring `SchemaNode` values."
        ),
        call. = FALSE
    )
}
# }}}


# -------------------- schema-infer.R
#' @noRd
NULL

#' Infer a conservative schema from example data
#'
#' `schema_infer()` builds a `SchemaDoc` from example data using conservative,
#' structural inference only. It infers base/container check kinds and nested
#' field structure, but does not guess higher-level authoring constructs such as
#' `$defs`, `$ref`, `keys`, `groups`, or combinators.
#'
#' To parse an existing schema DSL document, use `schema_doc()` or
#' `schema_read()` instead.
#'
#' @param x Example data to infer from.
#' @param version Optional schema document version string.
#' @param keys Strategy for inferring optional `keys` rules from observed names.
#'   Use `"none"` to skip names-rule inference, `"named"` to require named
#'   inputs, `"required"` to require the observed names to be present, or
#'   `"exact"` to require the observed names in the observed order.
#' @param arrays Strategy for inferring unnamed lists. Use `"none"` to keep
#'   unnamed lists generic, or `"rest"` to infer them as unnamed containers whose
#'   observed element schemas are stored in `rest`.
#'
#' @return A `SchemaDoc` inferred from `x`.
#'
#' @examples
#' payload <- list(items = list(list(id = 1L), list(id = 2L)))
#' schema_infer(payload, keys = "named", arrays = "rest")
#'
#' @noRd
schema_infer <- function(
    x,
    version = NULL,
    keys = c("none", "named", "required", "exact"),
    arrays = c("none", "rest")
) {
    checkmate::assert_string(version, null.ok = TRUE)
    keys <- checkmate::matchArg(keys, c("none", "named", "required", "exact"))
    arrays <- checkmate::matchArg(arrays, c("none", "rest"))

    if (S7::S7_inherits(x, SchemaDoc)) {
        if (!is.null(version) || !identical(keys, "none") || !identical(arrays, "none")) {
            stop("`version`, `keys`, and `arrays` cannot be supplied when `x` is already a `SchemaDoc`.", call. = FALSE)
        }
        return(x)
    }

    if (identical(arrays, "none") && keys %in% c("required", "exact") && schema_infer__has_unnamed_list(x)) {
        stop(sprintf("`keys = '%s'` requires named elements.", keys), call. = FALSE)
    }

    root <- schema_infer__node(x, keys = keys, arrays = arrays)
    doc <- list()
    if (!is.null(version)) {
        doc$version <- version
    }
    doc <- c(doc, root)

    schema_doc(doc)
}

schema_infer__kind <- function(kind, label = kind) {
    if (!kind %in% SCHEMA_SPEC_KINDS) {
        stop(
            sprintf(
                "`schema_infer()` cannot infer `%s` because check kind `%s` is not supported.",
                label,
                kind
            ),
            call. = FALSE
        )
    }

    kind
}

schema_infer__keys_rule <- function(x, keys) {
    if (identical(keys, "none")) {
        return(NULL)
    }

    if (!schema_infer__has_named_elements(x)) {
        return(NULL)
    }

    nms <- names(x)
    switch(
        keys,
        named = list(type = "named"),
        required = list(type = "named", must.include = nms),
        exact = list(identical.to = nms),
        NULL
    )
}

schema_infer__check_node <- function(kind, fields = NULL, keys_rule = NULL, rest = NULL) {
    out <- list(check = list(kind = schema_infer__kind(kind)))
    if (!is.null(keys_rule) && length(keys_rule)) {
        out$keys <- keys_rule
    }
    if (!is.null(fields) && length(fields)) {
        out$fields <- fields
    }
    if (!is.null(rest) && length(rest)) {
        out$rest <- rest
    }
    out
}

schema_infer__has_named_elements <- function(x) {
    length(x) > 0L && isTRUE(checkmate::check_names(names(x), type = "named"))
}

schema_infer__has_unnamed_elements <- function(x) {
    length(x) > 0L && is.null(names(x))
}

schema_infer__has_unnamed_list <- function(x) {
    is.list(x) && schema_infer__has_unnamed_elements(x)
}

schema_infer__is_unnamed_list <- function(x) {
    is.list(x) && is.null(names(x))
}

schema_infer__dedupe_nodes <- function(x) {
    if (!length(x)) {
        return(x)
    }

    x[!duplicated(x)]
}

schema_infer__array_rest <- function(x, keys, arrays) {
    if (!length(x)) {
        return(NULL)
    }

    nodes <- schema_infer__dedupe_nodes(lapply(x, schema_infer__node, keys = keys, arrays = arrays))
    if (length(nodes) == 1L) {
        return(nodes[[1L]])
    }

    list(any = nodes)
}

schema_infer__fields <- function(x, keys, arrays) {
    if (schema_infer__has_named_elements(x)) {
        nms <- names(x)
        return(stats::setNames(
            lapply(nms, function(name) schema_infer__node(x[[name]], keys = keys, arrays = arrays)),
            nms
        ))
    }

    NULL
}

schema_infer__atomic_kind <- function(x) {
    if (inherits(x, "Date")) {
        return(schema_infer__kind("date", label = class(x)[[1L]]))
    }

    if (inherits(x, "POSIXct")) {
        return(schema_infer__kind("POSIXct", label = class(x)[[1L]]))
    }

    if (is.factor(x)) {
        return(schema_infer__kind("factor"))
    }

    if (is.logical(x)) {
        return(schema_infer__kind(if (length(x) == 1L && !is.na(x)) "flag" else "logical"))
    }

    if (is.integer(x)) {
        return(schema_infer__kind(if (length(x) == 1L && !is.na(x)) "int" else "integer"))
    }

    if (is.double(x)) {
        return(schema_infer__kind(if (length(x) == 1L && !is.na(x)) "number" else "numeric"))
    }

    if (is.character(x)) {
        return(schema_infer__kind(if (length(x) == 1L && !is.na(x)) "string" else "character"))
    }

    if (is.complex(x)) {
        return(schema_infer__kind("complex"))
    }

    if (is.raw(x)) {
        return(schema_infer__kind("raw"))
    }

    NULL
}

schema_infer__node <- function(x, keys = "none", arrays = "none") {
    if (inherits(x, "data.table")) {
        return(schema_infer__check_node(
            "data_table",
            fields = schema_infer__fields(x, keys = keys, arrays = arrays),
            keys_rule = schema_infer__keys_rule(x, keys)
        ))
    }

    if (inherits(x, c("tbl_df", "tbl"))) {
        return(schema_infer__check_node(
            "tibble",
            fields = schema_infer__fields(x, keys = keys, arrays = arrays),
            keys_rule = schema_infer__keys_rule(x, keys)
        ))
    }

    if (is.data.frame(x)) {
        return(schema_infer__check_node(
            "data_frame",
            fields = schema_infer__fields(x, keys = keys, arrays = arrays),
            keys_rule = schema_infer__keys_rule(x, keys)
        ))
    }

    if (is.null(x)) {
        return(schema_infer__check_node("null"))
    }

    if (is.list(x)) {
        if (identical(arrays, "rest") && schema_infer__is_unnamed_list(x)) {
            return(schema_infer__check_node(
                "list",
                keys_rule = list(type = "unnamed"),
                rest = schema_infer__array_rest(x, keys = keys, arrays = arrays)
            ))
        }

        return(schema_infer__check_node(
            "list",
            fields = schema_infer__fields(x, keys = keys, arrays = arrays),
            keys_rule = schema_infer__keys_rule(x, keys)
        ))
    }

    atomic_kind <- schema_infer__atomic_kind(x)
    if (!is.null(atomic_kind)) {
        return(schema_infer__check_node(atomic_kind, keys_rule = schema_infer__keys_rule(x, keys)))
    }

    stop(
        sprintf(
            paste(
                "`schema_infer()` does not support objects of class {%s}.",
                "Please construct the schema manually with authoring helpers."
            ),
            paste(class(x), collapse = ", ")
        ),
        call. = FALSE
    )
}


# -------------------- schema-json-schema.R

# shared constants & helpers {{{
SCHEMA_JSON_SCHEMA_DRAFT_2020_12 <- "https://json-schema.org/draft/2020-12/schema"

SCHEMA_JSON_SCHEMA_ANNOTATIONS <- c(
    "title",
    "$id",
    "$comment",
    "default",
    "examples",
    "deprecated",
    "readOnly",
    "writeOnly"
)

SCHEMA_JSON_SCHEMA_UNSUPPORTED_KEYWORDS <- c(
    "format",
    "if",
    "then",
    "else",
    "dependentRequired",
    "dependentSchemas",
    "dependencies",
    "unevaluatedProperties",
    "unevaluatedItems",
    "contains",
    "minContains",
    "maxContains",
    "propertyNames",
    "multipleOf",
    "exclusiveMinimum",
    "exclusiveMaximum",
    "contentEncoding",
    "contentMediaType",
    "contentSchema",
    "$anchor",
    "$dynamicRef",
    "$dynamicAnchor",
    "$vocabulary",
    "definitions",
    "additionalItems"
)

SCHEMA_JSON_SCHEMA_SUPPORTED_KEYWORDS <- c(
    "$schema",
    "$defs",
    "$ref",
    "description",
    "type",
    "enum",
    "const",
    "minLength",
    "maxLength",
    "pattern",
    "minimum",
    "maximum",
    "properties",
    "patternProperties",
    "required",
    "additionalProperties",
    "minProperties",
    "maxProperties",
    "items",
    "prefixItems",
    "minItems",
    "maxItems",
    "uniqueItems",
    "allOf",
    "anyOf",
    "oneOf",
    "not",
    "x-schemate"
)

SCHEMA_JSON_SCHEMA_SHARED_KEYS <- c("$defs", "$ref", "description", "not")

SCHEMA_JSON_SCHEMA_DETECT_KEYS <- setdiff(
    c(
        SCHEMA_JSON_SCHEMA_SUPPORTED_KEYWORDS,
        SCHEMA_JSON_SCHEMA_ANNOTATIONS,
        SCHEMA_JSON_SCHEMA_UNSUPPORTED_KEYWORDS
    ),
    SCHEMA_JSON_SCHEMA_SHARED_KEYS
)

SCHEMA_JSON_SCHEMA_SCHEMATE_KEYS <- c(
    "version",
    "check",
    "fields",
    "groups",
    "patterns",
    "positions",
    "rest",
    "keys",
    "all",
    "any",
    "one"
)

SCHEMA_JSON_SCHEMA_TYPES <- c("string", "number", "integer", "boolean", "null", "object", "array")
SCHEMA_JSON_SCHEMA_STRING_KEYWORDS <- c("minLength", "maxLength", "pattern")
SCHEMA_JSON_SCHEMA_NUMBER_KEYWORDS <- c("minimum", "maximum")
SCHEMA_JSON_SCHEMA_OBJECT_KEYWORDS <- c(
    "properties",
    "patternProperties",
    "required",
    "additionalProperties",
    "minProperties",
    "maxProperties"
)
SCHEMA_JSON_SCHEMA_ARRAY_KEYWORDS <- c("items", "prefixItems", "minItems", "maxItems", "uniqueItems")
SCHEMA_JSON_SCHEMA_COMBINATOR_KEYWORDS <- c("allOf", "anyOf", "oneOf", "not")
SCHEMA_JSON_SCHEMA_EXT_KEYS <- c("version", "check", "keys", "groups", "pattern_overlap")

SCHEMA_JSON_SCHEMA_VECTOR_CHECK_ARGS <- c(
    "choices",
    "types",
    "levels",
    "classes",
    "key",
    "index",
    "y",
    "d",
    "extension"
)

SCHEMA_JSON_SCHEMA_VECTOR_NAMES_ARGS <- c(
    "subset.of",
    "must.include",
    "permutation.of",
    "identical.to",
    "disjunct.from"
)

SCHEMA_JSON_SCHEMA_ATOMIC_VECTOR_KINDS <- c(
    "character",
    "numeric",
    "double",
    "integerish",
    "integer",
    "logical",
    "subset"
)

SCHEMA_JSON_SCHEMA_NA_VECTOR_KINDS <- c(
    "character",
    "numeric",
    "integerish",
    "logical"
)

schema_json_schema__error <- function(path, message) {
    stop(sprintf("JSON Schema at '%s' is invalid:\n- %s", path, message), call. = FALSE)
}

schema_json_schema__empty_object <- function() {
    stats::setNames(list(), character())
}

schema_json_schema__as_json_array <- function(x) {
    if (is.null(x) || !length(x)) {
        return(list())
    }
    unname(as.list(x))
}

schema_json_schema__escape_pointer_token <- function(token) {
    token <- gsub("~", "~0", token, fixed = TRUE)
    gsub("/", "~1", token, fixed = TRUE)
}

schema_json_schema__unescape_pointer_token <- function(token) {
    token <- gsub("~1", "/", token, fixed = TRUE)
    gsub("~0", "~", token, fixed = TRUE)
}

schema_json_schema__is_whole_number <- function(x) {
    checkmate::test_number(x, finite = TRUE) &&
        abs(x - round(x)) <= sqrt(.Machine$double.eps)
}

schema_json_schema__to_safe_int <- function(val) {
    if (schema_json_schema__is_whole_number(val) && abs(val) <= .Machine$integer.max) {
        return(as.integer(round(val)))
    }
    val
}

schema_json_schema__assert_nonneg_int <- function(x, keyword, path) {
    if (!schema_json_schema__is_whole_number(x) || x < 0) {
        schema_json_schema__error(
            path,
            sprintf("Keyword `%s` must be a non-negative integer.", keyword)
        )
    }
    schema_json_schema__to_safe_int(x)
}

schema_json_schema__assert_number <- function(x, keyword, path) {
    if (!checkmate::test_number(x, finite = TRUE)) {
        schema_json_schema__error(
            path,
            sprintf("Keyword `%s` must be a finite number.", keyword)
        )
    }
    x
}

schema_json_schema__assert_flag <- function(x, keyword, path) {
    if (!checkmate::test_flag(x)) {
        schema_json_schema__error(
            path,
            sprintf("Keyword `%s` must be a boolean (`true` or `false`).", keyword)
        )
    }
    x
}

schema_json_schema__assert_string <- function(x, keyword, path) {
    if (!checkmate::test_string(x)) {
        schema_json_schema__error(
            path,
            sprintf("Keyword `%s` must be a string.", keyword)
        )
    }
    x
}

schema_json_schema__assert_named_map <- function(x, keyword, path) {
    if (!is.list(x) || (length(x) && !isTRUE(checkmate::check_names(names(x), type = "unique")))) {
        schema_json_schema__error(path, sprintf("Keyword `%s` must be a uniquely named object.", keyword))
    }
    invisible(TRUE)
}

schema_json_schema__find_pattern_overlap <- function(prop_names, patterns) {
    if (!length(prop_names) || !length(patterns)) {
        return(NULL)
    }
    for (pat in patterns) {
        hits <- prop_names[grepl(pat, prop_names)]
        if (length(hits)) {
            return(list(property = hits[[1L]], pattern = pat))
        }
    }
    NULL
}

schema_json_schema__check_max_chars <- function(kind, path) {
    if (!"max.chars" %in% schema_utils__checkmate_args(kind)) {
        schema_json_schema__error(
            path,
            sprintf(
                "Keyword `maxLength` requires `checkmate::check_%s(max.chars = ...)`, which is not supported by the installed version of `checkmate`.",
                kind
            )
        )
    }
}

schema_json_schema__extract_array <- function(x, keyword, path) {
    if (is.list(x)) {
        if (!is.null(names(x))) {
            schema_json_schema__error(path, sprintf("Keyword `%s` must be a JSON array, not an object.", keyword))
        }
        return(unname(x))
    }
    if (is.atomic(x) && !is.null(x)) {
        if (!is.null(names(x))) {
            schema_json_schema__error(path, sprintf("Keyword `%s` must be an unnamed array.", keyword))
        }
        return(unname(as.list(x)))
    }
    schema_json_schema__error(path, sprintf("Keyword `%s` must be a JSON array.", keyword))
}

schema_json_schema__extract_string_array <- function(x, keyword, path, unique = FALSE, min_len = 0L) {
    arr <- schema_json_schema__extract_array(x, keyword, path)
    if (length(arr) < min_len) {
        schema_json_schema__error(
            path,
            sprintf("Keyword `%s` must contain at least %d item(s).", keyword, min_len)
        )
    }
    if (!length(arr)) {
        return(character())
    }
    out <- character(length(arr))
    for (i in seq_along(arr)) {
        val <- arr[[i]]
        if (!checkmate::test_string(val)) {
            schema_json_schema__error(
                path,
                sprintf("Keyword `%s` item %d must be a string.", keyword, i)
            )
        }
        out[[i]] <- val
    }
    if (unique && anyDuplicated(out)) {
        schema_json_schema__error(
            path,
            sprintf("Keyword `%s` must not contain duplicate values ('%s').", keyword, out[duplicated(out)][[1L]])
        )
    }
    out
}

schema_json_schema__normalize_checkmate_args <- function(fun, args) {
    if (!length(args)) {
        return(list())
    }

    defaults <- as.list(formals(fun))
    matched <- match.call(
        definition = fun,
        call = as.call(c(list(quote(check), quote(.x)), args)),
        expand.dots = TRUE
    )
    matched <- as.list(matched)[-1L]
    matched$x <- NULL

    out <- list()
    for (name in names(matched)) {
        if (name %in% names(defaults) && !identical(defaults[[name]], quote(expr = ))) {
            def_expr <- defaults[[name]]
            if (identical(matched[[name]], def_expr)) {
                next
            }
            def_val <- tryCatch(eval(def_expr, envir = environment(fun)), error = function(e) NULL)
            if (!is.null(def_val) && identical(matched[[name]], def_val)) {
                next
            }
        }
        out[[name]] <- matched[[name]]
    }

    out
}

schema_json_schema__normalize_check_args <- function(kind, args) {
    schema_json_schema__normalize_checkmate_args(schema_utils__checkmate_fun(kind), args)
}

schema_json_schema__normalize_names_args <- function(args) {
    schema_json_schema__normalize_checkmate_args(checkmate::check_names, args)
}

schema_json_schema__detect_node_formats <- function(x, allow_shorthand = FALSE) {
    if (!is.list(x)) {
        return(character())
    }
    nms <- names(x)
    if (is.null(nms)) {
        return(character())
    }

    sm_keys <- if (allow_shorthand) c(SCHEMA_JSON_SCHEMA_SCHEMATE_KEYS, "kind") else SCHEMA_JSON_SCHEMA_SCHEMATE_KEYS
    js_hits <- intersect(nms, SCHEMA_JSON_SCHEMA_DETECT_KEYS)
    sm_hits <- intersect(nms, sm_keys)

    if (length(js_hits) && length(sm_hits)) {
        stop(
            sprintf(
                "Cannot auto-detect schema format: keys mix JSON Schema (%s) and schemate (%s) keywords.",
                paste0("'", js_hits, "'", collapse = ", "),
                paste0("'", sm_hits, "'", collapse = ", ")
            ),
            call. = FALSE
        )
    }

    found <- character()
    if (length(js_hits)) {
        found <- c(found, "json_schema")
    }
    if (length(sm_hits)) {
        found <- c(found, "schemate")
    }
    if (length(found)) {
        return(unique(found))
    }

    if ("$defs" %in% nms && is.list(x[["$defs"]])) {
        for (def_node in x[["$defs"]]) {
            found <- c(found, schema_json_schema__detect_node_formats(def_node, allow_shorthand = FALSE))
        }
    }
    if ("not" %in% nms && is.list(x[["not"]])) {
        found <- c(found, schema_json_schema__detect_node_formats(x[["not"]], allow_shorthand = TRUE))
    }

    found <- unique(found)
    if (!length(found) && all(nms %in% c("$defs", "description"))) {
        return("json_schema")
    }

    found
}

schema_json_schema__detect_format <- function(x) {
    if (!is.list(x) || is.null(names(x))) {
        return("schemate")
    }

    found <- schema_json_schema__detect_node_formats(x, allow_shorthand = FALSE)
    if (length(found) > 1L) {
        stop(
            "Cannot auto-detect schema format: document mixes JSON Schema and schemate keywords across definitions/nodes.",
            call. = FALSE
        )
    }

    if (identical(found, "json_schema")) "json_schema" else "schemate"
}

schema_json_schema__decode_tagged_value <- function(val) {
    tag <- val[["$schemate_type"]]
    if (identical(tag, "POSIXct")) {
        secs <- as.numeric(val[["epoch"]])
        if ("tzone" %in% names(val) && is.character(val[["tzone"]])) {
            return(structure(secs, class = c("POSIXct", "POSIXt"), tzone = val[["tzone"]]))
        }
        return(structure(secs, class = c("POSIXct", "POSIXt")))
    }

    raw_vals <- val[["values"]]
    if (!is.list(raw_vals)) {
        raw_vals <- as.list(raw_vals)
    }
    is_null_el <- function(el) is.null(el) || (is.list(el) && !length(el))
    if (identical(tag, "character")) {
        return(vapply(raw_vals, function(el) if (is_null_el(el)) NA_character_ else as.character(el), character(1L)))
    }
    if (identical(tag, "logical")) {
        return(vapply(raw_vals, function(el) if (is_null_el(el)) NA else as.logical(el), logical(1L)))
    }
    if (identical(tag, "integer")) {
        return(vapply(raw_vals, function(el) if (is_null_el(el)) NA_integer_ else as.integer(el), integer(1L)))
    }
    if (identical(tag, "double")) {
        return(vapply(raw_vals, function(el) {
            if (is_null_el(el)) {
                return(NA_real_)
            }
            if (is.character(el)) {
                return(switch(el, `NA` = NA_real_, `NaN` = NaN, `Inf` = Inf, `-Inf` = -Inf, as.numeric(el)))
            }
            as.numeric(el)
        }, numeric(1L)))
    }
    val
}

schema_json_schema__decode_arg_value <- function(val, name, vector_args) {
    if (is.list(val) && !is.null(names(val)) && "$schemate_type" %in% names(val)) {
        return(schema_json_schema__decode_tagged_value(val))
    }
    if (is.list(val) && is.null(names(val))) {
        if (!length(val)) {
            if (name %in% vector_args) {
                return(character(0))
            }
            return(list())
        }
        if (all(vapply(val, function(el) is.character(el) && length(el) == 1L, logical(1L)))) {
            return(vapply(val, identity, character(1L)))
        }
        if (all(vapply(val, function(el) is.logical(el) && length(el) == 1L, logical(1L)))) {
            return(vapply(val, identity, logical(1L)))
        }
        if (all(vapply(val, function(el) is.integer(el) && length(el) == 1L, logical(1L)))) {
            return(vapply(val, identity, integer(1L)))
        }
        if (all(vapply(val, function(el) is.numeric(el) && !is.logical(el) && length(el) == 1L, logical(1L)))) {
            return(vapply(val, as.numeric, numeric(1L)))
        }
    }
    val
}

schema_json_schema__decode_check_args <- function(kind, args, path) {
    if (is.null(args)) {
        return(list())
    }
    if (!is.list(args) || (length(args) && is.null(names(args)))) {
        schema_json_schema__error(path, "`x-schemate$check$args` must be a named object.")
    }
    if (!length(args)) {
        return(list())
    }

    out <- stats::setNames(vector("list", length(args)), names(args))
    for (nm in names(args)) {
        val <- schema_json_schema__decode_arg_value(args[[nm]], nm, SCHEMA_JSON_SCHEMA_VECTOR_CHECK_ARGS)
        if (identical(kind, "date") && nm %in% c("lower", "upper") && is.character(val)) {
            val <- as.Date(val)
        } else if (identical(kind, "posixct") && nm %in% c("lower", "upper") && is.character(val)) {
            val <- as.POSIXct(val, tz = "UTC")
        }
        out[[nm]] <- val
    }
    out
}

schema_json_schema__decode_names_args <- function(args, path) {
    if (!is.list(args) || (length(args) && is.null(names(args)))) {
        schema_json_schema__error(path, "`x-schemate$keys` must be `false`, `null`, or a named object.")
    }
    if (!length(args)) {
        return(list())
    }

    out <- stats::setNames(vector("list", length(args)), names(args))
    for (nm in names(args)) {
        out[[nm]] <- schema_json_schema__decode_arg_value(args[[nm]], nm, SCHEMA_JSON_SCHEMA_VECTOR_NAMES_ARGS)
    }
    out
}
# }}}

# import: from_json_schema {{{
schema_json_schema__import_ctx <- function(defs = character(), representation = "r", extensions = TRUE) {
    ctx <- new.env(parent = emptyenv())
    ctx$defs <- defs
    ctx$representation <- representation
    ctx$extensions <- extensions
    ctx
}

schema_json_schema__assert_draft_2020_12 <- function(schema_uri, path) {
    schema_json_schema__assert_string(schema_uri, "$schema", path)
    if (!grepl("^https?://json-schema\\.org/draft/2020-12/schema#?$", schema_uri, useBytes = TRUE)) {
        schema_json_schema__error(
            path,
            sprintf(
                "Unsupported `$schema` '%s'; only JSON Schema Draft 2020-12 ('%s') is supported.",
                schema_uri,
                SCHEMA_JSON_SCHEMA_DRAFT_2020_12
            )
        )
    }
}

schema_json_schema__assert_schema_object <- function(x, path) {
    if (checkmate::test_flag(x)) {
        schema_json_schema__error(
            path,
            sprintf("Boolean schema (`%s`) is not supported at node positions.", if (x) "true" else "false")
        )
    }
    if (!is.list(x)) {
        schema_json_schema__error(path, "Schema node must be a JSON object (named R list).")
    }
    if (length(x) > 0L) {
        res <- checkmate::check_names(names(x), type = "unique")
        if (!isTRUE(res)) {
            schema_json_schema__error(path, sprintf("Schema node must be a uniquely named object: %s", res))
        }
    }
}

schema_json_schema__validate_keywords <- function(x, path, root = FALSE) {
    nms <- names(x)
    if (!length(nms)) {
        return(invisible(TRUE))
    }

    if (!root && "$schema" %in% nms) {
        schema_json_schema__error(path, "`$schema` is only supported at the root schema document.")
    }
    if (!root && "$defs" %in% nms) {
        schema_json_schema__error(path, "`$defs` is only supported at the root schema document.")
    }

    unsup <- intersect(nms, SCHEMA_JSON_SCHEMA_UNSUPPORTED_KEYWORDS)
    if (length(unsup)) {
        schema_json_schema__error(
            path,
            sprintf(
                "Unsupported JSON Schema keyword(s): %s.",
                paste0("`", unsup, "`", collapse = ", ")
            )
        )
    }

    allowed <- c(SCHEMA_JSON_SCHEMA_SUPPORTED_KEYWORDS, SCHEMA_JSON_SCHEMA_ANNOTATIONS)
    unknown <- setdiff(nms, allowed)
    if (length(unknown)) {
        schema_json_schema__error(
            path,
            sprintf(
                "Unknown JSON Schema keyword(s): %s.",
                paste0("`", unknown, "`", collapse = ", ")
            )
        )
    }

    invisible(TRUE)
}

schema_json_schema__extract_desc <- function(x, path) {
    if (!"description" %in% names(x) || is.null(x[["description"]])) {
        return(NULL)
    }
    desc <- schema_json_schema__assert_string(x[["description"]], "description", path)
    if (!nzchar(desc)) {
        return(NULL)
    }
    desc
}

schema_json_schema__validate_ext <- function(ext, path, root = FALSE) {
    if (is.null(ext)) {
        return(NULL)
    }
    schema_json_schema__assert_named_map(ext, "x-schemate", path)
    allowed <- if (root) SCHEMA_JSON_SCHEMA_EXT_KEYS else setdiff(SCHEMA_JSON_SCHEMA_EXT_KEYS, "version")
    unknown <- setdiff(names(ext), allowed)
    if (length(unknown)) {
        schema_json_schema__error(
            path,
            sprintf(
                "Unknown key(s) in `x-schemate`: %s.",
                paste0("`", unknown, "`", collapse = ", ")
            )
        )
    }
    if ("pattern_overlap" %in% names(ext)) {
        schema_json_schema__assert_flag(ext[["pattern_overlap"]], "x-schemate$pattern_overlap", path)
    }
    ext
}

schema_json_schema__parse_ref <- function(ref, path, defs) {
    schema_json_schema__assert_string(ref, "$ref", path)

    if (!startsWith(ref, "#/$defs/")) {
        schema_json_schema__error(
            path,
            sprintf(
                "Unsupported `$ref` '%s'; only local `#/$defs/<name>` pointers are supported.",
                ref
            )
        )
    }

    raw_token <- substring(ref, nchar("#/$defs/") + 1L)
    if (!nzchar(raw_token)) {
        schema_json_schema__error(path, "`$ref` must specify a definition name after `#/$defs/`.")
    }
    if (grepl("/", raw_token, fixed = TRUE)) {
        schema_json_schema__error(
            path,
            sprintf("Unsupported `$ref` '%s'; nested JSON pointers under `#/$defs/` are not supported.", ref)
        )
    }

    def_name <- schema_json_schema__unescape_pointer_token(raw_token)
    if (grepl("/", def_name, fixed = TRUE)) {
        schema_json_schema__error(
            path,
            sprintf(
                "`$ref` '%s' decodes to definition name '%s' containing '/', which is forbidden in `SchemaDoc`.",
                ref,
                def_name
            )
        )
    }
    if (!def_name %in% defs) {
        schema_json_schema__error(
            path,
            sprintf("`$ref` target '#/$defs/%s' does not exist in `$defs`.", def_name)
        )
    }

    paste0("#/$defs/", def_name)
}

schema_json_schema__scalar_type <- function(val) {
    if (is.null(val)) {
        return("null")
    }
    if (checkmate::test_string(val)) {
        return("string")
    }
    if (checkmate::test_flag(val)) {
        return("boolean")
    }
    if (checkmate::test_number(val, finite = TRUE)) {
        if (is.integer(val) || schema_json_schema__is_whole_number(val)) {
            return("integer")
        }
        return("number")
    }
    NULL
}

schema_json_schema__scalar_matches_types <- function(val, types) {
    st <- schema_json_schema__scalar_type(val)
    if (is.null(st)) {
        return(FALSE)
    }
    if (st == "integer") {
        return(any(c("integer", "number") %in% types))
    }
    st %in% types
}

schema_json_schema__scalar_to_node <- function(val, preferred_types = NULL, desc = NULL) {
    if (is.null(val)) {
        return(SchemaNodeLeaf(value = SchemaRuleCheck(kind = "null"), desc = desc))
    }
    if (is.character(val)) {
        return(SchemaNodeLeaf(value = SchemaRuleCheck(kind = "choice", args = list(choices = val)), desc = desc))
    }
    if (is.logical(val)) {
        kind <- if (isTRUE(val)) "true" else "false"
        return(SchemaNodeLeaf(value = SchemaRuleCheck(kind = kind), desc = desc))
    }
    if (is.numeric(val)) {
        use_int <- if (!is.null(preferred_types)) {
            ("integer" %in% preferred_types) && !("number" %in% preferred_types)
        } else {
            is.integer(val)
        }
        kind <- if (use_int) "int" else "number"
        bound <- if (use_int) schema_json_schema__to_safe_int(val) else val
        return(SchemaNodeLeaf(
            value = SchemaRuleCheck(kind = kind, args = list(lower = bound, upper = bound)),
            desc = desc
        ))
    }
    stop("Internal error: expected JSON scalar value.", call. = FALSE)
}

schema_json_schema__import_const <- function(x, types, path, desc) {
    val <- x[["const"]]
    st <- schema_json_schema__scalar_type(val)
    if (is.null(st)) {
        schema_json_schema__error(
            path,
            "Keyword `const` only supports scalar values (string, number, integer, boolean, null); non-scalar values are not supported."
        )
    }
    if (!is.null(types) && !schema_json_schema__scalar_matches_types(val, types)) {
        schema_json_schema__error(
            path,
            sprintf("Keyword `const` value of type '%s' contradicts `type`.", st)
        )
    }
    schema_json_schema__scalar_to_node(val, preferred_types = types, desc = desc)
}

schema_json_schema__import_enum <- function(x, types, path, desc) {
    vals <- schema_json_schema__extract_array(x[["enum"]], "enum", path)
    if (!length(vals)) {
        schema_json_schema__error(path, "Keyword `enum` must not be empty.")
    }

    val_types <- character(length(vals))
    for (i in seq_along(vals)) {
        st <- schema_json_schema__scalar_type(vals[[i]])
        if (is.null(st)) {
            schema_json_schema__error(
                path,
                sprintf(
                    "Keyword `enum` item %d must be a scalar value (string, number, integer, boolean, null); non-scalar values are not supported.",
                    i
                )
            )
        }
        if (!is.null(types) && !schema_json_schema__scalar_matches_types(vals[[i]], types)) {
            schema_json_schema__error(
                path,
                sprintf("Keyword `enum` item %d of type '%s' contradicts `type`.", i, st)
            )
        }
        val_types[[i]] <- st
    }

    if (length(vals) == 1L) {
        return(schema_json_schema__scalar_to_node(vals[[1L]], preferred_types = types, desc = desc))
    }

    if (all(val_types == "string")) {
        choices <- unique(vapply(vals, identity, character(1L)))
        return(SchemaNodeLeaf(
            value = SchemaRuleCheck(kind = "choice", args = list(choices = choices)),
            desc = desc
        ))
    }

    if (all(val_types %in% c("string", "null")) && any(val_types == "string")) {
        str_vals <- vals[val_types == "string"]
        choices <- unique(vapply(str_vals, identity, character(1L)))
        return(SchemaNodeLeaf(
            value = SchemaRuleCheck(kind = "choice", args = list(choices = choices, null.ok = TRUE)),
            desc = desc
        ))
    }

    if (all(val_types == "null")) {
        return(SchemaNodeLeaf(value = SchemaRuleCheck(kind = "null"), desc = desc))
    }

    branches <- list()
    str_seen <- FALSE
    all_strings <- unique(vapply(vals[val_types == "string"], identity, character(1L)))

    for (i in seq_along(vals)) {
        if (val_types[[i]] == "string") {
            if (!str_seen) {
                branches[[length(branches) + 1L]] <- SchemaNodeLeaf(
                    value = SchemaRuleCheck(kind = "choice", args = list(choices = all_strings))
                )
                str_seen <- TRUE
            }
        } else {
            branches[[length(branches) + 1L]] <- schema_json_schema__scalar_to_node(
                vals[[i]],
                preferred_types = types
            )
        }
    }

    if (length(branches) == 1L) {
        out <- branches[[1L]]
        if (!is.null(desc)) {
            out <- S7::set_props(out, desc = desc)
        }
        return(out)
    }

    SchemaNodeAnyCmpt(branches = branches, desc = desc)
}

schema_json_schema__parse_types <- function(x, path) {
    if (!"type" %in% names(x)) {
        return(NULL)
    }
    raw_type <- x[["type"]]
    types <- if (checkmate::test_string(raw_type)) {
        raw_type
    } else {
        schema_json_schema__extract_string_array(raw_type, "type", path, unique = TRUE, min_len = 1L)
    }

    bad <- setdiff(types, SCHEMA_JSON_SCHEMA_TYPES)
    if (length(bad)) {
        schema_json_schema__error(
            path,
            sprintf(
                "Invalid `type` value(s): %s. Allowed types are: %s.",
                paste0("'", bad, "'", collapse = ", "),
                paste0("'", SCHEMA_JSON_SCHEMA_TYPES, "'", collapse = ", ")
            )
        )
    }
    types
}

schema_json_schema__import_string_args <- function(x, kind, path) {
    args <- list()
    if ("minLength" %in% names(x)) {
        args$min.chars <- schema_json_schema__assert_nonneg_int(x[["minLength"]], "minLength", path)
    }
    if ("maxLength" %in% names(x)) {
        schema_json_schema__check_max_chars(kind, path)
        args$max.chars <- schema_json_schema__assert_nonneg_int(x[["maxLength"]], "maxLength", path)
    }
    if ("pattern" %in% names(x)) {
        args$pattern <- schema_json_schema__assert_string(x[["pattern"]], "pattern", path)
    }
    args
}

schema_json_schema__import_number_args <- function(x, is_int, path) {
    args <- list()
    if ("minimum" %in% names(x)) {
        val <- schema_json_schema__assert_number(x[["minimum"]], "minimum", path)
        args$lower <- if (is_int) schema_json_schema__to_safe_int(val) else val
    }
    if ("maximum" %in% names(x)) {
        val <- schema_json_schema__assert_number(x[["maximum"]], "maximum", path)
        args$upper <- if (is_int) schema_json_schema__to_safe_int(val) else val
    }
    if (!is_int && (is.null(args$lower) || is.null(args$upper))) {
        args$finite <- TRUE
    }
    args
}

schema_json_schema__import_string <- function(x, path, null_ok = FALSE, desc = NULL) {
    args <- schema_json_schema__import_string_args(x, "string", path)
    if (isTRUE(null_ok)) {
        args$null.ok <- TRUE
    }
    SchemaNodeLeaf(value = SchemaRuleCheck(kind = "string", args = args), desc = desc)
}

schema_json_schema__import_number <- function(x, kind, path, null_ok = FALSE, desc = NULL) {
    args <- schema_json_schema__import_number_args(x, identical(kind, "int"), path)
    if (isTRUE(null_ok)) {
        args$null.ok <- TRUE
    }
    SchemaNodeLeaf(value = SchemaRuleCheck(kind = kind, args = args), desc = desc)
}

schema_json_schema__import_boolean <- function(null_ok = FALSE, desc = NULL) {
    args <- if (isTRUE(null_ok)) list(null.ok = TRUE) else list()
    SchemaNodeLeaf(value = SchemaRuleCheck(kind = "flag", args = args), desc = desc)
}

schema_json_schema__import_null <- function(desc = NULL) {
    SchemaNodeLeaf(value = SchemaRuleCheck(kind = "null"), desc = desc)
}

schema_json_schema__apply_ext_groups <- function(exact, groups_raw, path) {
    if (is.null(groups_raw)) {
        return(exact)
    }
    groups_list <- schema_json_schema__extract_array(groups_raw, "x-schemate$groups", path)
    if (!length(groups_list)) {
        return(exact)
    }

    exact_map <- stats::setNames(
        lapply(exact, function(b) b@target),
        vapply(exact, function(b) b@keys[[1L]], character(1L))
    )
    prop_names <- names(exact_map)

    parsed_groups <- vector("list", length(groups_list))
    seen <- character()
    for (i in seq_along(groups_list)) {
        g_keys <- schema_json_schema__extract_string_array(
            groups_list[[i]],
            sprintf("x-schemate$groups[%d]", i),
            path,
            unique = TRUE,
            min_len = 2L
        )
        missing_keys <- setdiff(g_keys, prop_names)
        if (length(missing_keys)) {
            schema_json_schema__error(
                path,
                sprintf(
                    "`x-schemate$groups[%d]` references unknown property key(s): %s.",
                    i,
                    paste0("'", missing_keys, "'", collapse = ", ")
                )
            )
        }
        overlap <- intersect(g_keys, seen)
        if (length(overlap)) {
            schema_json_schema__error(
                path,
                sprintf(
                    "`x-schemate$groups[%d]` duplicates key(s) already in another group: %s.",
                    i,
                    paste0("'", overlap, "'", collapse = ", ")
                )
            )
        }
        seen <- c(seen, g_keys)
        parsed_groups[[i]] <- g_keys
    }

    key_to_group <- stats::setNames(integer(length(seen)), seen)
    for (i in seq_along(parsed_groups)) {
        key_to_group[parsed_groups[[i]]] <- i
    }

    emitted_groups <- logical(length(parsed_groups))
    out <- list()
    for (nm in prop_names) {
        if (nm %in% names(key_to_group)) {
            gi <- key_to_group[[nm]]
            if (!emitted_groups[[gi]]) {
                g_keys <- parsed_groups[[gi]]
                out[[length(out) + 1L]] <- SchemaBindingExactCmpt(
                    keys = g_keys,
                    target = exact_map[[g_keys[[1L]]]]
                )
                emitted_groups[[gi]] <- TRUE
            }
        } else {
            out[[length(out) + 1L]] <- SchemaBindingExactCmpt(
                keys = nm,
                target = exact_map[[nm]]
            )
        }
    }

    out
}

schema_json_schema__decode_ext_check <- function(check_ext, path) {
    if (!is.list(check_ext) || !"kind" %in% names(check_ext)) {
        schema_json_schema__error(path, "`x-schemate$check` must be an object with a `kind` string.")
    }
    kind <- schema_json_schema__assert_string(check_ext[["kind"]], "x-schemate$check$kind", path)
    args <- schema_json_schema__decode_check_args(kind, check_ext[["args"]], path)
    SchemaRuleCheck(kind = kind, args = args)
}

schema_json_schema__decode_ext_keys <- function(keys_ext, path) {
    if (is.null(keys_ext) || isFALSE(keys_ext)) {
        return(NULL)
    }
    if (is.logical(keys_ext)) {
        schema_json_schema__error(path, "`x-schemate$keys` must be `false`, `null`, or a named object.")
    }
    SchemaRuleNames(args = schema_json_schema__decode_names_args(keys_ext, path))
}

schema_json_schema__import_object <- function(x, path, ctx, desc = NULL, ext = NULL) {
    value_args <- list()
    if ("minProperties" %in% names(x)) {
        value_args$min.len <- schema_json_schema__assert_nonneg_int(x[["minProperties"]], "minProperties", path)
    }
    if ("maxProperties" %in% names(x)) {
        value_args$max.len <- schema_json_schema__assert_nonneg_int(x[["maxProperties"]], "maxProperties", path)
    }

    exact <- list()
    prop_names <- character()
    if ("properties" %in% names(x)) {
        props <- x[["properties"]]
        schema_json_schema__assert_named_map(props, "properties", path)
        prop_names <- schema_utils__coalesce(names(props), character())
        exact <- lapply(prop_names, function(nm) {
            SchemaBindingExactCmpt(
                keys = nm,
                target = schema_json_schema__import_node(
                    props[[nm]],
                    path = paste0(path, "$properties$", nm),
                    ctx = ctx,
                    root = FALSE
                )
            )
        })
    }

    patterns <- list()
    pat_names <- character()
    if ("patternProperties" %in% names(x)) {
        pprops <- x[["patternProperties"]]
        schema_json_schema__assert_named_map(pprops, "patternProperties", path)
        pat_names <- schema_utils__coalesce(names(pprops), character())
        if (length(pat_names)) {
            patterns <- lapply(pat_names, function(pat) {
                SchemaBindingPatternCmpt(
                    pattern = pat,
                    target = schema_json_schema__import_node(
                        pprops[[pat]],
                        path = paste0(path, "$patternProperties$", pat),
                        ctx = ctx,
                        root = FALSE
                    )
                )
            })
        }
    }

    allow_overlap <- ctx$extensions && !is.null(ext) && isTRUE(ext[["pattern_overlap"]])
    if (!allow_overlap) {
        overlap <- schema_json_schema__find_pattern_overlap(prop_names, pat_names)
        if (!is.null(overlap)) {
            schema_json_schema__error(
                path,
                sprintf(
                    "Declared property '%s' overlaps `patternProperties` regex '%s'. In Draft 2020-12 both schemas apply, whereas `schemate` applies `patterns` only to keys not matched by `fields`/`groups`.",
                    overlap$property,
                    overlap$pattern
                )
            )
        }
    }

    keys_args <- list(type = "named")
    if ("required" %in% names(x)) {
        req <- schema_json_schema__extract_string_array(x[["required"]], "required", path, unique = TRUE, min_len = 0L)
        if (length(req)) {
            keys_args$must.include <- req
        }
    }

    rest <- NULL
    if ("additionalProperties" %in% names(x)) {
        add_props <- x[["additionalProperties"]]
        if (checkmate::test_flag(add_props)) {
            if (isFALSE(add_props)) {
                if (length(patterns)) {
                    schema_json_schema__error(
                        path,
                        "`additionalProperties: false` cannot be combined with `patternProperties` in `schemate`."
                    )
                }
                keys_args$subset.of <- prop_names
            }
        } else if (is.list(add_props)) {
            rest <- schema_json_schema__import_node(
                add_props,
                path = paste0(path, "$additionalProperties"),
                ctx = ctx,
                root = FALSE
            )
        } else {
            schema_json_schema__error(
                path,
                "Keyword `additionalProperties` must be a boolean or a schema object."
            )
        }
    }

    if (ctx$extensions && !is.null(ext) && "groups" %in% names(ext)) {
        exact <- schema_json_schema__apply_ext_groups(exact, ext[["groups"]], path)
    }

    value <- SchemaRuleCheck(kind = "list", args = value_args)
    name_rule <- SchemaRuleNames(args = keys_args)

    if (ctx$extensions && !is.null(ext)) {
        if ("check" %in% names(ext)) {
            value <- schema_json_schema__decode_ext_check(ext[["check"]], path)
        }
        if ("keys" %in% names(ext)) {
            name_rule <- schema_json_schema__decode_ext_keys(ext[["keys"]], path)
        }
    }

    SchemaNodeContainerCmpt(
        value = value,
        name = name_rule,
        exact = exact,
        patterns = patterns,
        positions = list(),
        rest = rest,
        desc = desc
    )
}

schema_json_schema__try_atomic_array <- function(x, path, ctx, bounds, null_ok = FALSE, desc = NULL) {
    if ("prefixItems" %in% names(x) || !"items" %in% names(x)) {
        return(NULL)
    }
    items <- x[["items"]]
    if (!is.list(items)) {
        return(NULL)
    }

    items_path <- paste0(path, "$items")
    schema_json_schema__assert_schema_object(items, items_path)
    schema_json_schema__validate_keywords(items, items_path, root = FALSE)

    if (ctx$extensions && "x-schemate" %in% names(items)) {
        return(NULL)
    }

    item_nms <- setdiff(names(items), c(SCHEMA_JSON_SCHEMA_ANNOTATIONS, "description", "x-schemate"))
    if (!length(item_nms)) {
        return(NULL)
    }
    if (any(c("$ref", "const", SCHEMA_JSON_SCHEMA_COMBINATOR_KEYWORDS) %in% item_nms)) {
        return(NULL)
    }

    min_items <- bounds$min
    max_items <- bounds$max
    unique_items <- isTRUE(bounds$unique)

    item_types <- schema_json_schema__parse_types(items, items_path)

    # Case 1: items is homogeneous string enum -> `subset` (or `all(character, subset)`)
    if ("enum" %in% item_nms) {
        if (!is.null(item_types) && !identical(item_types, "string")) {
            return(NULL)
        }
        if (any(setdiff(item_nms, c("type", "enum", SCHEMA_JSON_SCHEMA_STRING_KEYWORDS)) != "")) {
            return(NULL)
        }
        vals <- schema_json_schema__extract_array(items[["enum"]], "enum", items_path)
        if (!length(vals)) {
            schema_json_schema__error(items_path, "Keyword `enum` must not be empty.")
        }
        if (!all(vapply(vals, checkmate::test_string, logical(1L)))) {
            return(NULL)
        }
        choices <- unique(vapply(vals, identity, character(1L)))
        has_str_constraints <- any(SCHEMA_JSON_SCHEMA_STRING_KEYWORDS %in% item_nms)

        if (
            !has_str_constraints &&
                is.null(max_items) &&
                !unique_items &&
                (is.null(min_items) || min_items %in% c(0L, 1L))
        ) {
            sub_args <- list(choices = choices)
            if (identical(min_items, 1L)) {
                sub_args$empty.ok <- FALSE
            }
            sub_node <- SchemaNodeLeaf(
                value = SchemaRuleCheck(kind = "subset", args = sub_args),
                desc = if (isTRUE(null_ok)) NULL else desc
            )
            if (isTRUE(null_ok)) {
                return(SchemaNodeAnyCmpt(
                    branches = list(sub_node, schema_json_schema__import_null()),
                    desc = desc
                ))
            }
            return(sub_node)
        }

        char_args <- c(
            list(any.missing = FALSE),
            schema_json_schema__import_string_args(items, "character", items_path)
        )
        if (!is.null(min_items)) char_args$min.len <- min_items
        if (!is.null(max_items)) char_args$max.len <- max_items
        if (unique_items) char_args$unique <- TRUE

        core <- SchemaNodeAllCmpt(
            branches = list(
                SchemaNodeLeaf(value = SchemaRuleCheck(kind = "character", args = char_args)),
                SchemaNodeLeaf(value = SchemaRuleCheck(kind = "subset", args = list(choices = choices)))
            ),
            desc = if (isTRUE(null_ok)) NULL else desc
        )
        if (isTRUE(null_ok)) {
            return(SchemaNodeAnyCmpt(
                branches = list(core, schema_json_schema__import_null()),
                desc = desc
            ))
        }
        return(core)
    }

    if (is.null(item_types) || length(item_types) != 1L) {
        return(NULL)
    }
    scalar_t <- item_types[[1L]]
    if (!scalar_t %in% c("string", "number", "integer", "boolean")) {
        return(NULL)
    }

    args <- list(any.missing = FALSE)
    if (scalar_t == "string") {
        extra_kw <- setdiff(item_nms, c("type", SCHEMA_JSON_SCHEMA_STRING_KEYWORDS))
        if (length(extra_kw)) {
            schema_json_schema__error(
                items_path,
                sprintf("Keyword(s) %s are not valid for `type: \"string\"`.", paste0("`", extra_kw, "`", collapse = ", "))
            )
        }
        args <- c(args, schema_json_schema__import_string_args(items, "character", items_path))
        kind <- "character"
    } else if (scalar_t %in% c("number", "integer")) {
        extra_kw <- setdiff(item_nms, c("type", SCHEMA_JSON_SCHEMA_NUMBER_KEYWORDS))
        if (length(extra_kw)) {
            schema_json_schema__error(
                items_path,
                sprintf("Keyword(s) %s are not valid for `type: \"%s\"`.", paste0("`", extra_kw, "`", collapse = ", "), scalar_t)
            )
        }
        is_int <- identical(scalar_t, "integer")
        args <- c(args, schema_json_schema__import_number_args(items, is_int, items_path))
        kind <- if (is_int) "integerish" else "numeric"
    } else {
        extra_kw <- setdiff(item_nms, "type")
        if (length(extra_kw)) {
            schema_json_schema__error(
                items_path,
                sprintf("Keyword(s) %s are not valid for `type: \"boolean\"`.", paste0("`", extra_kw, "`", collapse = ", "))
            )
        }
        kind <- "logical"
    }

    if (!is.null(min_items)) args$min.len <- min_items
    if (!is.null(max_items)) args$max.len <- max_items
    if (unique_items) args$unique <- TRUE
    if (isTRUE(null_ok)) args$null.ok <- TRUE

    SchemaNodeLeaf(value = SchemaRuleCheck(kind = kind, args = args), desc = desc)
}

schema_json_schema__atomic_item_stub <- function(x, ctx) {
    if (!identical(ctx$representation, "r") || !is.list(x)) {
        return(NULL)
    }
    if ("prefixItems" %in% names(x) || !"items" %in% names(x) || !is.list(x[["items"]])) {
        return(NULL)
    }
    probe <- tryCatch(
        schema_json_schema__try_atomic_array(
            x = list(type = "array", items = x[["items"]]),
            path = "$",
            ctx = ctx,
            bounds = list(min = NULL, max = NULL, unique = FALSE)
        ),
        error = function(e) NULL
    )
    if (is.null(probe)) {
        return(NULL)
    }
    items <- x[["items"]]
    if ("enum" %in% names(items)) {
        return(list(type = "string"))
    }
    item_types <- schema_json_schema__parse_types(items, "$")
    list(type = item_types[[1L]])
}

schema_json_schema__atomic_stubs_compatible <- function(a, b) {
    ta <- a[["type"]]
    tb <- b[["type"]]
    identical(ta, tb) || all(c(ta, tb) %in% c("integer", "number"))
}

schema_json_schema__allof_atomic_stub <- function(raw_branches, ctx) {
    if (!identical(ctx$representation, "r")) {
        return(NULL)
    }
    found <- NULL
    for (br in raw_branches) {
        stub <- schema_json_schema__atomic_item_stub(br, ctx)
        if (!is.null(stub)) {
            if (is.null(found)) {
                found <- stub
            } else if (identical(found[["type"]], "number") && identical(stub[["type"]], "integer")) {
                found <- stub
            }
        }
    }
    found
}

schema_json_schema__import_array <- function(
    x,
    path,
    ctx,
    null_ok = FALSE,
    desc = NULL,
    ext = NULL,
    enclosing_items = NULL,
    enclosing_conjunctive = FALSE
) {
    min_items <- if ("minItems" %in% names(x)) {
        schema_json_schema__assert_nonneg_int(x[["minItems"]], "minItems", path)
    } else {
        NULL
    }
    max_items <- if ("maxItems" %in% names(x)) {
        schema_json_schema__assert_nonneg_int(x[["maxItems"]], "maxItems", path)
    } else {
        NULL
    }
    unique_items <- if ("uniqueItems" %in% names(x)) {
        schema_json_schema__assert_flag(x[["uniqueItems"]], "uniqueItems", path)
    } else {
        FALSE
    }
    bounds <- list(min = min_items, max = max_items, unique = unique_items)

    if (identical(ctx$representation, "r") && (is.null(ext) || !"check" %in% names(ext))) {
        if (!is.null(enclosing_items)) {
            if ("prefixItems" %in% names(x)) {
                if (isTRUE(enclosing_conjunctive)) {
                    schema_json_schema__error(
                        path,
                        "`prefixItems` cannot be combined with an enclosing homogeneous scalar array in `representation = \"r\"`; use `representation = \"json\"` instead."
                    )
                }
            } else if (!"items" %in% names(x)) {
                x_with_items <- c(x, list(items = enclosing_items))
                atomic_node <- schema_json_schema__try_atomic_array(
                    x = x_with_items,
                    path = path,
                    ctx = ctx,
                    bounds = bounds,
                    null_ok = null_ok,
                    desc = desc
                )
                if (!is.null(atomic_node)) {
                    return(atomic_node)
                }
            } else {
                atomic_node <- schema_json_schema__try_atomic_array(
                    x = x,
                    path = path,
                    ctx = ctx,
                    bounds = bounds,
                    null_ok = null_ok,
                    desc = desc
                )
                if (isTRUE(enclosing_conjunctive)) {
                    if (is.null(atomic_node)) {
                        schema_json_schema__error(
                            path,
                            "Non-atomic `items` cannot be combined with an enclosing homogeneous scalar array in `representation = \"r\"`; use `representation = \"json\"` instead."
                        )
                    }
                    branch_stub <- schema_json_schema__atomic_item_stub(x, ctx)
                    if (!is.null(branch_stub) && !schema_json_schema__atomic_stubs_compatible(enclosing_items, branch_stub)) {
                        schema_json_schema__error(
                            path,
                            sprintf(
                                "Array `items` of type '%s' conflicts with enclosing homogeneous scalar array of type '%s'.",
                                branch_stub[["type"]],
                                enclosing_items[["type"]]
                            )
                        )
                    }
                    return(atomic_node)
                }
                if (!is.null(atomic_node)) {
                    return(atomic_node)
                }
            }
        } else {
            atomic_node <- schema_json_schema__try_atomic_array(
                x = x,
                path = path,
                ctx = ctx,
                bounds = bounds,
                null_ok = null_ok,
                desc = desc
            )
            if (!is.null(atomic_node)) {
                return(atomic_node)
            }
        }
    }

    if (isTRUE(unique_items)) {
        schema_json_schema__error(
            path,
            "`uniqueItems: true` is not supported on non-atomic list arrays."
        )
    }

    positions <- list()
    if ("prefixItems" %in% names(x)) {
        raw_prefix <- schema_json_schema__extract_array(x[["prefixItems"]], "prefixItems", path)
        if (!length(raw_prefix)) {
            schema_json_schema__error(path, "Keyword `prefixItems` must be a non-empty array.")
        }
        positions <- lapply(seq_along(raw_prefix), function(i) {
            schema_json_schema__import_node(
                raw_prefix[[i]],
                path = sprintf("%s$prefixItems[%d]", path, i),
                ctx = ctx,
                root = FALSE
            )
        })
    }

    rest <- NULL
    if ("items" %in% names(x)) {
        raw_items <- x[["items"]]
        if (checkmate::test_flag(raw_items)) {
            if (isTRUE(raw_items)) {
                schema_json_schema__error(path, "Boolean schema `items: true` is not supported.")
            }
            if (!length(positions)) {
                schema_json_schema__error(
                    path,
                    "Boolean schema `items: false` is only supported together with `prefixItems`."
                )
            }
            n_pos <- length(positions)
            max_items <- if (is.null(max_items)) n_pos else min(max_items, n_pos)
        } else if (is.list(raw_items)) {
            rest <- schema_json_schema__import_node(
                raw_items,
                path = paste0(path, "$items"),
                ctx = ctx,
                root = FALSE
            )
        } else {
            schema_json_schema__error(
                path,
                "Keyword `items` must be a schema object (or `false` when combined with `prefixItems`)."
            )
        }
    }

    value_args <- list()
    if (!is.null(min_items)) value_args$min.len <- min_items
    if (!is.null(max_items)) value_args$max.len <- max_items

    value <- SchemaRuleCheck(kind = "list", args = value_args)
    name_rule <- SchemaRuleNames(args = list(type = "unnamed"))

    if (ctx$extensions && !is.null(ext)) {
        if ("check" %in% names(ext)) {
            value <- schema_json_schema__decode_ext_check(ext[["check"]], path)
        }
        if ("keys" %in% names(ext)) {
            name_rule <- schema_json_schema__decode_ext_keys(ext[["keys"]], path)
        }
    }

    container <- SchemaNodeContainerCmpt(
        value = value,
        name = name_rule,
        exact = list(),
        patterns = list(),
        positions = positions,
        rest = rest,
        desc = if (isTRUE(null_ok)) NULL else desc
    )

    if (isTRUE(null_ok)) {
        return(SchemaNodeAnyCmpt(
            branches = list(container, schema_json_schema__import_null()),
            desc = desc
        ))
    }

    container
}

schema_json_schema__import_with_ext_check <- function(x, ext, path, ctx, desc) {
    value <- schema_json_schema__decode_ext_check(ext[["check"]], path)
    kind <- value@kind

    if (!schema_spec__kind_is_container(kind)) {
        name_rule <- if ("keys" %in% names(ext)) {
            schema_json_schema__decode_ext_keys(ext[["keys"]], path)
        } else {
            NULL
        }
        return(SchemaNodeLeaf(value = value, name = name_rule, desc = desc))
    }

    source_node <- x
    if (
        "anyOf" %in% names(x) &&
            !any(c(SCHEMA_JSON_SCHEMA_OBJECT_KEYWORDS, SCHEMA_JSON_SCHEMA_ARRAY_KEYWORDS) %in% names(x))
    ) {
        branches <- schema_json_schema__extract_array(x[["anyOf"]], "anyOf", path)
        if (length(branches) == 2L && is.list(branches[[1L]]) && is.list(branches[[2L]]) && identical(branches[[2L]][["type"]], "null")) {
            source_node <- branches[[1L]]
            schema_json_schema__assert_schema_object(source_node, paste0(path, "$anyOf[1]"))
            schema_json_schema__validate_keywords(source_node, paste0(path, "$anyOf[1]"), root = FALSE)
        }
    }

    src_types <- schema_json_schema__parse_types(source_node, path)
    is_unnamed <- ("keys" %in% names(ext) && is.list(ext[["keys"]]) && identical(ext[["keys"]][["type"]], "unnamed")) ||
        identical(src_types, "array") ||
        any(SCHEMA_JSON_SCHEMA_ARRAY_KEYWORDS %in% names(source_node))

    if (is_unnamed) {
        return(schema_json_schema__import_array(
            x = source_node,
            path = path,
            ctx = ctx,
            null_ok = FALSE,
            desc = desc,
            ext = ext
        ))
    }

    if (
        identical(src_types, c("object", "array")) ||
            identical(src_types, c("object", "array", "null")) ||
            (!length(src_types) && !any(SCHEMA_JSON_SCHEMA_OBJECT_KEYWORDS %in% names(source_node)))
    ) {
        name_rule <- if ("keys" %in% names(ext)) {
            schema_json_schema__decode_ext_keys(ext[["keys"]], path)
        } else {
            NULL
        }
        return(SchemaNodeContainerCmpt(
            value = value,
            name = name_rule,
            exact = list(),
            patterns = list(),
            positions = list(),
            rest = NULL,
            desc = desc
        ))
    }

    schema_json_schema__import_object(x = source_node, path = path, ctx = ctx, desc = desc, ext = ext)
}

schema_json_schema__filter_for_type <- function(x, single_type) {
    keep <- switch(
        single_type,
        string = c("type", SCHEMA_JSON_SCHEMA_STRING_KEYWORDS),
        number = c("type", SCHEMA_JSON_SCHEMA_NUMBER_KEYWORDS),
        integer = c("type", SCHEMA_JSON_SCHEMA_NUMBER_KEYWORDS),
        boolean = "type",
        null = "type",
        object = c("type", SCHEMA_JSON_SCHEMA_OBJECT_KEYWORDS),
        array = c("type", SCHEMA_JSON_SCHEMA_ARRAY_KEYWORDS),
        "type"
    )
    out <- x[intersect(names(x), keep)]
    out[["type"]] <- single_type
    out
}

schema_json_schema__check_type_keyword_compat <- function(nms, types, path) {
    checks <- list(
        list(kw = SCHEMA_JSON_SCHEMA_STRING_KEYWORDS, req = "string", label = "String", msg = "\"string\""),
        list(kw = SCHEMA_JSON_SCHEMA_NUMBER_KEYWORDS, req = c("number", "integer"), label = "Numeric", msg = "\"number\" or \"integer\""),
        list(kw = SCHEMA_JSON_SCHEMA_OBJECT_KEYWORDS, req = "object", label = "Object", msg = "\"object\""),
        list(kw = SCHEMA_JSON_SCHEMA_ARRAY_KEYWORDS, req = "array", label = "Array", msg = "\"array\"")
    )
    for (chk in checks) {
        hits <- intersect(nms, chk$kw)
        if (length(hits) && !any(chk$req %in% types)) {
            schema_json_schema__error(
                path,
                sprintf("%s keyword(s) %s require `type` to include %s.", chk$label, paste0("`", hits, "`", collapse = ", "), chk$msg)
            )
        }
    }
    invisible(TRUE)
}

schema_json_schema__import_typed <- function(
    x,
    types,
    path,
    ctx,
    desc = NULL,
    ext = NULL,
    enclosing_items = NULL,
    enclosing_conjunctive = FALSE
) {
    nms <- names(x)
    schema_json_schema__check_type_keyword_compat(nms, types, path)

    null_ok <- length(types) == 2L && "null" %in% types
    if (length(types) == 1L || null_ok) {
        primary <- if (null_ok) setdiff(types, "null")[[1L]] else types[[1L]]
        if (identical(primary, "object") && null_ok) {
            return(SchemaNodeAnyCmpt(
                branches = list(
                    schema_json_schema__import_object(x, path = path, ctx = ctx, desc = NULL, ext = ext),
                    schema_json_schema__import_null()
                ),
                desc = desc
            ))
        }
        return(switch(
            primary,
            string = schema_json_schema__import_string(x, path, null_ok = null_ok, desc = desc),
            number = schema_json_schema__import_number(x, "number", path, null_ok = null_ok, desc = desc),
            integer = schema_json_schema__import_number(x, "int", path, null_ok = null_ok, desc = desc),
            boolean = schema_json_schema__import_boolean(null_ok = null_ok, desc = desc),
            null = schema_json_schema__import_null(desc = desc),
            object = schema_json_schema__import_object(x, path = path, ctx = ctx, desc = desc, ext = ext),
            array = schema_json_schema__import_array(
                x,
                path = path,
                ctx = ctx,
                null_ok = null_ok,
                desc = desc,
                ext = ext,
                enclosing_items = enclosing_items,
                enclosing_conjunctive = enclosing_conjunctive
            )
        ))
    }

    branches <- lapply(types, function(single_t) {
        sub_x <- schema_json_schema__filter_for_type(x, single_t)
        schema_json_schema__import_typed(
            x = sub_x,
            types = single_t,
            path = path,
            ctx = ctx,
            desc = NULL,
            ext = NULL,
            enclosing_items = if (identical(single_t, "array")) enclosing_items else NULL,
            enclosing_conjunctive = if (identical(single_t, "array")) enclosing_conjunctive else FALSE
        )
    })

    SchemaNodeAnyCmpt(branches = branches, desc = desc)
}

schema_json_schema__import_combinator_branches <- function(
    x,
    keyword,
    path,
    ctx,
    enclosing_type,
    enclosing_items = NULL,
    enclosing_conjunctive = FALSE
) {
    raw_branches <- schema_json_schema__extract_array(x[[keyword]], keyword, path)
    if (!length(raw_branches)) {
        schema_json_schema__error(path, sprintf("Keyword `%s` must be a non-empty array.", keyword))
    }
    branch_items <- enclosing_items
    if (identical(keyword, "allOf") && is.null(branch_items)) {
        branch_items <- schema_json_schema__allof_atomic_stub(raw_branches, ctx)
    }
    lapply(seq_along(raw_branches), function(i) {
        schema_json_schema__import_node(
            raw_branches[[i]],
            path = sprintf("%s$%s[%d]", path, keyword, i),
            ctx = ctx,
            root = FALSE,
            enclosing_type = enclosing_type,
            enclosing_items = branch_items,
            enclosing_conjunctive = enclosing_conjunctive
        )
    })
}

schema_json_schema__import_node <- function(
    x,
    path,
    ctx,
    root = FALSE,
    enclosing_type = NULL,
    enclosing_items = NULL,
    enclosing_conjunctive = FALSE
) {
    schema_json_schema__assert_schema_object(x, path)
    schema_json_schema__validate_keywords(x, path, root = root)

    desc <- schema_json_schema__extract_desc(x, path)
    ext <- if (ctx$extensions && "x-schemate" %in% names(x)) {
        schema_json_schema__validate_ext(x[["x-schemate"]], path, root = root)
    } else {
        NULL
    }

    if (!is.null(ext) && "check" %in% names(ext)) {
        return(schema_json_schema__import_with_ext_check(
            x = x,
            ext = ext,
            path = path,
            ctx = ctx,
            desc = desc
        ))
    }

    nms <- setdiff(names(x), c("$schema", "$defs", "description", "x-schemate", SCHEMA_JSON_SCHEMA_ANNOTATIONS))

    if (!length(nms)) {
        name_rule <- if (ctx$extensions && !is.null(ext) && "keys" %in% names(ext)) {
            schema_json_schema__decode_ext_keys(ext[["keys"]], path)
        } else {
            NULL
        }
        return(SchemaNodeLeaf(
            value = SchemaRuleCheck(kind = "vector", args = list(null.ok = TRUE)),
            name = name_rule,
            desc = desc
        ))
    }

    if ("$ref" %in% nms) {
        sibling_kw <- setdiff(nms, "$ref")
        if (length(sibling_kw)) {
            schema_json_schema__error(
                path,
                sprintf(
                    "`$ref` cannot be combined with sibling validation keyword(s): %s. Wrap in `allOf` instead.",
                    paste0("`", sibling_kw, "`", collapse = ", ")
                )
            )
        }
        ref <- schema_json_schema__parse_ref(x[["$ref"]], path, defs = ctx$defs)
        return(SchemaNodeRef(ref = ref, desc = desc))
    }

    types <- schema_json_schema__parse_types(x, path)

    type_specific_kw <- intersect(
        nms,
        c(
            SCHEMA_JSON_SCHEMA_STRING_KEYWORDS,
            SCHEMA_JSON_SCHEMA_NUMBER_KEYWORDS,
            SCHEMA_JSON_SCHEMA_OBJECT_KEYWORDS,
            SCHEMA_JSON_SCHEMA_ARRAY_KEYWORDS
        )
    )

    if (is.null(types) && length(type_specific_kw)) {
        if (!is.null(enclosing_type)) {
            types <- enclosing_type
        } else {
            schema_json_schema__error(
                path,
                sprintf(
                    "Type-specific keyword(s) %s require an explicit `type`.",
                    paste0("`", type_specific_kw, "`", collapse = ", ")
                )
            )
        }
    }

    # Propagate atomic array items context from outer `items` or `allOf` sibling branches
    node_items <- enclosing_items
    node_conjunctive <- enclosing_conjunctive
    if (is.null(node_items) && identical(types, "array") && "items" %in% nms) {
        node_items <- schema_json_schema__atomic_item_stub(x, ctx)
    }
    if (is.null(node_items) && "allOf" %in% nms && (is.null(types) || identical(types, "array"))) {
        raw_allof <- tryCatch(schema_json_schema__extract_array(x[["allOf"]], "allOf", path), error = function(e) NULL)
        if (!is.null(raw_allof)) {
            allof_stub <- schema_json_schema__allof_atomic_stub(raw_allof, ctx)
            if (!is.null(allof_stub)) {
                node_items <- allof_stub
                node_conjunctive <- TRUE
            }
        }
    }

    has_const <- "const" %in% nms
    has_enum <- "enum" %in% nms
    has_combinators <- any(SCHEMA_JSON_SCHEMA_COMBINATOR_KEYWORDS %in% nms)
    base_only <- !has_combinators

    components <- list()

    if (has_const || has_enum || !is.null(types)) {
        if (has_const) {
            components[[length(components) + 1L]] <- schema_json_schema__import_const(
                x,
                types,
                path,
                desc = if (base_only && !has_enum && !length(type_specific_kw)) desc else NULL
            )
        }
        if (has_enum) {
            components[[length(components) + 1L]] <- schema_json_schema__import_enum(
                x,
                types,
                path,
                desc = if (base_only && !has_const && !length(type_specific_kw)) desc else NULL
            )
        }
        if ((!has_const && !has_enum) || length(type_specific_kw)) {
            components[[length(components) + 1L]] <- schema_json_schema__import_typed(
                x,
                types = types,
                path = path,
                ctx = ctx,
                desc = if (base_only && !has_const && !has_enum) desc else NULL,
                ext = ext,
                enclosing_items = node_items,
                enclosing_conjunctive = node_conjunctive
            )
        }
    }

    child_enclosing_type <- if (!is.null(types) && length(types) == 1L) types else enclosing_type

    if ("allOf" %in% nms) {
        branches <- schema_json_schema__import_combinator_branches(
            x,
            "allOf",
            path,
            ctx,
            child_enclosing_type,
            enclosing_items = node_items,
            enclosing_conjunctive = TRUE
        )
        if (!length(components) && !any(c("anyOf", "oneOf", "not") %in% nms)) {
            return(SchemaNodeAllCmpt(branches = branches, desc = desc))
        }
        components <- c(components, branches)
    }

    if ("anyOf" %in% nms) {
        branches <- schema_json_schema__import_combinator_branches(
            x,
            "anyOf",
            path,
            ctx,
            child_enclosing_type,
            enclosing_items = node_items,
            enclosing_conjunctive = FALSE
        )
        components[[length(components) + 1L]] <- SchemaNodeAnyCmpt(branches = branches)
    }

    if ("oneOf" %in% nms) {
        branches <- schema_json_schema__import_combinator_branches(
            x,
            "oneOf",
            path,
            ctx,
            child_enclosing_type,
            enclosing_items = node_items,
            enclosing_conjunctive = FALSE
        )
        components[[length(components) + 1L]] <- SchemaNodeOneCmpt(branches = branches)
    }

    if ("not" %in% nms) {
        branch <- schema_json_schema__import_node(
            x[["not"]],
            path = paste0(path, "$not"),
            ctx = ctx,
            root = FALSE,
            enclosing_type = child_enclosing_type,
            enclosing_items = node_items,
            enclosing_conjunctive = FALSE
        )
        components[[length(components) + 1L]] <- SchemaNodeNotCmpt(branch = branch)
    }

    if (length(components) == 1L) {
        node <- components[[1L]]
        if (!is.null(desc) && is.null(node@desc)) {
            node <- S7::set_props(node, desc = desc)
        }
        if (ctx$extensions && !is.null(ext) && "keys" %in% names(ext) && S7::S7_inherits(node, SchemaNodeLeaf)) {
            node <- S7::set_props(node, name = schema_json_schema__decode_ext_keys(ext[["keys"]], path))
        }
        return(node)
    }

    SchemaNodeAllCmpt(branches = components, desc = desc)
}

#' Import a JSON Schema (Draft 2020-12) document
#'
#' `from_json_schema()` converts a parsed JSON Schema (Draft 2020-12) R list
#' into a `SchemaDoc`. It accepts both lists parsed with
#' `jsonlite::fromJSON(..., simplifyVector = FALSE)` and hand-authored R lists.
#'
#' Unsupported Draft 2020-12 keywords (such as `format`, `if`/`then`/`else`,
#' `dependentRequired`, `unevaluatedProperties`, `contains`, `propertyNames`,
#' `multipleOf`, `exclusiveMinimum`, `exclusiveMaximum`, remote `$ref`, or
#' boolean schemas at node positions) raise an error rather than being silently
#' ignored. Pure documentation annotations (`title`, `$id`, `$comment`,
#' `default`, `examples`, `deprecated`, `readOnly`, `writeOnly`) are accepted
#' and ignored during validation, while `description` maps to node `desc`.
#'
#' @param x A parsed JSON Schema R list.
#' @param representation How JSON arrays are mapped into `schemate` checks:
#'   `"r"` (default) maps homogeneous scalar arrays to R atomic vector checks
#'   (`character`, `numeric`, `integerish`, `logical`, `subset`) and complex or
#'   tuple arrays to unnamed `list` containers; `"json"` maps all JSON arrays
#'   to unnamed `list` containers.
#' @param extensions Whether to honor `x-schemate` extension metadata when
#'   present (`TRUE`, default) for lossless round-tripping, or ignore
#'   `x-schemate` and import pure Draft 2020-12 semantics only (`FALSE`).
#' @param path Optional source path stored as runtime metadata on the returned
#'   `SchemaDoc`.
#'
#' @return A `SchemaDoc`.
#'
#' @examples
#' js <- list(
#'     `$schema` = "https://json-schema.org/draft/2020-12/schema",
#'     type = "object",
#'     required = c("id"),
#'     properties = list(
#'         id = list(type = "integer", minimum = 1L),
#'         tags = list(type = "array", items = list(type = "string"))
#'     ),
#'     additionalProperties = FALSE
#' )
#'
#' doc <- from_json_schema(js)
#' schema_validate(doc, list(id = 1L, tags = c("a", "b")), mode = "test")
#'
#' @noRd
from_json_schema <- function(x, representation = c("r", "json"), extensions = TRUE, path = NULL) {
    representation <- checkmate::matchArg(representation, c("r", "json"))
    checkmate::assert_flag(extensions)
    checkmate::assert_string(path, min.chars = 1L, null.ok = TRUE)

    schema_json_schema__assert_schema_object(x, "$")
    schema_json_schema__validate_keywords(x, "$", root = TRUE)

    if ("$schema" %in% names(x)) {
        schema_json_schema__assert_draft_2020_12(x[["$schema"]], "$")
    }

    version <- NULL
    if (extensions && "x-schemate" %in% names(x)) {
        root_ext <- schema_json_schema__validate_ext(x[["x-schemate"]], "$", root = TRUE)
        if ("version" %in% names(root_ext) && !is.null(root_ext[["version"]])) {
            version <- schema_json_schema__assert_string(root_ext[["version"]], "x-schemate$version", "$")
            if (!nzchar(version)) {
                schema_json_schema__error("$", "`x-schemate$version` must be a non-empty string.")
            }
        }
    }

    defs <- stats::setNames(list(), character())
    def_names <- character()
    if ("$defs" %in% names(x)) {
        raw_defs <- x[["$defs"]]
        schema_json_schema__assert_named_map(raw_defs, "$defs", "$`$defs`")
        def_names <- schema_utils__coalesce(names(raw_defs), character())
        if (any(grepl("/", def_names, fixed = TRUE))) {
            bad <- def_names[grepl("/", def_names, fixed = TRUE)][[1L]]
            schema_json_schema__error(
                "$`$defs`",
                sprintf("`$defs` name '%s' must not contain '/' because `SchemaDoc` forbids '/' in definition names.", bad)
            )
        }
    }

    ctx <- schema_json_schema__import_ctx(
        defs = def_names,
        representation = representation,
        extensions = extensions
    )

    if (length(def_names)) {
        raw_defs <- x[["$defs"]]
        defs <- stats::setNames(
            lapply(def_names, function(nm) {
                schema_json_schema__import_node(
                    raw_defs[[nm]],
                    path = sprintf("$`$defs`[['%s']]", nm),
                    ctx = ctx,
                    root = FALSE
                )
            }),
            def_names
        )
    }

    root_node <- schema_json_schema__import_node(
        x = x,
        path = "$",
        ctx = ctx,
        root = TRUE
    )

    SchemaDoc(
        version = version,
        path = path,
        root = root_node,
        defs = defs
    )
}
# }}}


# -------------------- schema-json-schema-export.R

# export: to_json_schema {{{
schema_json_schema__export_ctx <- function(representation = "r", extensions = TRUE) {
    ctx <- new.env(parent = emptyenv())
    ctx$representation <- representation
    ctx$extensions <- extensions
    ctx
}

schema_json_schema__export_error <- function(path, message) {
    stop(sprintf("Cannot export schema to pure JSON Schema at '%s':\n- %s", path, message), call. = FALSE)
}

schema_json_schema__values_equivalent <- function(a, b) {
    if (identical(a, b)) {
        return(TRUE)
    }
    if (is.numeric(a) && !is.logical(a) && is.numeric(b) && !is.logical(b)) {
        return(
            length(a) == length(b) &&
                identical(names(a), names(b)) &&
                identical(is.na(a), is.na(b)) &&
                all(a[!is.na(a)] == b[!is.na(b)])
        )
    }
    FALSE
}

schema_json_schema__arg_lists_equivalent <- function(a, b) {
    if (length(a) != length(b)) {
        return(FALSE)
    }
    if (!length(a)) {
        return(TRUE)
    }
    nms_a <- names(a)
    nms_b <- names(b)
    if (!setequal(nms_a, nms_b)) {
        return(FALSE)
    }
    for (nm in nms_a) {
        if (!schema_json_schema__values_equivalent(a[[nm]], b[[nm]])) {
            return(FALSE)
        }
    }
    TRUE
}

schema_json_schema__same_rule_check <- function(x, y) {
    if (!identical(x@kind, y@kind)) {
        return(FALSE)
    }
    ax <- schema_json_schema__normalize_check_args(x@kind, x@args)
    ay <- schema_json_schema__normalize_check_args(y@kind, y@args)
    schema_json_schema__arg_lists_equivalent(ax, ay)
}

SCHEMA_JSON_SCHEMA_SET_NAMES_ARGS <- c("subset.of", "must.include", "disjunct.from", "permutation.of")

schema_json_schema__same_rule_names <- function(x, y) {
    if (is.null(x) || is.null(y)) {
        return(is.null(x) && is.null(y))
    }
    ax <- schema_json_schema__normalize_names_args(x@args)
    ay <- schema_json_schema__normalize_names_args(y@args)
    if (length(ax) != length(ay)) {
        return(FALSE)
    }
    if (!length(ax)) {
        return(TRUE)
    }
    nms_x <- names(ax)
    nms_y <- names(ay)
    if (!setequal(nms_x, nms_y)) {
        return(FALSE)
    }
    for (nm in nms_x) {
        vx <- ax[[nm]]
        vy <- ay[[nm]]
        if (nm %in% SCHEMA_JSON_SCHEMA_SET_NAMES_ARGS && is.character(vx) && is.character(vy)) {
            if (anyNA(vx) || anyNA(vy) || length(vx) != length(vy) || !setequal(vx, vy)) {
                return(FALSE)
            }
        } else if (!schema_json_schema__values_equivalent(vx, vy)) {
            return(FALSE)
        }
    }
    TRUE
}

schema_json_schema__encode_arg_value <- function(val, name, vector_args) {
    if (inherits(val, "POSIXct") && length(val) == 1L && !is.na(val)) {
        out <- list(
            `$schemate_type` = "POSIXct",
            epoch = sprintf("%a", as.numeric(val))
        )
        tz <- attr(val, "tzone", exact = TRUE)
        if (!is.null(tz)) {
            out$tzone <- tz
        }
        return(out)
    }
    if (inherits(val, "Date")) {
        val <- format(val, "%Y-%m-%d")
    }
    if (is.atomic(val) && !is.null(val) && length(val) > 0L) {
        has_special <- anyNA(val) || (is.numeric(val) && !is.logical(val) && any(!is.finite(val)))
        if (has_special && typeof(val) %in% c("character", "logical", "integer", "double")) {
            vals <- lapply(seq_along(val), function(i) {
                el <- val[[i]]
                if (is.double(el)) {
                    if (is.nan(el)) return("NaN")
                    if (is.na(el)) return("NA")
                    if (is.infinite(el)) return(if (el > 0) "Inf" else "-Inf")
                    return(el)
                }
                if (is.na(el)) return(NULL)
                el
            })
            return(list(`$schemate_type` = typeof(val), values = vals))
        }
    }
    if (name %in% vector_args) {
        return(schema_json_schema__as_json_array(val))
    }
    if (is.atomic(val) && !is.null(val) && length(val) != 1L) {
        return(schema_json_schema__as_json_array(val))
    }
    val
}

schema_json_schema__encode_ext_check <- function(rule) {
    out <- list(kind = rule@kind)
    args <- rule@args
    if (length(args)) {
        encoded <- stats::setNames(vector("list", length(args)), names(args))
        for (nm in names(args)) {
            encoded[[nm]] <- schema_json_schema__encode_arg_value(
                args[[nm]],
                nm,
                SCHEMA_JSON_SCHEMA_VECTOR_CHECK_ARGS
            )
        }
        out$args <- encoded
    }
    out
}

schema_json_schema__encode_ext_keys <- function(rule) {
    if (is.null(rule)) {
        return(FALSE)
    }
    args <- rule@args
    if (!length(args)) {
        return(schema_json_schema__empty_object())
    }
    encoded <- stats::setNames(vector("list", length(args)), names(args))
    for (nm in names(args)) {
        encoded[[nm]] <- schema_json_schema__encode_arg_value(
            args[[nm]],
            nm,
            SCHEMA_JSON_SCHEMA_VECTOR_NAMES_ARGS
        )
    }
    encoded
}

schema_json_schema__is_bounded_number <- function(args) {
    !is.null(args$lower) && is.finite(args$lower) && !is.null(args$upper) && is.finite(args$upper)
}

schema_json_schema__resolve_bounds <- function(exact, min_val, max_val, names_label, path, extensions) {
    mins <- c(exact, min_val)
    maxs <- c(exact, max_val)
    eff_min <- if (length(mins)) max(mins) else NULL
    eff_max <- if (length(maxs)) min(maxs) else NULL

    if (!is.null(eff_min) && !is.null(eff_max) && eff_min > eff_max) {
        if (!extensions) {
            schema_json_schema__export_error(
                path,
                sprintf(
                    "Contradictory %s bounds (effective minimum %s > maximum %s) cannot be faithfully exported when `extensions = FALSE`.",
                    names_label,
                    eff_min,
                    eff_max
                )
            )
        }
        return(list(min = NULL, max = NULL))
    }

    list(
        min = if (!is.null(eff_min)) schema_json_schema__to_safe_int(eff_min) else NULL,
        max = if (!is.null(eff_max)) schema_json_schema__to_safe_int(eff_max) else NULL
    )
}

schema_json_schema__apply_length_bounds <- function(out, args, min_kw, max_kw, path, extensions, skip_max = FALSE) {
    bounds <- schema_json_schema__resolve_bounds(
        exact = args$len,
        min_val = args$min.len,
        max_val = args$max.len,
        names_label = "`len`/`min.len`/`max.len`",
        path = path,
        extensions = extensions
    )
    if (!is.null(bounds$min)) {
        out[[min_kw]] <- bounds$min
    }
    if (!is.null(bounds$max) && !skip_max) {
        out[[max_kw]] <- bounds$max
    }
    out
}

schema_json_schema__apply_string_args <- function(out, args, path, extensions) {
    bounds <- schema_json_schema__resolve_bounds(
        exact = args$n.chars,
        min_val = args$min.chars,
        max_val = args$max.chars,
        names_label = "`n.chars`/`min.chars`/`max.chars`",
        path = path,
        extensions = extensions
    )
    if (!is.null(bounds$min)) {
        out$minLength <- bounds$min
    }
    if (!is.null(bounds$max)) {
        out$maxLength <- bounds$max
    }
    if (!is.null(args$pattern)) {
        out$pattern <- args$pattern
    }
    out
}

schema_json_schema__apply_number_args <- function(out, args, is_int) {
    if (!is.null(args$lower) && is.finite(args$lower)) {
        out$minimum <- if (is_int) schema_json_schema__to_safe_int(args$lower) else args$lower
    }
    if (!is.null(args$upper) && is.finite(args$upper)) {
        out$maximum <- if (is_int) schema_json_schema__to_safe_int(args$upper) else args$upper
    }
    out
}

schema_json_schema__first_key_set <- function(raw_name_args, fields, non_empty = FALSE) {
    for (field in fields) {
        if (field %in% names(raw_name_args)) {
            val <- raw_name_args[[field]]
            if (!non_empty || length(val)) {
                return(val)
            }
        }
    }
    NULL
}

schema_json_schema__choices_valid_json <- function(choices) {
    if (is.null(choices) || !length(choices) || !is.atomic(choices)) {
        return(FALSE)
    }
    if (!typeof(choices) %in% c("character", "integer", "double", "logical")) {
        return(FALSE)
    }
    if (anyNA(choices)) {
        return(FALSE)
    }
    if (is.numeric(choices) && !is.logical(choices) && any(!is.finite(choices))) {
        return(FALSE)
    }
    TRUE
}

schema_json_schema__choices_to_schema <- function(choices, path, extensions, kind) {
    if (!schema_json_schema__choices_valid_json(choices)) {
        if (!extensions) {
            schema_json_schema__export_error(
                path,
                sprintf(
                    "`%s` has empty, `NA`, non-finite, or unsupported `choices`, which cannot be exported as a valid JSON Schema `enum` when `extensions = FALSE`.",
                    kind
                )
            )
        }
        return(schema_json_schema__empty_object())
    }
    if (is.character(choices)) {
        return(list(type = "string", enum = schema_json_schema__as_json_array(choices)))
    }
    if (is.integer(choices)) {
        return(list(type = "integer", enum = schema_json_schema__as_json_array(choices)))
    }
    if (is.numeric(choices)) {
        return(list(type = "number", enum = schema_json_schema__as_json_array(choices)))
    }
    list(type = "boolean", enum = schema_json_schema__as_json_array(choices))
}

schema_json_schema__check_pure_args <- function(kind, norm_args, allowed_args, path, extensions) {
    if (extensions) {
        return(invisible(TRUE))
    }

    if (kind %in% SCHEMA_JSON_SCHEMA_NA_VECTOR_KINDS) {
        if (!("any.missing" %in% names(norm_args) && isFALSE(norm_args[["any.missing"]]))) {
            schema_json_schema__export_error(
                path,
                sprintf(
                    "Atomic vector check kind `%s` allows missing (`NA`) values (`any.missing = TRUE` by default); set `any.missing = FALSE` or use `extensions = TRUE`.",
                    kind
                )
            )
        }
    }

    if (kind %in% c("number", "numeric")) {
        if (!isTRUE(norm_args$finite) && !schema_json_schema__is_bounded_number(norm_args)) {
            schema_json_schema__export_error(
                path,
                sprintf(
                    "Check kind `%s` allows non-finite values (`Inf`/`-Inf`); set `finite = TRUE`, provide both finite `lower` and `upper`, or use `extensions = TRUE`.",
                    kind
                )
            )
        }
    }

    bad <- setdiff(names(norm_args), allowed_args)
    if (length(bad)) {
        schema_json_schema__export_error(
            path,
            sprintf(
                "Check kind `%s` has non-JSON-Schema argument(s) %s (forbidden when `extensions = FALSE`).",
                kind,
                paste0("`", bad, "`", collapse = ", ")
            )
        )
    }

    invisible(TRUE)
}

schema_json_schema__export_leaf_std <- function(node, path, ctx) {
    kind <- node@value@kind
    args <- schema_json_schema__normalize_check_args(kind, node@value@args)
    null_ok <- isTRUE(args$null.ok)
    extensions <- ctx$extensions
    representation <- ctx$representation

    if (!extensions && !is.null(node@name)) {
        schema_json_schema__export_error(
            path,
            sprintf("Non-container check kind `%s` cannot export `keys` in pure JSON Schema (`extensions = FALSE`).", kind)
        )
    }

    if (kind == "string") {
        schema_json_schema__check_pure_args(
            kind,
            args,
            c("min.chars", "max.chars", "n.chars", "pattern", "null.ok"),
            path,
            extensions
        )
        out <- list(type = if (null_ok) list("string", "null") else "string")
        return(schema_json_schema__apply_string_args(out, args, path, extensions))
    }

    if (kind %in% c("number", "int")) {
        allowed <- if (kind == "number") c("lower", "upper", "finite", "null.ok") else c("lower", "upper", "null.ok")
        schema_json_schema__check_pure_args(kind, args, allowed, path, extensions)
        js_type <- if (kind == "int") "integer" else "number"
        out <- list(type = if (null_ok) list(js_type, "null") else js_type)
        return(schema_json_schema__apply_number_args(out, args, is_int = identical(kind, "int")))
    }

    if (kind == "count") {
        schema_json_schema__check_pure_args(kind, args, c("positive", "null.ok"), path, extensions)
        return(list(
            type = if (null_ok) list("integer", "null") else "integer",
            minimum = if (isTRUE(args$positive)) 1L else 0L
        ))
    }

    if (kind == "flag") {
        schema_json_schema__check_pure_args(kind, args, c("null.ok"), path, extensions)
        return(list(type = if (null_ok) list("boolean", "null") else "boolean"))
    }

    if (kind == "true") {
        schema_json_schema__check_pure_args(kind, args, character(), path, extensions)
        return(list(type = "boolean", const = TRUE))
    }

    if (kind == "false") {
        schema_json_schema__check_pure_args(kind, args, character(), path, extensions)
        return(list(type = "boolean", const = FALSE))
    }

    if (kind == "null") {
        schema_json_schema__check_pure_args(kind, args, character(), path, extensions)
        return(list(type = "null"))
    }

    if (kind == "choice") {
        schema_json_schema__check_pure_args(kind, args, c("choices", "null.ok", "fmatch"), path, extensions)
        choices <- args$choices
        if (is.character(choices) && null_ok && schema_json_schema__choices_valid_json(choices)) {
            return(list(
                type = list("string", "null"),
                enum = c(schema_json_schema__as_json_array(choices), list(NULL))
            ))
        }
        base <- schema_json_schema__choices_to_schema(choices, path, extensions, "choice")
        if (null_ok) {
            return(list(anyOf = list(base, list(type = "null"))))
        }
        return(base)
    }

    if (kind == "vector" && isTRUE(null_ok) && setequal(names(args), "null.ok")) {
        return(schema_json_schema__empty_object())
    }

    if (kind %in% SCHEMA_JSON_SCHEMA_ATOMIC_VECTOR_KINDS) {
        if (kind %in% c("integer", "double") && !extensions) {
            schema_json_schema__export_error(
                path,
                sprintf(
                    "Check kind `%s` enforces strict R storage mode and cannot be faithfully exported when `extensions = FALSE`; use `%s` or `extensions = TRUE`.",
                    kind,
                    if (kind == "integer") "integerish" else "numeric"
                )
            )
        }
        if (identical(representation, "json") && !extensions) {
            schema_json_schema__export_error(
                path,
                sprintf(
                    "Atomic vector check kind `%s` cannot be exported in `representation = \"json\"` with `extensions = FALSE`.",
                    kind
                )
            )
        }

        if (kind == "subset") {
            schema_json_schema__check_pure_args(kind, args, c("choices", "empty.ok", "fmatch"), path, extensions)
            if (!is.character(args$choices) && !extensions) {
                schema_json_schema__export_error(
                    path,
                    "`subset` with non-character `choices` cannot be faithfully exported when `extensions = FALSE` (it would re-import as an unnamed list rather than an atomic vector); use `extensions = TRUE`."
                )
            }
            item_schema <- schema_json_schema__choices_to_schema(args$choices, path, extensions, "subset")
            out <- list(type = "array", items = item_schema)
            if ("empty.ok" %in% names(args) && isFALSE(args$empty.ok)) {
                out$minItems <- 1L
            }
            return(out)
        }

        allowed_vec <- c("any.missing", "len", "min.len", "max.len", "unique", "null.ok")
        if (kind == "character") {
            allowed_vec <- c(allowed_vec, "min.chars", "max.chars", "n.chars", "pattern")
        } else if (kind %in% c("numeric", "double")) {
            allowed_vec <- c(allowed_vec, "lower", "upper", "finite")
        } else if (kind %in% c("integerish", "integer")) {
            allowed_vec <- c(allowed_vec, "lower", "upper")
        }

        schema_json_schema__check_pure_args(kind, args, allowed_vec, path, extensions)

        item_type <- switch(
            kind,
            character = "string",
            numeric = "number",
            double = "number",
            integerish = "integer",
            integer = "integer",
            logical = "boolean"
        )
        items <- list(type = item_type)

        if (kind == "character") {
            items <- schema_json_schema__apply_string_args(items, args, path, extensions)
        } else if (kind %in% c("numeric", "double", "integerish", "integer")) {
            items <- schema_json_schema__apply_number_args(items, args, is_int = kind %in% c("integerish", "integer"))
        }

        out <- list(type = if (null_ok) list("array", "null") else "array")
        out <- schema_json_schema__apply_length_bounds(out, args, "minItems", "maxItems", path, extensions)
        if (isTRUE(args$unique)) {
            out$uniqueItems <- TRUE
        }
        out$items <- items
        return(out)
    }

    if (!extensions) {
        schema_json_schema__export_error(
            path,
            sprintf("Check kind `%s` is R-specific and cannot be exported when `extensions = FALSE`.", kind)
        )
    }

    if (kind == "factor") {
        items <- list(type = "string")
        if (!is.null(args$levels) && is.character(args$levels)) {
            items$enum <- schema_json_schema__as_json_array(args$levels)
        }
        base <- list(type = "array", items = items)
        base <- schema_json_schema__apply_length_bounds(base, args, "minItems", "maxItems", path, extensions)
        if (null_ok) {
            return(list(anyOf = list(base, list(type = "null"))))
        }
        return(base)
    }

    if (kind %in% c("date", "posixct")) {
        base <- list(type = "array", items = list(type = "string"))
        if (null_ok) {
            return(list(anyOf = list(base, list(type = "null"))))
        }
        return(base)
    }

    if (kind %in% c("complex", "raw", "matrix", "array", "atomic", "atomic_vector", "vector")) {
        return(list(type = if (null_ok) list("array", "null") else "array"))
    }

    if (kind %in% c("r6", "environment")) {
        return(list(type = if (null_ok) list("object", "null") else "object"))
    }

    schema_json_schema__empty_object()
}

schema_json_schema__export_leaf <- function(node, path, ctx) {
    std <- schema_json_schema__export_leaf_std(node, path, ctx)

    if (ctx$extensions) {
        probe_ctx <- schema_json_schema__import_ctx(
            defs = character(),
            representation = ctx$representation,
            extensions = FALSE
        )
        re <- tryCatch(
            schema_json_schema__import_node(x = std, path = "$", ctx = probe_ctx, root = FALSE),
            error = function(e) NULL
        )

        ext <- list()
        same_check <- !is.null(re) &&
            S7::S7_inherits(re, SchemaNodeLeaf) &&
            schema_json_schema__same_rule_check(re@value, node@value)
        same_keys <- !is.null(re) &&
            S7::S7_inherits(re, SchemaNodeLeaf) &&
            schema_json_schema__same_rule_names(re@name, node@name)

        if (!same_check) {
            ext$check <- schema_json_schema__encode_ext_check(node@value)
        }
        if (!same_keys) {
            ext$keys <- schema_json_schema__encode_ext_keys(node@name)
        }
        if (length(ext)) {
            std[["x-schemate"]] <- ext
        }
    }

    schema_utils__as_list_add_desc(std, node)
}

schema_json_schema__export_container <- function(node, path, ctx) {
    kind <- node@value@kind
    args <- schema_json_schema__normalize_check_args(kind, node@value@args)
    null_ok <- isTRUE(args$null.ok)
    extensions <- ctx$extensions
    representation <- ctx$representation

    if (!identical(kind, "list") && !extensions) {
        schema_json_schema__export_error(
            path,
            sprintf("Container check kind `%s` is R-specific and cannot be exported when `extensions = FALSE`.", kind)
        )
    }

    name_args <- if (is.null(node@name)) list() else schema_json_schema__normalize_names_args(node@name@args)
    raw_name_args <- if (is.null(node@name)) list() else node@name@args
    name_type <- schema_spec__name_type(node@name)

    has_children <- length(node@exact) || length(node@patterns) || length(node@positions) || !is.null(node@rest)
    is_unnamed <- identical(name_type, "unnamed")
    is_bare_list <- identical(kind, "list") && is.null(node@name) && !has_children

    # 1. Bare `list` (no keys, no children)
    if (is_bare_list) {
        if (!extensions) {
            schema_json_schema__export_error(
                path,
                "Bare `list` without `keys` or child constraints cannot be faithfully exported when `extensions = FALSE` (partially named R lists differ from `type: [\"object\", \"array\"]`)."
            )
        }
        std <- list(type = if (null_ok) list("object", "array", "null") else list("object", "array"))
        std <- schema_json_schema__apply_length_bounds(std, args, "minProperties", "maxProperties", path, extensions)
        std <- schema_json_schema__apply_length_bounds(std, args, "minItems", "maxItems", path, extensions)
        std[["x-schemate"]] <- list(
            check = schema_json_schema__encode_ext_check(node@value),
            keys = FALSE
        )
        return(schema_utils__as_list_add_desc(std, node))
    }

    # 2. Unnamed array container
    if (is_unnamed) {
        schema_json_schema__check_pure_args(kind, args, c("len", "min.len", "max.len", "null.ok"), path, extensions)
        bad_key_args <- setdiff(names(raw_name_args), "type")
        if (!extensions && length(bad_key_args)) {
            schema_json_schema__export_error(
                path,
                sprintf(
                    "Unnamed array container cannot export `keys` argument(s) %s when `extensions = FALSE`.",
                    paste0("`", bad_key_args, "`", collapse = ", ")
                )
            )
        }

        core <- list(type = "array")
        n_pos <- length(node@positions)
        use_items_false <- n_pos > 0L &&
            is.null(node@rest) &&
            is.null(args$len) &&
            !is.null(args$max.len) &&
            (is.null(args$min.len) || args$min.len <= args$max.len) &&
            schema_json_schema__is_whole_number(args$max.len) &&
            round(args$max.len) == n_pos

        core <- schema_json_schema__apply_length_bounds(
            core,
            args,
            "minItems",
            "maxItems",
            path,
            extensions,
            skip_max = use_items_false
        )
        if (n_pos > 0L) {
            core$prefixItems <- lapply(seq_len(n_pos), function(i) {
                schema_json_schema__export_node(
                    node@positions[[i]],
                    path = sprintf("%s$positions[%d]", path, i),
                    ctx = ctx
                )
            })
        }
        if (use_items_false) {
            core$items <- FALSE
        } else if (!is.null(node@rest)) {
            core$items <- schema_json_schema__export_node(
                node@rest,
                path = paste0(path, "$rest"),
                ctx = ctx
            )
        }

        would_become_atomic <- FALSE
        if (identical(representation, "r") && !n_pos && !is.null(core$items) && is.list(core$items)) {
            probe_ctx <- schema_json_schema__import_ctx(
                defs = character(),
                representation = "r",
                extensions = extensions
            )
            probe_res <- tryCatch(
                schema_json_schema__try_atomic_array(
                    x = list(type = "array", items = core$items),
                    path = "$",
                    ctx = probe_ctx,
                    bounds = list(min = NULL, max = NULL, unique = FALSE)
                ),
                error = function(e) NULL
            )
            would_become_atomic <- !is.null(probe_res)
        }

        if (!extensions && would_become_atomic) {
            schema_json_schema__export_error(
                path,
                "Unnamed `list` with homogeneous scalar `rest` cannot be exported in `representation = \"r\"` with `extensions = FALSE` because it would re-import as an atomic vector; use `representation = \"json\"` or `extensions = TRUE`."
            )
        }

        std <- if (null_ok) {
            list(anyOf = list(core, list(type = "null")))
        } else {
            core
        }

        if (extensions) {
            expected_val_args <- list()
            if (!is.null(core$minItems)) expected_val_args$min.len <- core$minItems
            if (use_items_false) {
                expected_val_args$max.len <- n_pos
            } else if (!is.null(core$maxItems)) {
                expected_val_args$max.len <- core$maxItems
            }
            expected_val <- SchemaRuleCheck(kind = "list", args = expected_val_args)
            expected_name <- SchemaRuleNames(args = list(type = "unnamed"))

            ext <- list()
            if (null_ok || would_become_atomic || !schema_json_schema__same_rule_check(expected_val, node@value)) {
                ext$check <- schema_json_schema__encode_ext_check(node@value)
            }
            if (!schema_json_schema__same_rule_names(expected_name, node@name)) {
                ext$keys <- schema_json_schema__encode_ext_keys(node@name)
            }
            if (length(ext)) {
                std[["x-schemate"]] <- ext
            }
        }

        return(schema_utils__as_list_add_desc(std, node))
    }

    # 3. Named object container (list / data_frame / data_table / tibble)
    if (identical(kind, "list")) {
        schema_json_schema__check_pure_args(kind, args, c("len", "min.len", "max.len", "null.ok"), path, extensions)
    }

    prop_list <- list()
    groups_ext <- list()
    for (binding in node@exact) {
        keys <- binding@keys
        if (length(keys) > 1L) {
            groups_ext[[length(groups_ext) + 1L]] <- schema_json_schema__as_json_array(keys)
        }
        for (k in keys) {
            prop_list[[k]] <- schema_json_schema__export_node(
                binding@target,
                path = paste0(path, "$", k),
                ctx = ctx
            )
        }
    }
    declared_fields <- schema_utils__coalesce(names(prop_list), character())

    pat_names <- if (length(node@patterns)) {
        vapply(node@patterns, function(binding) binding@pattern, character(1L))
    } else {
        character()
    }
    overlap <- schema_json_schema__find_pattern_overlap(declared_fields, pat_names)
    if (!extensions && !is.null(overlap)) {
        schema_json_schema__export_error(
            path,
            sprintf(
                "Declared field '%s' matches pattern '%s'. In pure Draft 2020-12 both `properties` and `patternProperties` would apply, changing `schemate` semantics; make patterns disjoint or use `extensions = TRUE`.",
                overlap$property,
                overlap$pattern
            )
        )
    }

    if (!extensions && is.null(node@name)) {
        schema_json_schema__export_error(
            path,
            "Keyed container with `keys = NULL` cannot be faithfully exported when `extensions = FALSE` (re-importing `type: \"object\"` adds `keys$type = \"named\"`, which rejects unnamed `list()`); set `keys = list(type = \"named\")` or use `extensions = TRUE`."
        )
    }

    if (!extensions && null_ok && !is.null(node@name)) {
        schema_json_schema__export_error(
            path,
            "Named container with `null.ok = TRUE` and non-NULL `keys` cannot be faithfully exported when `extensions = FALSE` (`check_names()` rejects `NULL`, whereas `anyOf: [object, null]` accepts `NULL`); use `any(object, null)` or `extensions = TRUE`."
        )
    }

    if (!extensions && !is.null(node@name)) {
        bad_key_args <- setdiff(names(name_args), c("type", "must.include", "subset.of"))
        if (length(bad_key_args)) {
            schema_json_schema__export_error(
                path,
                sprintf(
                    "Non-JSON-Schema `keys` argument(s) %s cannot be exported when `extensions = FALSE`.",
                    paste0("`", bad_key_args, "`", collapse = ", ")
                )
            )
        }
        if (!is.null(name_type) && !identical(name_type, "named")) {
            schema_json_schema__export_error(
                path,
                sprintf("`keys$type = '%s'` cannot be exported when `extensions = FALSE`.", name_type)
            )
        }
        if ("subset.of" %in% names(raw_name_args)) {
            if (length(node@patterns) || !is.null(node@rest)) {
                schema_json_schema__export_error(
                    path,
                    "`keys$subset.of` combined with `patterns` or `rest` cannot be exported when `extensions = FALSE`."
                )
            }
            if (!setequal(raw_name_args$subset.of, declared_fields)) {
                schema_json_schema__export_error(
                    path,
                    "`keys$subset.of` does not match declared properties and cannot be exported as `additionalProperties: false` when `extensions = FALSE`."
                )
            }
        }
    }

    core <- list(type = "object")
    if (identical(kind, "list")) {
        core <- schema_json_schema__apply_length_bounds(core, args, "minProperties", "maxProperties", path, extensions)
    }

    req <- schema_json_schema__first_key_set(
        raw_name_args,
        c("must.include", "identical.to", "permutation.of"),
        non_empty = TRUE
    )
    if (!is.null(req)) {
        core$required <- schema_json_schema__as_json_array(req)
    }

    if (length(prop_list)) {
        core$properties <- prop_list
    }

    if (length(node@patterns)) {
        core$patternProperties <- stats::setNames(
            lapply(node@patterns, function(binding) {
                schema_json_schema__export_node(
                    binding@target,
                    path = paste0(path, "$patterns$", binding@pattern),
                    ctx = ctx
                )
            }),
            pat_names
        )
    }

    add_props_false <- FALSE
    if (!is.null(node@rest)) {
        core$additionalProperties <- schema_json_schema__export_node(
            node@rest,
            path = paste0(path, "$rest"),
            ctx = ctx
        )
    } else if (!length(node@patterns)) {
        exact_set <- schema_json_schema__first_key_set(
            raw_name_args,
            c("subset.of", "identical.to", "permutation.of"),
            non_empty = FALSE
        )
        if (!is.null(exact_set) && setequal(exact_set, declared_fields)) {
            core$additionalProperties <- FALSE
            add_props_false <- TRUE
        }
    }

    std <- if (null_ok) {
        list(anyOf = list(core, list(type = "null")))
    } else {
        core
    }

    if (extensions) {
        expected_val_args <- list()
        if (!is.null(core$minProperties)) expected_val_args$min.len <- core$minProperties
        if (!is.null(core$maxProperties)) expected_val_args$max.len <- core$maxProperties
        expected_val <- SchemaRuleCheck(kind = "list", args = expected_val_args)

        expected_keys_args <- list(type = "named")
        if (!is.null(req)) {
            expected_keys_args$must.include <- req
        }
        if (add_props_false) {
            expected_keys_args$subset.of <- declared_fields
        }
        expected_name <- SchemaRuleNames(args = expected_keys_args)

        ext <- list()
        if (null_ok || !schema_json_schema__same_rule_check(expected_val, node@value)) {
            ext$check <- schema_json_schema__encode_ext_check(node@value)
        }
        if (!schema_json_schema__same_rule_names(expected_name, node@name)) {
            ext$keys <- schema_json_schema__encode_ext_keys(node@name)
        }
        if (length(groups_ext)) {
            ext$groups <- groups_ext
        }
        if (!is.null(overlap)) {
            ext$pattern_overlap <- TRUE
        }
        if (length(ext)) {
            std[["x-schemate"]] <- ext
        }
    }

    schema_utils__as_list_add_desc(std, node)
}

schema_json_schema__export_nary <- function(node, keyword, path_seg, path, ctx) {
    branches <- lapply(seq_along(node@branches), function(i) {
        schema_json_schema__export_node(
            node@branches[[i]],
            path = sprintf("%s$%s[%d]", path, path_seg, i),
            ctx = ctx
        )
    })
    out <- stats::setNames(list(branches), keyword)
    schema_utils__as_list_add_desc(out, node)
}

schema_json_schema__export_node <- S7::new_generic(
    "schema_json_schema__export_node",
    "node",
    function(node, path, ctx) S7::S7_dispatch()
)

S7::method(schema_json_schema__export_node, SchemaNodeLeaf) <- function(node, path, ctx) {
    schema_json_schema__export_leaf(node, path, ctx)
}

S7::method(schema_json_schema__export_node, SchemaNodeContainer) <- function(node, path, ctx) {
    schema_json_schema__export_container(node, path, ctx)
}

S7::method(schema_json_schema__export_node, SchemaNodeRef) <- function(node, path, ctx) {
    def_name <- schema_flat__ref_name(node@ref)
    ref_uri <- paste0("#/$defs/", schema_json_schema__escape_pointer_token(def_name))
    schema_utils__as_list_add_desc(list(`$ref` = ref_uri), node)
}

S7::method(schema_json_schema__export_node, SchemaNodeAllCmpt) <- function(node, path, ctx) {
    schema_json_schema__export_nary(node, "allOf", "all", path, ctx)
}

S7::method(schema_json_schema__export_node, SchemaNodeAllFlat) <- function(node, path, ctx) {
    schema_json_schema__export_nary(node, "allOf", "all", path, ctx)
}

S7::method(schema_json_schema__export_node, SchemaNodeAnyCmpt) <- function(node, path, ctx) {
    schema_json_schema__export_nary(node, "anyOf", "any", path, ctx)
}

S7::method(schema_json_schema__export_node, SchemaNodeAnyFlat) <- function(node, path, ctx) {
    schema_json_schema__export_nary(node, "anyOf", "any", path, ctx)
}

S7::method(schema_json_schema__export_node, SchemaNodeOneCmpt) <- function(node, path, ctx) {
    schema_json_schema__export_nary(node, "oneOf", "one", path, ctx)
}

S7::method(schema_json_schema__export_node, SchemaNodeOneFlat) <- function(node, path, ctx) {
    schema_json_schema__export_nary(node, "oneOf", "one", path, ctx)
}

S7::method(schema_json_schema__export_node, SchemaNodeNot) <- function(node, path, ctx) {
    branch <- schema_json_schema__export_node(node@branch, path = paste0(path, "$not"), ctx = ctx)
    schema_utils__as_list_add_desc(list(not = branch), node)
}

S7::method(schema_json_schema__export_node, S7::class_any) <- function(node, path, ctx) {
    schema_json_schema__export_error(path, "Unsupported schema node class.")
}

schema_json_schema__export_root <- S7::new_generic(
    "schema_json_schema__export_root",
    "x",
    function(x) S7::S7_dispatch()
)

S7::method(schema_json_schema__export_root, SchemaDoc) <- function(x) {
    list(version = x@version, defs = x@defs, root = x@root)
}

S7::method(schema_json_schema__export_root, SchemaFlat) <- function(x) {
    list(version = x@version, defs = list(), root = x@root)
}

S7::method(schema_json_schema__export_root, SchemaNode) <- function(x) {
    list(version = NULL, defs = list(), root = x)
}

S7::method(schema_json_schema__export_root, S7::class_any) <- function(x) {
    stop("`x` must be a `SchemaDoc`, `SchemaFlat`, or `SchemaNode`.", call. = FALSE)
}

#' Export a schemate schema to JSON Schema (Draft 2020-12)
#'
#' `to_json_schema()` converts a `SchemaDoc`, `SchemaFlat`, or `SchemaNode` into
#' a JSON Schema (Draft 2020-12) R list ready for serialization with
#' `jsonlite::toJSON(..., auto_unbox = TRUE, null = "null")` or
#' [schema_write()].
#'
#' All JSON-array fields (`required`, `enum`, multi-type `type`, `allOf`,
#' `anyOf`, `oneOf`, `prefixItems`, and `x-schemate` arrays) are returned as
#' unnamed lists so that `jsonlite::toJSON(..., auto_unbox = TRUE)` never
#' unboxes single-element arrays.
#'
#' When `extensions = TRUE` (default), `x-schemate` extension metadata is
#' emitted only on nodes where pure Draft 2020-12 alone cannot losslessly
#' round-trip the `schemate` schema (zero-noise policy). When
#' `extensions = FALSE`, no `x-schemate` keys are emitted and any R-specific
#' check kind or non-JSON-Schema validation argument raises an error.
#'
#' @param x A `SchemaDoc`, `SchemaFlat`, or `SchemaNode`.
#' @param representation How R atomic vector checks are exported: `"r"`
#'   (default) exports them as standard JSON Schema arrays (`type: "array"`
#'   with scalar `items`); `"json"` treats arrays as unnamed lists and either
#'   attaches `x-schemate` (`extensions = TRUE`) or errors
#'   (`extensions = FALSE`) on atomic vector checks.
#' @param extensions Whether to emit on-demand `x-schemate` metadata for
#'   lossless round-tripping (`TRUE`, default), or require strict pure
#'   Draft 2020-12 output (`FALSE`).
#' @param id Optional `$id` URI string for the root JSON Schema document.
#' @param title Optional `title` string for the root JSON Schema document.
#' @param schema Optional `$schema` URI string. Defaults to
#'   `"https://json-schema.org/draft/2020-12/schema"`; pass `NULL` to omit
#'   `$schema`.
#'
#' @return A named R list representing a Draft 2020-12 JSON Schema document.
#'
#' @examples
#' doc <- schema_doc(list(
#'     check = list(kind = "list"),
#'     keys = list(type = "named", must.include = "id", subset.of = c("id", "tags")),
#'     fields = list(
#'         id = list(check = list(kind = "int", lower = 1L)),
#'         tags = list(check = list(kind = "character", any.missing = FALSE))
#'     )
#' ))
#'
#' to_json_schema(doc)
#'
#' @noRd
to_json_schema <- function(
    x,
    representation = c("r", "json"),
    extensions = TRUE,
    id = NULL,
    title = NULL,
    schema = "https://json-schema.org/draft/2020-12/schema"
) {
    representation <- checkmate::matchArg(representation, c("r", "json"))
    checkmate::assert_flag(extensions)
    checkmate::assert_string(id, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_string(title, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_string(schema, min.chars = 1L, null.ok = TRUE)

    parts <- schema_json_schema__export_root(x)
    version <- parts$version
    defs <- parts$defs
    root <- parts$root

    ctx <- schema_json_schema__export_ctx(
        representation = representation,
        extensions = extensions
    )

    root_body <- schema_json_schema__export_node(node = root, path = "$", ctx = ctx)

    root_desc <- NULL
    if ("description" %in% names(root_body)) {
        root_desc <- root_body[["description"]]
        root_body[["description"]] <- NULL
    }

    root_ext <- NULL
    if ("x-schemate" %in% names(root_body)) {
        root_ext <- root_body[["x-schemate"]]
        root_body[["x-schemate"]] <- NULL
    }

    if (extensions && !is.null(version)) {
        if (is.null(root_ext)) {
            root_ext <- list(version = version)
        } else {
            root_ext <- c(list(version = version), root_ext)
        }
    }

    out <- list()
    if (!is.null(schema)) {
        out[["$schema"]] <- schema
    }
    if (!is.null(id)) {
        out[["$id"]] <- id
    }
    if (!is.null(title)) {
        out[["title"]] <- title
    }
    if (!is.null(root_desc)) {
        out[["description"]] <- root_desc
    }
    if (length(defs)) {
        out[["$defs"]] <- stats::setNames(
            lapply(names(defs), function(nm) {
                schema_json_schema__export_node(
                    node = defs[[nm]],
                    path = sprintf("$`$defs`[['%s']]", nm),
                    ctx = ctx
                )
            }),
            names(defs)
        )
    }

    out <- c(out, root_body)
    if (!is.null(root_ext) && length(root_ext)) {
        out[["x-schemate"]] <- root_ext
    }

    if (!length(out)) {
        return(schema_json_schema__empty_object())
    }

    out
}
# }}}


# -------------------- schema-json.R
schema_json__read_json <- function(txt, simplifyVector = TRUE) {
    schema_utils__require_namespace("jsonlite", "read schema JSON")
    jsonlite::fromJSON(
        txt,
        simplifyVector = simplifyVector,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
}

schema_json__source_kind <- function(txt) {
    if (inherits(txt, "connection")) {
        return("connection")
    }
    if (checkmate::test_string(txt) && !jsonlite::validate(txt)) {
        if (grepl("^https?://", txt, useBytes = TRUE)) {
            return("url")
        }
        if (file.exists(txt)) {
            return("file")
        }
    }
    "text"
}

schema_json__read_source <- function(txt, kind = schema_json__source_kind(txt)) {
    if (identical(kind, "connection")) {
        return(paste(readLines(txt, warn = FALSE), collapse = "\n"))
    }
    if (identical(kind, "url")) {
        con <- url(txt, open = "r", encoding = "UTF-8")
        on.exit(close(con), add = TRUE)
        return(paste(readLines(con, warn = FALSE), collapse = "\n"))
    }
    if (identical(kind, "file")) {
        con <- file(txt, open = "r", encoding = "UTF-8")
        on.exit(close(con), add = TRUE)
        return(paste(readLines(con, warn = FALSE), collapse = "\n"))
    }
    txt
}

#' Read and write schema JSON
#'
#' `schema_read()` reads schemate DSL JSON or JSON Schema (Draft 2020-12) into
#' a `SchemaDoc`. `schema_write()` serializes schema objects to schemate DSL
#' JSON or JSON Schema (Draft 2020-12). Both functions require the suggested
#' package `jsonlite`.
#'
#' @param txt JSON text, local file path, or URL accepted by
#'   `jsonlite::fromJSON()`.
#' @param x A schema object. For `format = "schemate"`, any object accepted by
#'   `as.list()`, usually a `SchemaDoc`. For `format = "json_schema"`, a
#'   `SchemaDoc`, `SchemaFlat`, or `SchemaNode`.
#' @param path Output file path.
#' @param overwrite Whether an existing output file may be overwritten.
#' @param pretty Whether JSON output should be pretty-printed.
#' @param auto_unbox Passed to `jsonlite::write_json()`.
#' @param format Schema JSON format. For `schema_read()`, `"auto"` (default)
#'   detects whether the input is `"json_schema"` or `"schemate"` from its
#'   top-level keywords, erroring if both keyword sets are mixed. For
#'   `schema_write()`, defaults to `"schemate"`; set `"json_schema"` to export
#'   Draft 2020-12 JSON Schema via [to_json_schema()].
#' @param ... Additional arguments passed to [from_json_schema()] (when reading
#'   JSON Schema) or [to_json_schema()] (when writing JSON Schema).
#'
#' @return `schema_read()` returns a `SchemaDoc`. `schema_write()` invisibly
#'   returns `path`.
#'
#' @examplesIf requireNamespace("jsonlite", quietly = TRUE)
#' schema <- schema_infer(list(id = 1L))
#' schema
#'
#' path <- tempfile(fileext = ".json")
#' schema_write(schema, path)
#' schema_read(path)
#'
#' js_path <- tempfile(fileext = ".json")
#' schema_write(schema, js_path, format = "json_schema")
#' schema_read(js_path)
#'
#' @noRd
schema_write <- function(
    x,
    path,
    overwrite = FALSE,
    pretty = TRUE,
    auto_unbox = TRUE,
    format = c("schemate", "json_schema"),
    ...
) {
    schema_utils__require_namespace("jsonlite", "write schema JSON")
    checkmate::assert_string(path, min.chars = 1L)
    checkmate::assert_flag(overwrite)
    format <- checkmate::matchArg(format, c("schemate", "json_schema"))
    if (!overwrite && file.exists(path)) {
        stop(sprintf("File already exists: %s", path), call. = FALSE)
    }

    payload <- if (identical(format, "json_schema")) {
        to_json_schema(x, ...)
    } else {
        if (length(list(...)) > 0L) {
            stop("Extra arguments in `...` are only supported when `format = 'json_schema'`.", call. = FALSE)
        }
        as.list(x)
    }

    jsonlite::write_json(
        payload,
        path,
        pretty = pretty,
        auto_unbox = auto_unbox,
        null = "null",
        na = "null"
    )

    invisible(path)
}

#' @noRd
schema_read <- function(txt, format = c("auto", "schemate", "json_schema"), ...) {
    schema_utils__require_namespace("jsonlite", "read schema JSON")
    format <- checkmate::matchArg(format, c("auto", "schemate", "json_schema"))
    dots <- list(...)

    src_kind <- schema_json__source_kind(txt)
    path <- if (src_kind %in% c("url", "file")) txt else NULL

    raw <- NULL
    source_txt <- txt
    if (identical(format, "auto")) {
        source_txt <- schema_json__read_source(txt, kind = src_kind)
        raw <- schema_json__read_json(source_txt, simplifyVector = FALSE)
        format <- schema_json_schema__detect_format(raw)
    }

    if (identical(format, "schemate")) {
        if (length(dots) > 0L) {
            stop(
                "Extra arguments in `...` are only supported when reading JSON Schema (`format = 'json_schema'`).",
                call. = FALSE
            )
        }
        json <- schema_json__read_json(source_txt, simplifyVector = TRUE)
        return(schema_doc(json, path))
    }

    if (is.null(raw)) {
        raw <- schema_json__read_json(source_txt, simplifyVector = FALSE)
    }

    if (!is.list(raw) || is.null(names(raw))) {
        stop("JSON Schema document root must be a JSON object.", call. = FALSE)
    }

    if (!"path" %in% names(dots)) {
        dots$path <- path
    }
    do.call(from_json_schema, c(list(x = raw), dots))
}

# -------------------- schema-query.R

schema_query__is_node <- function(x) {
    S7::S7_inherits(x, SchemaNode)
}

schema_query__collect_node <- S7::new_generic(
    "schema_query__collect_node",
    "node",
    function(node, path, emit) S7::S7_dispatch()
)

schema_query__collect_terminal <- function(node, path, emit) {
    emit(path, node)
}

S7::method(schema_query__collect_node, SchemaNodeLeaf) <- schema_query__collect_terminal
S7::method(schema_query__collect_node, SchemaNodeRef) <- schema_query__collect_terminal

schema_query__collect_container <- function(node, path, emit) {
    emit(path, node)

    for (binding in node@exact) {
        for (key in binding@keys) {
            schema_query__collect_node(
                binding@target,
                schema_edit__path_append_field(path, key),
                emit
            )
        }
    }

    for (binding in node@patterns) {
        pattern_path <- schema_edit__path_append(path, "patterns", binding@pattern)
        schema_query__collect_node(binding@target, pattern_path, emit)
    }

    for (i in seq_along(node@positions)) {
        schema_query__collect_node(
            node@positions[[i]],
            schema_edit__path_append_index(path, "positions", i),
            emit
        )
    }

    if (!is.null(node@rest)) {
        schema_query__collect_node(node@rest, schema_edit__path_append(path, "rest"), emit)
    }

    invisible(NULL)
}

S7::method(schema_query__collect_node, SchemaNodeContainerCmpt) <- schema_query__collect_container
S7::method(schema_query__collect_node, SchemaNodeContainerFlat) <- schema_query__collect_container

schema_query__collect_nary <- function(node, path, emit) {
    emit(path, node)

    operator <- schema_query__nary_operator(node)
    for (i in seq_along(node@branches)) {
        schema_query__collect_node(
            node@branches[[i]],
            schema_edit__path_append_index(path, operator, i),
            emit
        )
    }

    invisible(NULL)
}

S7::method(schema_query__collect_node, SchemaNodeNaryCmpt) <- schema_query__collect_nary
S7::method(schema_query__collect_node, SchemaNodeNaryFlat) <- schema_query__collect_nary

schema_query__collect_not <- function(node, path, emit) {
    emit(path, node)
    schema_query__collect_node(node@branch, schema_edit__path_append(path, "not"), emit)
    invisible(NULL)
}

S7::method(schema_query__collect_node, SchemaNodeNotCmpt) <- schema_query__collect_not
S7::method(schema_query__collect_node, SchemaNodeNotFlat) <- schema_query__collect_not

schema_query__nary_operator <- function(node) {
    if (S7::S7_inherits(node, SchemaNodeAllCmpt) || S7::S7_inherits(node, SchemaNodeAllFlat)) {
        "all"
    } else if (S7::S7_inherits(node, SchemaNodeAnyCmpt) || S7::S7_inherits(node, SchemaNodeAnyFlat)) {
        "any"
    } else if (S7::S7_inherits(node, SchemaNodeOneCmpt) || S7::S7_inherits(node, SchemaNodeOneFlat)) {
        "one"
    } else {
        stop("Unsupported n-ary schema node type.", call. = FALSE)
    }
}

schema_query__walk_doc <- function(doc, defs, emit) {
    schema_query__collect_node(doc@root, "$", emit)
    if (defs && length(doc@defs)) {
        for (name in names(doc@defs)) {
            schema_query__collect_node(
                doc@defs[[name]],
                schema_edit__path_append("$", "defs", name),
                emit
            )
        }
    }

    invisible(NULL)
}

schema_query__walk <- function(x, defs = TRUE, emit) {
    checkmate::assert_flag(defs)

    if (S7::S7_inherits(x, SchemaDoc)) {
        return(schema_query__walk_doc(x, defs = defs, emit = emit))
    }

    if (S7::S7_inherits(x, SchemaFlat)) {
        schema_query__collect_node(x@root, "$", emit)
        return(invisible(NULL))
    }

    if (schema_query__is_node(x)) {
        schema_query__collect_node(x, "$", emit)
        return(invisible(NULL))
    }

    schema_query__walk_doc(schema_doc(x), defs = defs, emit = emit)
}

schema_query__assert_predicate_result <- function(result, path) {
    if (!is.logical(result) || length(result) != 1L || is.na(result)) {
        stop(sprintf("`where` must return a single TRUE or FALSE at path `%s`.", path), call. = FALSE)
    }
    result
}

schema_query__call_where <- function(where, path, node) {
    result <- tryCatch(
        where(path, node),
        error = function(e) {
            stop(
                sprintf("Failed to evaluate `where` at path `%s`.\n%s", path, conditionMessage(e)),
                call. = FALSE
            )
        }
    )
    schema_query__assert_predicate_result(result, path)
}

schema_query__call_fn <- function(fn, path, node) {
    tryCatch(
        fn(path, node),
        error = function(e) {
            stop(
                sprintf("Failed to modify schema node at path `%s`.\n%s", path, conditionMessage(e)),
                call. = FALSE
            )
        }
    )
}

schema_query__rewrite_state <- function() {
    new.env(parent = emptyenv())
}

schema_query__rewrite_result <- function(node, changed = FALSE) {
    list(node = node, changed = changed)
}

schema_query__rewrite_results_same_target <- function(results) {
    if (!length(results)) {
        return(TRUE)
    }

    first <- results[[1L]]$node
    all(vapply(
        results,
        function(result) schema_compact__same(first, result$node),
        logical(1L)
    ))
}

schema_query__rewrite_exact_binding <- function(binding, key_results, exact_constructor) {
    all_changed <- all(vapply(key_results, function(result) result$changed, logical(1L)))
    if (
        length(binding@keys) > 1L &&
            all_changed &&
            schema_query__rewrite_results_same_target(key_results)
    ) {
        return(list(exact_constructor(keys = binding@keys, target = key_results[[1L]]$node)))
    }

    out <- vector("list", length(binding@keys))
    for (i in seq_along(binding@keys)) {
        out[[i]] <- exact_constructor(
            keys = binding@keys[[i]],
            target = key_results[[i]]$node
        )
    }
    out
}

schema_query__compile_flat_replacement <- function(node, path, context) {
    if (schema_flat__node_is_flat(node)) {
        return(node)
    }

    tryCatch(
        schema_flat__compile(SchemaDoc(root = node, defs = list()))@root,
        error = function(e) {
            schema_edit__abort_with_context(context, e)
        }
    )
}

schema_query__dynamic_replacer <- function(fn) {
    function(path, node, defs, flat) {
        value <- schema_query__call_fn(fn, path, node)
        context <- sprintf("Invalid replacement at path `%s`.", path)
        replacement <- schema_edit__as_node(
            value,
            defs = defs,
            path = path,
            context = context
        )

        if (flat) {
            return(schema_query__compile_flat_replacement(replacement, path = path, context = context))
        }

        replacement
    }
}

schema_query__constant_replacer <- function(value) {
    state <- new.env(parent = emptyenv())
    state$value <- value
    state$has_node <- FALSE
    state$node <- NULL
    state$has_flat_node <- FALSE
    state$flat_node <- NULL

    function(path, node, defs, flat) {
        context <- sprintf("Invalid replacement at path `%s`.", path)
        if (!state$has_node) {
            state$node <- schema_edit__as_node(
                state$value,
                defs = defs,
                path = path,
                context = context
            )
            state$has_node <- TRUE
        }

        if (!flat) {
            return(state$node)
        }

        if (!state$has_flat_node) {
            state$flat_node <- schema_query__compile_flat_replacement(
                state$node,
                path = path,
                context = context
            )
            state$has_flat_node <- TRUE
        }

        state$flat_node
    }
}

schema_query__replace_current <- function(node, path, replacer, defs, flat) {
    replacer(path = path, node = node, defs = defs, flat = flat)
}

schema_query__rewrite_apply <- function(x, where, replacer, defs, missing) {
    result <- schema_query__rewrite_input(x, where, replacer, defs = defs)
    if (!result$count && identical(missing, "error")) {
        stop("`where` did not match any schema paths.", call. = FALSE)
    }

    result$value
}

schema_query__check_match <- function(where, path, node, state, ancestor) {
    matched <- schema_query__call_where(where, path, node)
    if (matched && !is.null(ancestor)) {
        stop(
            sprintf(
                "`where` matched both ancestor path `%s` and descendant path `%s`; please narrow the selector.",
                ancestor,
                path
            ),
            call. = FALSE
        )
    }
    if (matched) {
        state$count <- state$count + 1L
    }
    matched
}

schema_query__rewrite_node <- S7::new_generic(
    "schema_query__rewrite_node",
    "node",
    function(node, path, where, replacer, defs, state, ancestor = NULL, flat = FALSE) S7::S7_dispatch()
)

schema_query__rewrite_terminal <- function(
    node,
    path,
    where,
    replacer,
    defs,
    state,
    ancestor = NULL,
    flat = FALSE
) {
    matched <- schema_query__check_match(where, path, node, state, ancestor)
    if (matched) {
        return(schema_query__rewrite_result(
            schema_query__replace_current(node, path, replacer, defs, flat = flat),
            changed = TRUE
        ))
    }

    schema_query__rewrite_result(node)
}

S7::method(schema_query__rewrite_node, SchemaNodeLeaf) <- schema_query__rewrite_terminal
S7::method(schema_query__rewrite_node, SchemaNodeRef) <- schema_query__rewrite_terminal

schema_query__rewrite_container <- function(
    node,
    path,
    where,
    replacer,
    defs,
    state,
    ancestor,
    flat,
    exact_constructor,
    pattern_constructor
) {
    matched <- schema_query__check_match(where, path, node, state, ancestor)
    next_ancestor <- if (matched) path else ancestor

    exact <- list()
    exact_changed <- FALSE
    for (binding in node@exact) {
        key_results <- lapply(binding@keys, function(key) {
            schema_query__rewrite_node(
                binding@target,
                schema_edit__path_append_field(path, key),
                where = where,
                replacer = replacer,
                defs = defs,
                state = state,
                ancestor = next_ancestor,
                flat = flat
            )
        })
        binding_changed <- any(vapply(key_results, function(result) result$changed, logical(1L)))
        exact_changed <- exact_changed || binding_changed

        if (binding_changed) {
            rewritten <- schema_query__rewrite_exact_binding(binding, key_results, exact_constructor)
            for (new_binding in rewritten) {
                exact[[length(exact) + 1L]] <- new_binding
            }
        } else {
            exact[[length(exact) + 1L]] <- binding
        }
    }

    patterns <- node@patterns
    patterns_changed <- FALSE
    if (length(patterns)) {
        for (i in seq_along(patterns)) {
            binding <- patterns[[i]]
            result <- schema_query__rewrite_node(
                binding@target,
                schema_edit__path_append(path, "patterns", binding@pattern),
                where = where,
                replacer = replacer,
                defs = defs,
                state = state,
                ancestor = next_ancestor,
                flat = flat
            )
            if (result$changed) {
                patterns[[i]] <- pattern_constructor(pattern = binding@pattern, target = result$node)
                patterns_changed <- TRUE
            }
        }
    }

    positions <- node@positions
    positions_changed <- FALSE
    if (length(positions)) {
        for (i in seq_along(positions)) {
            result <- schema_query__rewrite_node(
                positions[[i]],
                schema_edit__path_append_index(path, "positions", i),
                where = where,
                replacer = replacer,
                defs = defs,
                state = state,
                ancestor = next_ancestor,
                flat = flat
            )
            if (result$changed) {
                positions[[i]] <- result$node
                positions_changed <- TRUE
            }
        }
    }

    rest <- node@rest
    rest_changed <- FALSE
    if (!is.null(rest)) {
        result <- schema_query__rewrite_node(
            rest,
            schema_edit__path_append(path, "rest"),
            where = where,
            replacer = replacer,
            defs = defs,
            state = state,
            ancestor = next_ancestor,
            flat = flat
        )
        if (result$changed) {
            rest <- result$node
            rest_changed <- TRUE
        }
    }

    if (matched) {
        return(schema_query__rewrite_result(
            schema_query__replace_current(node, path, replacer, defs, flat = flat),
            changed = TRUE
        ))
    }

    if (exact_changed || patterns_changed || positions_changed || rest_changed) {
        node <- schema_edit__update_node(
            node,
            exact = exact,
            patterns = patterns,
            positions = positions,
            rest = rest
        )
        return(schema_query__rewrite_result(node, changed = TRUE))
    }

    schema_query__rewrite_result(node)
}

schema_query__rewrite_container_method <- function(
    node,
    path,
    where,
    replacer,
    defs,
    state,
    ancestor = NULL,
    flat = FALSE
) {
    flat <- schema_flat__node_is_flat(node)
    exact_constructor <- if (flat) SchemaBindingExactFlat else SchemaBindingExactCmpt
    pattern_constructor <- if (flat) SchemaBindingPatternFlat else SchemaBindingPatternCmpt

    schema_query__rewrite_container(
        node,
        path = path,
        where = where,
        replacer = replacer,
        defs = defs,
        state = state,
        ancestor = ancestor,
        flat = flat,
        exact_constructor = exact_constructor,
        pattern_constructor = pattern_constructor
    )
}

S7::method(schema_query__rewrite_node, SchemaNodeContainerCmpt) <- schema_query__rewrite_container_method
S7::method(schema_query__rewrite_node, SchemaNodeContainerFlat) <- schema_query__rewrite_container_method

schema_query__rewrite_nary <- function(
    node,
    path,
    where,
    replacer,
    defs,
    state,
    ancestor = NULL,
    flat = FALSE
) {
    flat <- schema_flat__node_is_flat(node)
    matched <- schema_query__check_match(where, path, node, state, ancestor)
    next_ancestor <- if (matched) path else ancestor
    operator <- schema_query__nary_operator(node)

    branches <- node@branches
    changed <- FALSE
    for (i in seq_along(branches)) {
        result <- schema_query__rewrite_node(
            branches[[i]],
            schema_edit__path_append_index(path, operator, i),
            where = where,
            replacer = replacer,
            defs = defs,
            state = state,
            ancestor = next_ancestor,
            flat = flat
        )
        if (result$changed) {
            branches[[i]] <- result$node
            changed <- TRUE
        }
    }

    if (matched) {
        return(schema_query__rewrite_result(
            schema_query__replace_current(node, path, replacer, defs, flat = flat),
            changed = TRUE
        ))
    }

    if (changed) {
        return(schema_query__rewrite_result(schema_edit__update_node(node, branches = branches), changed = TRUE))
    }

    schema_query__rewrite_result(node)
}

S7::method(schema_query__rewrite_node, SchemaNodeNaryCmpt) <- schema_query__rewrite_nary
S7::method(schema_query__rewrite_node, SchemaNodeNaryFlat) <- schema_query__rewrite_nary

schema_query__rewrite_not <- function(
    node,
    path,
    where,
    replacer,
    defs,
    state,
    ancestor = NULL,
    flat = FALSE
) {
    flat <- schema_flat__node_is_flat(node)
    matched <- schema_query__check_match(where, path, node, state, ancestor)
    next_ancestor <- if (matched) path else ancestor

    result <- schema_query__rewrite_node(
        node@branch,
        schema_edit__path_append(path, "not"),
        where = where,
        replacer = replacer,
        defs = defs,
        state = state,
        ancestor = next_ancestor,
        flat = flat
    )

    if (matched) {
        return(schema_query__rewrite_result(
            schema_query__replace_current(node, path, replacer, defs, flat = flat),
            changed = TRUE
        ))
    }

    if (result$changed) {
        return(schema_query__rewrite_result(schema_edit__update_node(node, branch = result$node), changed = TRUE))
    }

    schema_query__rewrite_result(node)
}

S7::method(schema_query__rewrite_node, SchemaNodeNotCmpt) <- schema_query__rewrite_not
S7::method(schema_query__rewrite_node, SchemaNodeNotFlat) <- schema_query__rewrite_not

schema_query__rewrite_doc <- function(doc, where, replacer, include_defs) {
    state <- schema_query__rewrite_state()
    state$count <- 0L
    defs <- names(doc@defs)

    root <- schema_query__rewrite_node(
        doc@root,
        path = "$",
        where = where,
        replacer = replacer,
        defs = defs,
        state = state,
        flat = FALSE
    )

    defs_list <- doc@defs
    defs_changed <- FALSE
    if (include_defs && length(defs_list)) {
        for (name in names(defs_list)) {
            result <- schema_query__rewrite_node(
                defs_list[[name]],
                path = schema_edit__path_append("$", "defs", name),
                where = where,
                replacer = replacer,
                defs = defs,
                state = state,
                flat = FALSE
            )
            if (result$changed) {
                defs_list[[name]] <- result$node
                defs_changed <- TRUE
            }
        }
    }

    list(
        value = if (root$changed || defs_changed) {
            schema_edit__update_node(doc, root = root$node, defs = defs_list)
        } else {
            doc
        },
        count = state$count
    )
}

schema_query__rewrite_flat <- function(flat, where, replacer) {
    state <- schema_query__rewrite_state()
    state$count <- 0L

    root <- schema_query__rewrite_node(
        flat@root,
        path = "$",
        where = where,
        replacer = replacer,
        defs = character(),
        state = state,
        flat = TRUE
    )

    list(
        value = if (root$changed) {
            schema_edit__update_node(flat, root = root$node)
        } else {
            flat
        },
        count = state$count
    )
}

schema_query__rewrite_bare_node <- function(node, where, replacer) {
    state <- schema_query__rewrite_state()
    state$count <- 0L
    flat <- schema_flat__node_is_flat(node)

    result <- schema_query__rewrite_node(
        node,
        path = "$",
        where = where,
        replacer = replacer,
        defs = character(),
        state = state,
        flat = flat
    )

    list(
        value = result$node,
        count = state$count
    )
}

schema_query__rewrite_input <- function(x, where, replacer, defs) {
    if (S7::S7_inherits(x, SchemaDoc)) {
        return(schema_query__rewrite_doc(x, where = where, replacer = replacer, include_defs = defs))
    }

    if (S7::S7_inherits(x, SchemaFlat)) {
        return(schema_query__rewrite_flat(x, where = where, replacer = replacer))
    }

    if (schema_query__is_node(x)) {
        return(schema_query__rewrite_bare_node(x, where = where, replacer = replacer))
    }

    schema_query__rewrite_doc(schema_doc(x), where = where, replacer = replacer, include_defs = defs)
}

#' Query schema paths and matching nodes
#'
#' `schema_paths()` lists editable logical schema paths. `schema_find()` returns
#' paths whose schema node satisfies a predicate.
#'
#' Logical paths describe fields as users see them in the validated data. Grouped
#' fields are expanded to one path per field.
#'
#' @param x A schema document or raw schema DSL list.
#' @param defs Whether to include root `$defs` entries.
#' @param where Predicate function with signature `function(path, node)`.
#'
#' @return A character vector of schema paths.
#'
#' @examples
#' schema <- schema_compact(schema_infer(list(
#'     issued = list(`date-parts` = list(list(2024L))),
#'     created = list(`date-parts` = list(list(2024L)))
#' ), arrays = "rest"))
#' schema
#'
#' schema_find(schema, schema_where_path("(^|\\$)`date-parts`\\$rest$"))
#' schema_find(schema, schema_where_check("int"))
#'
#' @noRd
schema_paths <- function(x, defs = TRUE) {
    paths <- character()
    schema_query__walk(x, defs = defs, emit = function(path, node) {
        paths[[length(paths) + 1L]] <<- path
        invisible(NULL)
    })
    paths
}

#' @noRd
schema_find <- function(x, where, defs = TRUE) {
    checkmate::assert_function(where)
    paths <- character()
    schema_query__walk(x, defs = defs, emit = function(path, node) {
        if (schema_query__call_where(where, path, node)) {
            paths[[length(paths) + 1L]] <<- path
        }
        invisible(NULL)
    })
    paths
}

#' Modify schema nodes selected by a predicate
#'
#' `schema_modify_where()` modifies every schema node matched by `where`.
#' `schema_replace_where()` is a convenience wrapper that replaces all matched
#' nodes with the same schema fragment.
#'
#' Batch edits operate on logical paths. Editing every path inside a grouped
#' schema field preserves the group when the replacement targets are structurally
#' equivalent; partial edits or differing replacement targets split the group
#' into per-field bindings. If `where` matches both a node and one of its
#' descendants in the same call, the edit errors and asks you to narrow the
#' selector.
#'
#' @param x A schema document or raw schema DSL list.
#' @param where Predicate function with signature `function(path, node)`.
#' @param fn Function with signature `function(path, node)` returning a schema
#'   fragment or `SchemaNode`.
#' @param value Replacement schema fragment or `SchemaNode`.
#' @param defs Whether to include root `$defs` entries.
#' @param missing Missing-match behavior. Use `"error"` to raise an error when
#'   `where` matches no paths or `"ignore"` to leave the schema unchanged.
#'
#' @return A modified `SchemaDoc`.
#'
#' @examples
#' schema <- schema_compact(schema_infer(list(
#'     issued = list(`date-parts` = list(list(2024L))),
#'     created = list(`date-parts` = list(list(2024L)))
#' ), arrays = "rest"))
#' schema <- schema_add_def(schema, "year", schema_check("int", lower = 0))
#' schema
#'
#' schema_find(schema, schema_where_path("(^|\\$)`date-parts`\\$rest$"))
#'
#' schema <- schema_replace_where(
#'     schema,
#'     schema_where_path("(^|\\$)`date-parts`\\$rest$"),
#'     schema_ref("year")
#' )
#' schema
#'
#' @noRd
schema_modify_where <- function(x, where, fn, defs = TRUE, missing = "ignore") {
    checkmate::assert_function(where)
    checkmate::assert_function(fn)
    checkmate::assert_flag(defs)
    missing <- match.arg(missing, c("error", "ignore"))

    schema_query__rewrite_apply(
        x,
        where = where,
        replacer = schema_query__dynamic_replacer(fn),
        defs = defs,
        missing = missing
    )
}

#' @noRd
schema_replace_where <- function(x, where, value, defs = TRUE, missing = "ignore") {
    force(value)
    checkmate::assert_function(where)
    checkmate::assert_flag(defs)
    missing <- match.arg(missing, c("error", "ignore"))

    schema_query__rewrite_apply(
        x,
        where = where,
        replacer = schema_query__constant_replacer(value),
        defs = defs,
        missing = missing
    )
}

#' Create schema query predicates
#'
#' `schema_where_path()` matches logical schema paths. `schema_where_check()`
#' matches check nodes by kind.
#'
#' @details
#' `schema_where_check()` matches check nodes present in the schema tree being
#' walked. It does not resolve `$ref` targets while querying an authoring
#' `SchemaDoc`; use `schema_flatten()` first if a query should see referenced
#' definitions through the flattened schema.
#'
#' @param pattern Pattern passed to `grepl()` for matching schema paths.
#' @param fixed Whether `pattern` should be matched literally.
#' @param kind Optional check kind to match, such as `"list"` or `"int"`.
#'
#' @return A predicate function with signature `function(path, node)`.
#'
#' @examples
#' by_path <- schema_where_path("(^|\\$)`date-parts`\\$rest$")
#' by_int <- schema_where_check("int")
#'
#' schema <- schema_infer(list(id = 1L))
#' schema
#'
#' schema_find(schema, by_int)
#'
#' @noRd
schema_where_path <- function(pattern, fixed = FALSE) {
    checkmate::assert_string(pattern, min.chars = 1L)
    checkmate::assert_flag(fixed)

    function(path, node) {
        grepl(pattern, path, fixed = fixed, useBytes = TRUE)
    }
}

#' @noRd
schema_where_check <- function(kind = NULL) {
    checkmate::assert_string(kind, min.chars = 1L, null.ok = TRUE)
    if (!is.null(kind) && !kind %in% SCHEMA_SPEC_KINDS) {
        stop(sprintf("Unsupported check kind `%s`.", kind), call. = FALSE)
    }

    function(path, node) {
        S7::S7_inherits(node, SchemaNodeCheck) && (is.null(kind) || identical(node@value@kind, kind))
    }
}


# -------------------- schema-validate.R
# schema_validate {{{
#' Validate input against a schema
#'
#' `schema_validate()` validates an R object against a `SchemaDoc`,
#' `SchemaFlat`, or flattened schema node. When validating many inputs against
#' the same schema, flatten it once with [schema_flatten()] and reuse the
#' flattened schema.
#'
#' @param schema A `SchemaDoc`, `SchemaFlat`, or flattened schema node.
#' @param x Input object to validate.
#' @param mode One of `"assert"`, `"check"`, `"test"`, or `"expect"`.
#' @param name Optional display name used in validation messages.
#' @param ... Reserved for future extension.
#'
#' @return In `"assert"` mode, invisibly returns `x` or throws an error. In
#'   `"check"` mode, returns `TRUE` or a diagnostic string. In `"test"` mode,
#'   returns `TRUE` or `FALSE`. In `"expect"` mode, returns a testthat-style
#'   expectation object.
#'
#' @examples
#' schema <- schema_doc(list(
#'     check = list(kind = "list"),
#'     fields = list(id = list(check = list(kind = "int", lower = 1)))
#' ))
#' schema
#'
#' schema_validate(schema, list(id = 1L), mode = "test")
#' schema_validate(schema, list(id = 0L), mode = "check", name = "payload")
#'
#' flat <- schema_flatten(schema)
#' schema_validate(flat, list(id = 2L), mode = "test")
#'
#' @noRd
schema_validate <- S7::new_generic(
    "schema_validate",
    "schema",
    function(schema, x, mode = "assert", name = NULL, ...) S7::S7_dispatch()
)

schema_validate__or <- function(x, y) {
    if (is.null(x)) y else x
}

schema_validate__make_expectation <- function(ok, message = NULL) {
    structure(
        list(
            message = schema_validate__or(message, if (ok) "Validation passed." else "Validation failed."),
            srcref = NULL,
            trace = NULL,
            passed = ok
        ),
        class = if (ok) {
            c("expectation_success", "expectation", "condition")
        } else {
            c("expectation_failure", "expectation", "error", "condition")
        }
    )
}

schema_validate__prefix_message <- function(result, path) {
    if (isTRUE(result)) {
        return(TRUE)
    }

    sprintf("%s: %s", path, result)
}

schema_validate__call_check <- function(fun, x, args = list()) {
    do.call(fun, c(list(x), args))
}

schema_validate__field_path <- function(path, key) {
    paste0(path, "$", key)
}

schema_validate__item_path <- function(path, i) {
    sprintf("%s[[%d]]", path, i)
}

schema_validate__keys_type <- function(schema) {
    if (is.null(schema@name)) {
        return(NULL)
    }

    schema@name@args$type
}

schema_validate__container_has_keyed_children <- function(schema) {
    length(schema@exact) ||
        length(schema@patterns) ||
        !is.null(schema@rest)
}

schema_validate__branch_kind <- function(branch) {
    if (
        S7::S7_inherits(branch, SchemaNodeLeaf) ||
            S7::S7_inherits(branch, SchemaNodeContainerFlat)
    ) {
        return(branch@value@kind)
    }
    if (S7::S7_inherits(branch, SchemaNodeAllFlat)) {
        return("all")
    }
    if (S7::S7_inherits(branch, SchemaNodeAnyFlat)) {
        return("any")
    }
    if (S7::S7_inherits(branch, SchemaNodeOneFlat)) {
        return("one")
    }
    if (S7::S7_inherits(branch, SchemaNodeNotFlat)) {
        return("not")
    }

    "schema"
}

schema_validate__branch_label <- function(branch, i) {
    sprintf("[%d:%s]", i, schema_validate__branch_kind(branch))
}

schema_validate__branch_result <- function(branch, i, result) {
    sprintf("%s %s", schema_validate__branch_label(branch, i), result)
}

schema_validate__rule <- function(value, x, path) {
    schema_validate__prefix_message(
        schema_validate__call_check(
            schema_utils__checkmate_fun(value@kind),
            x,
            args = value@args
        ),
        path
    )
}

schema_validate__names_rule <- function(value, x, path) {
    schema_validate__prefix_message(
        schema_validate__call_check(checkmate::check_names, names(x), args = value@args),
        path
    )
}

schema_validate__impl <- S7::new_generic(
    "schema_validate__impl",
    "schema",
    function(schema, x, path) S7::S7_dispatch()
)

S7::method(schema_validate__impl, SchemaNodeLeaf) <- function(schema, x, path) {
    res <- schema_validate__rule(schema@value, x, path)
    if (!isTRUE(res)) {
        return(res)
    }

    if (!is.null(schema@name)) {
        return(schema_validate__names_rule(schema@name, x, path))
    }

    TRUE
}

S7::method(schema_validate__impl, SchemaNodeContainerFlat) <- function(schema, x, path) {
    res <- schema_validate__rule(schema@value, x, path)
    if (!isTRUE(res)) {
        return(res)
    }

    if (!is.null(schema@name)) {
        res <- schema_validate__names_rule(schema@name, x, path)
        if (!isTRUE(res)) {
            return(res)
        }
    }

    if (identical(schema_validate__keys_type(schema), "unnamed")) {
        if (length(schema@exact) || length(schema@patterns)) {
            return(sprintf("%s cannot use named field constraints with `keys$type = 'unnamed'`.", path))
        }

        n_positions <- length(schema@positions)
        n_present <- min(length(x), n_positions)

        if (n_present) {
            for (i in seq_len(n_present)) {
                res <- schema_validate__impl(schema@positions[[i]], x[[i]], schema_validate__item_path(path, i))
                if (!isTRUE(res)) {
                    return(res)
                }
            }
        }

        if (length(x) <= n_positions) {
            return(TRUE)
        }

        extra <- seq.int(n_positions + 1L, length(x))
        if (is.null(schema@rest)) {
            return(TRUE)
        }

        for (i in extra) {
            res <- schema_validate__impl(schema@rest, x[[i]], schema_validate__item_path(path, i))
            if (!isTRUE(res)) {
                return(res)
            }
        }

        return(TRUE)
    }

    raw_names <- names(x)
    if (length(x) && is.null(schema@name) && schema_validate__container_has_keyed_children(schema)) {
        if (!checkmate::test_character(raw_names, null.ok = FALSE, any.missing = FALSE, min.chars = 1L)) {
            return(sprintf(
                "%s must be a named object because this schema declares keyed child constraints.",
                path
            ))
        }
    }

    present <- schema_validate__or(raw_names, character())
    declared <- schema_flat__binding_names(schema@exact)
    present_pos <- match(declared, present, nomatch = 0L)

    for (i in seq_along(schema@exact)) {
        pos <- present_pos[[i]]
        if (!pos) {
            next
        }

        binding <- schema@exact[[i]]
        nm <- declared[[i]]
        res <- schema_validate__impl(binding@target, x[[pos]], schema_validate__field_path(path, nm))
        if (!isTRUE(res)) {
            return(res)
        }
    }

    extra <- setdiff(present, declared)
    pattern_matched <- character()
    for (nm in extra) {
        matched <- Filter(function(binding) grepl(binding@pattern, nm), schema@patterns)
        if (!length(matched)) {
            next
        }

        pattern_matched <- c(pattern_matched, nm)
        for (binding in matched) {
            res <- schema_validate__impl(binding@target, x[[nm]], schema_validate__field_path(path, nm))
            if (!isTRUE(res)) {
                return(res)
            }
        }
    }

    extra <- setdiff(extra, pattern_matched)
    if (!length(extra)) {
        return(TRUE)
    }

    if (is.null(schema@rest)) {
        return(TRUE)
    }

    for (nm in extra) {
        res <- schema_validate__impl(schema@rest, x[[nm]], schema_validate__field_path(path, nm))
        if (!isTRUE(res)) {
            return(res)
        }
    }

    TRUE
}

S7::method(schema_validate__impl, SchemaNodeAllFlat) <- function(schema, x, path) {
    for (i in seq_along(schema@branches)) {
        branch <- schema@branches[[i]]
        res <- schema_validate__impl(branch, x, path)
        if (!isTRUE(res)) {
            return(sprintf(
                "%s failed branch %s of `all`: %s",
                path,
                schema_validate__branch_label(branch, i),
                res
            ))
        }
    }

    TRUE
}

S7::method(schema_validate__impl, SchemaNodeAnyFlat) <- function(schema, x, path) {
    msgs <- character()
    for (i in seq_along(schema@branches)) {
        branch <- schema@branches[[i]]
        res <- schema_validate__impl(branch, x, path)
        if (isTRUE(res)) {
            return(TRUE)
        }
        msgs <- c(msgs, schema_validate__branch_result(branch, i, res))
    }

    sprintf(
        "%s failed `any` (0/%d branches matched): %s",
        path,
        length(schema@branches),
        paste(msgs, collapse = " | ")
    )
}

S7::method(schema_validate__impl, SchemaNodeOneFlat) <- function(schema, x, path) {
    ok <- 0L
    matched <- character()
    msgs <- character()
    for (i in seq_along(schema@branches)) {
        branch <- schema@branches[[i]]
        res <- schema_validate__impl(branch, x, path)
        if (isTRUE(res)) {
            ok <- ok + 1L
            matched <- c(matched, schema_validate__branch_label(branch, i))
        } else {
            msgs <- c(msgs, schema_validate__branch_result(branch, i, res))
        }
    }

    if (ok == 1L) {
        return(TRUE)
    }
    if (ok == 0L) {
        return(sprintf(
            "%s failed `one` (0/%d branches matched; expected exactly 1): %s",
            path,
            length(schema@branches),
            paste(msgs, collapse = " | ")
        ))
    }

    sprintf(
        "%s failed `one` (%d/%d branches matched; expected exactly 1): matched %s",
        path,
        ok,
        length(schema@branches),
        paste(matched, collapse = ", ")
    )
}

S7::method(schema_validate__impl, SchemaNodeNotFlat) <- function(schema, x, path) {
    res <- schema_validate__impl(schema@branch, x, path)
    if (isTRUE(res)) {
        return(sprintf(
            "%s matched forbidden branch %s of `not`.",
            path,
            schema_validate__branch_label(schema@branch, 1L)
        ))
    }

    TRUE
}

S7::method(schema_validate__impl, SchemaNode) <- function(schema, x, path) {
    stop("unsupported flattened schema node.", call. = FALSE)
}

S7::method(schema_validate__impl, S7::class_any) <- function(schema, x, path) {
    stop("unsupported flattened schema node.", call. = FALSE)
}

schema_validate__dispatch <- function(result, x, mode) {
    checkmate::assert_choice(mode, c("assert", "check", "test", "expect"))

    if (identical(mode, "check")) {
        return(result)
    }
    if (identical(mode, "test")) {
        return(isTRUE(result))
    }
    if (identical(mode, "expect")) {
        return(schema_validate__make_expectation(isTRUE(result), if (isTRUE(result)) NULL else result))
    }

    if (isTRUE(result)) {
        return(invisible(x))
    }
    stop(result, call. = FALSE)
}

S7::method(schema_validate, SchemaFlat) <- function(schema, x, mode = "assert", name = NULL, ...) {
    if (is.null(name)) {
        name <- deparse(substitute(x))
    }
    schema_validate__dispatch(schema_validate__impl(schema@root, x, name), x, mode)
}

S7::method(schema_validate, SchemaNodeLeaf) <- function(schema, x, mode = "assert", name = NULL, ...) {
    if (is.null(name)) {
        name <- deparse(substitute(x))
    }
    schema_validate__dispatch(schema_validate__impl(schema, x, name), x, mode)
}

S7::method(schema_validate, SchemaNodeContainerFlat) <- function(schema, x, mode = "assert", name = NULL, ...) {
    if (is.null(name)) {
        name <- deparse(substitute(x))
    }
    schema_validate__dispatch(schema_validate__impl(schema, x, name), x, mode)
}

S7::method(schema_validate, SchemaNodeAllFlat) <- function(schema, x, mode = "assert", name = NULL, ...) {
    if (is.null(name)) {
        name <- deparse(substitute(x))
    }
    schema_validate__dispatch(schema_validate__impl(schema, x, name), x, mode)
}

S7::method(schema_validate, SchemaNodeAnyFlat) <- function(schema, x, mode = "assert", name = NULL, ...) {
    if (is.null(name)) {
        name <- deparse(substitute(x))
    }
    schema_validate__dispatch(schema_validate__impl(schema, x, name), x, mode)
}

S7::method(schema_validate, SchemaNodeOneFlat) <- function(schema, x, mode = "assert", name = NULL, ...) {
    if (is.null(name)) {
        name <- deparse(substitute(x))
    }
    schema_validate__dispatch(schema_validate__impl(schema, x, name), x, mode)
}

S7::method(schema_validate, SchemaNodeNotFlat) <- function(schema, x, mode = "assert", name = NULL, ...) {
    if (is.null(name)) {
        name <- deparse(substitute(x))
    }
    schema_validate__dispatch(schema_validate__impl(schema, x, name), x, mode)
}

S7::method(schema_validate, SchemaDoc) <- function(schema, x, mode = "assert", name = NULL, ...) {
    schema_validate(schema_flat__compile(schema), x, mode = mode, name = name, ...)
}
# }}}

# nocov end


# vim: fdm=marker :
