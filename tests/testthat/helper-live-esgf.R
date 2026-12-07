# skip_live_esgf {{{
skip_live_esgf <- function() {
    run <- tolower(Sys.getenv("EPWSHIFTR_RUN_LIVE_ESGF", "false"))
    testthat::skip_if_not(
        run %in% c("1", "true", "yes"),
        "Set EPWSHIFTR_RUN_LIVE_ESGF=true to run live ESGF tests."
    )
    skip_on_cran()
    skip_if_offline()
}
# }}}

# is_live_esgf_dict_warning {{{
is_live_esgf_dict_warning <- function(message) {
    grepl("^ESG dictionary check found invalid query constraint", message)
}
# }}}

# allow_live_esgf_dict_warnings {{{
allow_live_esgf_dict_warnings <- function(expr) {
    withCallingHandlers(
        force(expr),
        warning = function(w) {
            if (is_live_esgf_dict_warning(conditionMessage(w))) {
                invokeRestart("muffleWarning")
            }
        }
    )
}
# }}}

# is_live_esgf_transient_warning {{{
is_live_esgf_transient_warning <- function(message) {
    grepl(
        paste(
            c(
                "Failed to open",
                "Download failed \\(attempt",
                "Empty reply from server",
                "Timeout was reached",
                "Could not resolve host",
                "SSL connect error",
                "Recv failure"
            ),
            collapse = "|"
        ),
        message
    )
}
# }}}

# allow_live_esgf_transient_warnings {{{
allow_live_esgf_transient_warnings <- function(expr) {
    withCallingHandlers(
        force(expr),
        warning = function(w) {
            if (is_live_esgf_transient_warning(conditionMessage(w))) {
                invokeRestart("muffleWarning")
            }
        }
    )
}
# }}}

# Return the ordered live ESGF index nodes used for smoke and recovery tests so
# an outage on DKRZ falls back cleanly to ORNL without false skips.
# live_esgf_index_nodes {{{
live_esgf_index_nodes <- function() {
    unique(c(INDEX_NODES[["DKRZ"]], INDEX_NODES[["ORNL"]]))
}
# }}}

# Run a live ESGF query callback across live_esgf_index_nodes(), returning the
# first successful result or skipping with per-node error diagnostics if every
# configured index node fails.
# live_esgf_try_nodes {{{
live_esgf_try_nodes <- function(fn, label = "Live ESGF query") {
    nodes <- live_esgf_index_nodes()
    failures <- character(length(nodes))
    n_fail <- 0L
    for (node in nodes) {
        out <- tryCatch(fn(node), error = identity)
        if (!inherits(out, "error")) {
            return(out)
        }
        n_fail <- n_fail + 1L
        failures[[n_fail]] <- sprintf("%s: %s", node, conditionMessage(out))
    }
    testthat::skip(paste(
        sprintf("%s failed across index nodes:", label),
        paste(failures[seq_len(n_fail)], collapse = " | ")
    ))
}
# }}}

# vim: fdm=marker :
