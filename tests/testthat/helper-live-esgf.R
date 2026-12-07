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

# live_esgf_index_nodes {{{
live_esgf_index_nodes <- function() {
    unique(c(INDEX_NODES[["DKRZ"]], INDEX_NODES[["ORNL"]]))
}
# }}}

# Locate a package R source file both in source checkouts (devtools::test) and
# inside R CMD check's unpacked 00_pkg_src directory so source-introspection
# tests do not skip during full R CMD check runs.
# test__pkg_r_source {{{
test__pkg_r_source <- function(filename) {
    candidates <- c(
        testthat::test_path("..", "..", "R", filename),
        testthat::test_path(
            "..",
            "..",
            "00_pkg_src",
            "epwshiftr",
            "R",
            filename
        ),
        system.file("R", filename, package = "epwshiftr")
    )
    for (p in candidates) {
        if (is.character(p) && length(p) == 1L && nzchar(p) && file.exists(p)) {
            return(p)
        }
    }
    ""
}
# }}}

# vim: fdm=marker :
