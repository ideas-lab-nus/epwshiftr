# Locate a package R source file in source checkouts (devtools::test),
# R CMD check's unpacked 00_pkg_src tree, or an installed package directory so
# source-introspection tests do not skip during full R CMD check runs.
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
