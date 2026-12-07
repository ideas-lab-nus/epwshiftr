# Shared solar mathematical kernels
# Convert angular degrees to radians for geographic and solar calculations.
# solar__radians {{{
solar__radians <- function(degree) {
    degree * pi / 180
}
# }}}

# Evaluate Spencer's Fourier-series solar declination from an annual day angle.
# solar__spencer_declination {{{
solar__spencer_declination <- function(day_angle) {
    0.006918 -
        0.399912 * cos(day_angle) +
        0.070257 * sin(day_angle) -
        0.006758 * cos(2 * day_angle) +
        0.000907 * sin(2 * day_angle) -
        0.002697 * cos(3 * day_angle) +
        0.001480 * sin(3 * day_angle)
}
# }}}

# Evaluate Spencer's equation of time in minutes from an annual day angle.
# solar__spencer_equation_of_time {{{
solar__spencer_equation_of_time <- function(day_angle) {
    229.18 *
        (0.000075 +
            0.001868 * cos(day_angle) -
            0.032077 * sin(day_angle) -
            0.014615 * cos(2 * day_angle) -
            0.040849 * sin(2 * day_angle))
}
# }}}

# Calculate cosine of solar zenith from latitude, declination, and hour angle,
# all expressed in radians, without applying a daylight or horizon policy.
# solar__cos_zenith {{{
solar__cos_zenith <- function(latitude, declination, hour_angle) {
    sin(latitude) *
        sin(declination) +
        cos(latitude) * cos(declination) * cos(hour_angle)
}
# }}}

# Compute the annual Earth orbital day angle in radians using a 365-day year.
# Default `hour = 12` gives the daily midpoint convention used by legacy morphing.
# solar__day_angle {{{
solar__day_angle <- function(day_of_year, hour = 12) {
    2 * pi * ((day_of_year - 1) + (hour - 12) / 24) / 365
}
# }}}

# Evaluate the legacy two-term equation-of-time approximation in minutes.
# Preserved alongside `solar__spencer_equation_of_time()` so `legacy` EPW
# morphing reproduces its historical direct-normal radiation outputs.
# solar__two_term_equation_of_time {{{
solar__two_term_equation_of_time <- function(day_angle) {
    -7.659 * sin(day_angle) + 9.863 * sin(2 * day_angle + 3.5932)
}
# }}}

# Compute apparent solar time in hours at the midpoint of each EPW interval
# (`hour - 0.5` modulo 24) without wrapping the resulting solar time modulo 24
# so hour angles around midnight remain continuous.
# solar__apparent_solar_time {{{
solar__apparent_solar_time <- function(
    day_angle,
    hour,
    longitude,
    timezone,
    equation_of_time = c("spencer", "two_term")
) {
    equation_of_time <- match.arg(equation_of_time)
    eot_minutes <- if (identical(equation_of_time, "spencer")) {
        solar__spencer_equation_of_time(day_angle)
    } else {
        solar__two_term_equation_of_time(day_angle)
    }
    local_standard_time <- (hour - 0.5) %% 24
    local_standard_time + (longitude - timezone * 15) / 15 + eot_minutes / 60
}
# }}}

# Convert apparent solar time in hours to solar hour angle in radians
# (negative before solar noon, zero at solar noon, positive in the afternoon).
# solar__hour_angle {{{
solar__hour_angle <- function(apparent_solar_time) {
    solar__radians(15 * (apparent_solar_time - 12))
}
# }}}

# Evaluate cosine of solar zenith angle at each EPW hour midpoint from
# location coordinates, day of year, EPW hour (1-24), and time zone offset.
# solar__midpoint_cos_zenith {{{
solar__midpoint_cos_zenith <- function(
    latitude,
    longitude,
    day_of_year,
    hour,
    timezone,
    equation_of_time = c("spencer", "two_term")
) {
    equation_of_time <- match.arg(equation_of_time)
    day_angle <- solar__day_angle(day_of_year)
    declination <- solar__spencer_declination(day_angle)
    apparent_solar_time <- solar__apparent_solar_time(
        day_angle,
        hour,
        longitude,
        timezone,
        equation_of_time = equation_of_time
    )
    hour_angle <- solar__hour_angle(apparent_solar_time)
    solar__cos_zenith(solar__radians(latitude), declination, hour_angle)
}
# }}}

# Preserve the baseline diffuse fraction after a method changes GHI. Zero-GHI
# hours remain fully diffuse so no beam component is synthesized from darkness.
# radiation__preserved_diffuse {{{
radiation__preserved_diffuse <- function(data_epw, ghi) {
    baseline_ghi <- pmax(
        0,
        as.numeric(data_epw[["global_horizontal_radiation"]])
    )
    baseline_dhi <- pmax(
        0,
        as.numeric(data_epw[["diffuse_horizontal_radiation"]])
    )
    fraction <- data.table::fifelse(
        baseline_ghi > .Machine$double.eps,
        pmin(1, baseline_dhi / baseline_ghi),
        1
    )
    pmin(ghi, pmax(0, as.numeric(ghi) * fraction))
}
# }}}

# The shared EPW physical layer separates method-defined target states from
# field derivation, closure, bounding, and diagnostics applied to those states.

EPW_PHYS_HUMIDITY_MODES <- c(
    "preserve_fields",
    "independent_fields",
    "preserve_specific_humidity",
    "specific_humidity_target",
    "absolute"
)
EPW_PHYS_WIND_MODES <- c("preserve_fields", "independent_fields", "absolute")
EPW_PHYS_SHORTWAVE_MODES <- c(
    "preserve_fields",
    "independent_fields",
    "absolute"
)
EPW_PHYS_MISSING_ACTIONS <- c("preserve", "error")

# Built-in policies describe physical treatment without embedding a method
# implementation or executable function in a persisted weather recipe.
EPW_PHYS_POLICY_SPECS <- list(
    legacy_independent_fields = list(
        humidity = "independent_fields",
        wind = "independent_fields",
        shortwave = "independent_fields",
        bounded_fields = character(),
        missing_action = "preserve",
        diagnose_inconsistency = TRUE
    ),
    monthly_harmonized = list(
        humidity = "independent_fields",
        wind = "independent_fields",
        shortwave = "independent_fields",
        bounded_fields = character(),
        missing_action = "preserve",
        diagnose_inconsistency = TRUE
    ),
    daily_harmonized = list(
        humidity = "independent_fields",
        wind = "independent_fields",
        shortwave = "independent_fields",
        bounded_fields = character(),
        missing_action = "preserve",
        diagnose_inconsistency = TRUE
    ),
    preserve_specific_humidity = list(
        humidity = "preserve_specific_humidity",
        wind = "preserve_fields",
        shortwave = "preserve_fields",
        bounded_fields = character(),
        missing_action = "preserve",
        diagnose_inconsistency = TRUE
    ),
    bws_btws_weather = list(
        humidity = "preserve_specific_humidity",
        wind = "preserve_fields",
        shortwave = "absolute",
        bounded_fields = c(
            "dry_bulb_temperature",
            "total_sky_cover",
            "opaque_sky_cover"
        ),
        missing_action = "preserve",
        diagnose_inconsistency = TRUE
    ),
    preserve_humidity_fields = list(
        humidity = "preserve_fields",
        wind = "preserve_fields",
        shortwave = "preserve_fields",
        bounded_fields = character(),
        missing_action = "preserve",
        diagnose_inconsistency = TRUE
    ),
    independent_thermodynamic_fields = list(
        humidity = "independent_fields",
        wind = "preserve_fields",
        shortwave = "preserve_fields",
        bounded_fields = character(),
        missing_action = "error",
        diagnose_inconsistency = TRUE
    ),
    specific_humidity_delta = list(
        humidity = "specific_humidity_target",
        wind = "preserve_fields",
        shortwave = "preserve_fields",
        bounded_fields = character(),
        missing_action = "error",
        diagnose_inconsistency = TRUE
    ),
    absolute_model_fields = list(
        humidity = "absolute",
        wind = "absolute",
        shortwave = "absolute",
        bounded_fields = c(
            "dry_bulb_temperature",
            "atmospheric_pressure",
            "horizontal_infrared_radiation_intensity_from_sky"
        ),
        missing_action = "error",
        diagnose_inconsistency = TRUE
    )
)

# Validate one data-only physical policy before it is passed to the shared
# executor by a method-specific adapter.
# epwphys__policy_error {{{
epwphys__policy_error <- function(self) {
    if (
        length(self@name) != 1L ||
            is.na(self@name) ||
            !self@name %in% names(EPW_PHYS_POLICY_SPECS)
    ) {
        return("`name` must identify one built-in EPW physical policy.")
    }
    if (
        length(self@humidity) != 1L ||
            is.na(self@humidity) ||
            !self@humidity %in% EPW_PHYS_HUMIDITY_MODES
    ) {
        return("`humidity` must identify one humidity treatment.")
    }
    if (
        length(self@wind) != 1L ||
            is.na(self@wind) ||
            !self@wind %in% EPW_PHYS_WIND_MODES
    ) {
        return("`wind` must identify one wind treatment.")
    }
    if (
        length(self@shortwave) != 1L ||
            is.na(self@shortwave) ||
            !self@shortwave %in% EPW_PHYS_SHORTWAVE_MODES
    ) {
        return("`shortwave` must identify one shortwave treatment.")
    }
    if (
        anyNA(self@bounded_fields) ||
            anyDuplicated(self@bounded_fields) ||
            any(!self@bounded_fields %in% names(EPW_FILE_FIELD_SPECS))
    ) {
        return(
            "`bounded_fields` must contain unique EPW fields with specifications."
        )
    }
    if (
        length(self@missing_action) != 1L ||
            is.na(self@missing_action) ||
            !self@missing_action %in% EPW_PHYS_MISSING_ACTIONS
    ) {
        return("`missing_action` must be `preserve` or `error`.")
    }
    if (
        length(self@diagnose_inconsistency) != 1L ||
            is.na(self@diagnose_inconsistency)
    ) {
        return(
            "`diagnose_inconsistency` must be one non-missing logical value."
        )
    }
    NULL
}
# }}}

# EpwPhysicalPolicy is the internal, serializable description of how a method's
# projected state is interpreted at the common EPW physical boundary.
# EpwPhysicalPolicy {{{
EpwPhysicalPolicy <- S7::new_class(
    "EpwPhysicalPolicy",
    properties = list(
        name = S7::new_property(S7::class_character),
        humidity = S7::new_property(S7::class_character),
        wind = S7::new_property(S7::class_character),
        shortwave = S7::new_property(S7::class_character),
        bounded_fields = S7::new_property(
            S7::class_character,
            default = character()
        ),
        missing_action = S7::new_property(S7::class_character),
        diagnose_inconsistency = S7::new_property(S7::class_logical)
    ),
    validator = epwphys__policy_error
)
# }}}

# Validate role-specific candidate vectors against the number of rows in the
# template without imposing one common statistical representation upstream.
# epwphys__candidate_error {{{
epwphys__candidate_error <- function(values, allowed, rows, label) {
    if (
        !is.list(values) ||
            (length(values) &&
                (is.null(names(values)) ||
                    any(!nzchar(names(values))) ||
                    anyDuplicated(names(values))))
    ) {
        return(sprintf("`%s` must be a uniquely named list.", label))
    }
    unknown <- setdiff(names(values), allowed)
    if (length(unknown)) {
        return(sprintf(
            "`%s` contains unsupported candidate(s): %s.",
            label,
            paste(unknown, collapse = ", ")
        ))
    }
    invalid <- names(values)[vapply(
        values,
        function(value) length(value) != rows,
        logical(1L)
    )]
    if (length(invalid)) {
        return(sprintf(
            "`%s` candidate(s) must contain %d values: %s.",
            label,
            rows,
            paste(invalid, collapse = ", ")
        ))
    }
    NULL
}
# }}}

# Validate one method-neutral physical request. Candidate lists remain grouped
# by physical role so mutually exclusive humidity and wind paths stay explicit.
# epwphys__request_error {{{
epwphys__request_error <- function(self) {
    if (!is.data.frame(self@template) || !nrow(self@template)) {
        return("`template` must be a non-empty weather data frame.")
    }
    rows <- nrow(self@template)
    checks <- list(
        epwphys__candidate_error(
            self@fields,
            EPW_FILE_COLUMNS,
            rows,
            "fields"
        ),
        epwphys__candidate_error(
            self@humidity,
            c("relative_humidity", "target_specific_humidity"),
            rows,
            "humidity"
        ),
        epwphys__candidate_error(
            self@wind,
            c("speed", "direction", "eastward", "northward"),
            rows,
            "wind"
        ),
        epwphys__candidate_error(
            self@shortwave,
            c("global_horizontal", "diffuse_horizontal"),
            rows,
            "shortwave"
        )
    )
    failed <- Filter(Negate(is.null), checks)
    if (length(failed)) {
        return(failed[[1L]])
    }
    if (
        !is.null(self@geometry) &&
            (!is.data.frame(self@geometry) || nrow(self@geometry) != rows)
    ) {
        return("`geometry` must be NULL or match the weather row count.")
    }
    if (
        length(self@provenance) &&
            (is.null(names(self@provenance)) ||
                any(!nzchar(names(self@provenance))) ||
                anyDuplicated(names(self@provenance)))
    ) {
        return("`provenance` must be a uniquely named list.")
    }
    NULL
}
# }}}

# EpwPhysicalRequest carries a template plus only the candidate states produced
# by an upstream weather method; it never parses or writes an EPW file.
# EpwPhysicalRequest {{{
EpwPhysicalRequest <- S7::new_class(
    "EpwPhysicalRequest",
    properties = list(
        template = S7::new_property(S7::class_any),
        fields = S7::new_property(S7::class_list, default = list()),
        humidity = S7::new_property(S7::class_list, default = list()),
        wind = S7::new_property(S7::class_list, default = list()),
        shortwave = S7::new_property(S7::class_list, default = list()),
        geometry = S7::new_property(S7::class_any, default = NULL),
        provenance = S7::new_property(S7::class_list, default = list())
    ),
    validator = epwphys__request_error
)
# }}}

# Validate the shared executor result before method-specific adapters translate
# its state and corrections back to their existing result contracts.
# epwphys__result_error {{{
epwphys__result_error <- function(self) {
    if (!is.data.frame(self@weather) || !nrow(self@weather)) {
        return("`weather` must be a non-empty weather data frame.")
    }
    if (!S7::S7_inherits(self@policy, EpwPhysicalPolicy)) {
        return("`policy` must be an EpwPhysicalPolicy object.")
    }
    for (property in c("state", "corrections", "provenance")) {
        value <- S7::prop(self, property)
        if (
            length(value) &&
                (is.null(names(value)) ||
                    any(!nzchar(names(value))) ||
                    anyDuplicated(names(value)))
        ) {
            return(sprintf("`%s` must be a uniquely named list.", property))
        }
    }
    NULL
}
# }}}

# EpwPhysicalResult retains the complete weather state together with generic
# derived quantities and correction counts used by existing diagnostics.
# EpwPhysicalResult {{{
EpwPhysicalResult <- S7::new_class(
    "EpwPhysicalResult",
    properties = list(
        weather = S7::new_property(S7::class_any),
        policy = S7::new_property(S7::class_any),
        state = S7::new_property(S7::class_list, default = list()),
        corrections = S7::new_property(S7::class_list, default = list()),
        provenance = S7::new_property(S7::class_list, default = list())
    ),
    validator = epwphys__result_error
)
# }}}

# Construct one immutable policy from the package-owned behavioral catalog.
# epwphys__policy {{{
epwphys__policy <- function(name) {
    checkmate::assert_choice(name, names(EPW_PHYS_POLICY_SPECS))
    spec <- EPW_PHYS_POLICY_SPECS[[name]]
    EpwPhysicalPolicy(
        name = name,
        humidity = spec$humidity,
        wind = spec$wind,
        shortwave = spec$shortwave,
        bounded_fields = spec$bounded_fields,
        missing_action = spec$missing_action,
        diagnose_inconsistency = spec$diagnose_inconsistency
    )
}
# }}}

# Resolve a registered recipe through its explicit execution-policy mapping
# while leaving unregistered custom backends responsible for their own physical
# contract.
# epwphys__recipe_policy {{{
epwphys__recipe_policy <- function(recipe) {
    if (!inherits(recipe, "epw_morph_recipe")) {
        cli::cli_abort("`recipe` must be created by {.fn epw_morph_recipe}.")
    }
    spec <- morpher__recipe_spec(recipe)
    if (is.null(spec)) {
        hook <- weather_method__capability(recipe, "physical_policy_hook")
        if (is.function(hook)) {
            policy_name <- hook(recipe)
            if (!is.null(policy_name) && length(policy_name)) {
                return(epwphys__policy(policy_name))
            }
        }
        return(NULL)
    }
    name <- unname(spec@physical_policies[[recipe$policy]])
    if (is.null(name) || !length(name)) {
        cli::cli_abort(
            "Registered recipe {.val {spec@name}} has no EPW physical policy for execution policy {.val {recipe$policy}}."
        )
    }
    epwphys__policy(name)
}
# }}}

# Evaluate the ASHRAE saturation-vapour-pressure correlation in logarithmic
# form. Separate ice and liquid-water coefficients meet at the triple point.
# epwphys__psychro_ln_pws {{{
epwphys__psychro_ln_pws <- function(t_c) {
    t_k <- as.numeric(t_c) + 273.15
    out <- rep(NA_real_, length(t_k))
    # Guard missing temperatures before logical indexing so NA values propagate
    # cleanly instead of raising subscripted-assignment errors.
    valid <- !is.na(t_k)
    ice <- valid & t_k <= 273.16
    liquid <- valid & t_k > 273.16
    if (any(ice)) {
        out[ice] <- -5.6745359e3 /
            t_k[ice] +
            6.3925247 -
            9.677843e-3 * t_k[ice] +
            6.2215701e-7 * t_k[ice]^2 +
            2.0747825e-9 * t_k[ice]^3 -
            9.484024e-13 * t_k[ice]^4 +
            4.1635019 * log(t_k[ice])
    }
    if (any(liquid)) {
        out[liquid] <- -5.8002206e3 /
            t_k[liquid] +
            1.3914993 -
            4.8640239e-2 * t_k[liquid] +
            4.1764768e-5 * t_k[liquid]^2 -
            1.4452093e-8 * t_k[liquid]^3 +
            6.5459673 * log(t_k[liquid])
    }
    out
}
# }}}

# Differentiate the ASHRAE saturation-pressure equation for the vectorised
# Newton iteration used by the dew-point inverse.
# epwphys__psychro_d_ln_pws {{{
epwphys__psychro_d_ln_pws <- function(t_c) {
    t_k <- as.numeric(t_c) + 273.15
    out <- rep(NA_real_, length(t_k))
    # Guard missing temperatures before logical indexing so NA values propagate
    # cleanly instead of raising subscripted-assignment errors.
    valid <- !is.na(t_k)
    ice <- valid & t_k <= 273.16
    liquid <- valid & t_k > 273.16
    if (any(ice)) {
        out[ice] <- 5.6745359e3 /
            t_k[ice]^2 -
            9.677843e-3 +
            2 * 6.2215701e-7 * t_k[ice] +
            3 * 2.0747825e-9 * t_k[ice]^2 -
            4 * 9.484024e-13 * t_k[ice]^3 +
            4.1635019 / t_k[ice]
    }
    if (any(liquid)) {
        out[liquid] <- 5.8002206e3 /
            t_k[liquid]^2 -
            4.8640239e-2 +
            2 * 4.1764768e-5 * t_k[liquid] -
            3 * 1.4452093e-8 * t_k[liquid]^2 +
            6.5459673 / t_k[liquid]
    }
    out
}
# }}}

# Derive relative humidity from specific humidity, air temperature in kelvin,
# and station pressure through the exact moist-air vapour-pressure relation.
# epwphys__hurs_from_huss_si {{{
epwphys__hurs_from_huss_si <- function(huss, tas, ps) {
    huss <- as.numeric(huss)
    tas <- as.numeric(tas)
    ps <- as.numeric(ps)
    valid <- is.na(huss) | (is.finite(huss) & huss >= 0 & huss < 1)
    valid <- valid &
        (is.na(tas) | (is.finite(tas) & tas >= 173.15 & tas <= 473.15))
    valid <- valid & (is.na(ps) | (is.finite(ps) & ps > 0))
    if (!all(valid)) {
        cli::cli_abort(
            paste(
                "Cannot derive hurs because huss, tas, or ps contains values",
                "outside the supported physical range."
            ),
            class = "epwshiftr_hurs_derivation_error"
        )
    }

    # Epsilon is the molecular-weight ratio of dry air to water vapour used by
    # ASHRAE psychrometric relations; sea-level pressure is invalid here.
    epsilon <- 0.621945
    vapour_pressure <- huss * ps / (epsilon + (1 - epsilon) * huss)
    saturation_pressure <- exp(epwphys__psychro_ln_pws(tas - 273.15))
    100 * vapour_pressure / saturation_pressure
}
# }}}

# Convert dry-bulb temperature, relative humidity, and station pressure to
# specific humidity using the same exact moist-air relation.
# epwphys__huss_from_rh_si {{{
epwphys__huss_from_rh_si <- function(t_c, rh, ps) {
    t_c <- as.numeric(t_c)
    rh <- pmin(100, pmax(0, as.numeric(rh))) / 100
    ps <- as.numeric(ps)
    saturation_pressure <- exp(epwphys__psychro_ln_pws(t_c))
    vapour_pressure <- pmin(ps * (1 - 1e-12), rh * saturation_pressure)
    epsilon <- 0.621945
    epsilon * vapour_pressure / (ps - (1 - epsilon) * vapour_pressure)
}
# }}}

# Evaluate saturation specific humidity at the projected temperature and
# station pressure so harmonized policies can cap supersaturated targets.
# epwphys__saturation_huss_si {{{
epwphys__saturation_huss_si <- function(t_c, ps) {
    t_c <- as.numeric(t_c)
    ps <- as.numeric(ps)
    saturation_pressure <- pmin(
        ps * (1 - 1e-12),
        exp(epwphys__psychro_ln_pws(t_c))
    )
    epsilon <- 0.621945
    epsilon * saturation_pressure / (ps - (1 - epsilon) * saturation_pressure)
}
# }}}

# Solve vapour pressure = RH * saturation pressure for dew point using a
# bounded Newton iteration over the ASHRAE correlation validity range.
# epwphys__dew_point_from_rh {{{
epwphys__dew_point_from_rh <- function(t_c, rh) {
    t_c <- as.numeric(t_c)
    rh <- as.numeric(rh)
    if (!length(t_c) || !length(rh)) {
        return(numeric(0))
    }
    n <- max(length(t_c), length(rh))
    if (length(t_c) != n) {
        t_c <- rep_len(t_c, n)
    }
    if (length(rh) != n) {
        rh <- rep_len(rh, n)
    }

    dew <- rep(NA_real_, n)
    # Restrict Newton iteration to finite inputs so NA, NaN, Inf, and -Inf
    # propagate as NA_real_ without missing-value convergence errors or warnings.
    valid <- is.finite(t_c) & is.finite(rh)
    if (any(valid)) {
        t_v <- t_c[valid]
        rh_v <- pmin(1, pmax(rh[valid], .Machine$double.eps))
        target_v <- log(rh_v) + epwphys__psychro_ln_pws(t_v)
        dew_v <- pmin(t_v, 100)
        for (i in seq_len(20L)) {
            step <- (epwphys__psychro_ln_pws(dew_v) - target_v) /
                epwphys__psychro_d_ln_pws(dew_v)
            updated <- pmin(t_v, pmax(-100, pmin(200, dew_v - step)))
            diff <- abs(updated - dew_v)
            if (all(is.finite(diff) & diff <= 1e-9)) {
                dew_v <- updated
                break
            }
            dew_v <- updated
        }
        dew[valid] <- dew_v
    }
    dew
}
# }}}

# Clip a finite vector with the package-wide EPW field specification and
# report how many values changed under the selected policy.
# epwphys__bound_field {{{
epwphys__bound_field <- function(value, field, upper = NULL) {
    spec <- EPW_FILE_FIELD_SPECS[[field]]
    if (is.null(spec)) {
        cli::cli_abort(
            "EPW field {.val {field}} has no physical specification."
        )
    }
    lower <- spec$minimum
    if (is.null(upper)) {
        upper <- spec$maximum
    }
    value <- as.numeric(value)
    bounded <- pmin(upper, pmax(lower, value))
    list(
        value = bounded,
        clipped = as.integer(sum(
            abs(bounded - value) > sqrt(.Machine$double.eps),
            na.rm = TRUE
        ))
    )
}
# }}}

# Preserve the baseline opaque-to-total cloud fraction after a method changes
# total sky cover. The half-cover fallback retains established Belcher behavior
# for a known baseline row whose total cover is zero. Missing cloud fields stay
# missing: an unknown opaque fraction must not become an invented half-cover value.
# epwphys__opaque_sky_cover {{{
epwphys__opaque_sky_cover <- function(
    total,
    baseline_total,
    baseline_opaque,
    fallback_fraction = 0.5,
    integer = TRUE
) {
    total <- as.numeric(total)
    baseline_total <- as.numeric(baseline_total)
    baseline_opaque <- as.numeric(baseline_opaque)
    checkmate::assert_number(
        fallback_fraction,
        lower = 0,
        upper = 1,
        finite = TRUE
    )
    checkmate::assert_flag(integer)
    lengths <- c(length(total), length(baseline_total), length(baseline_opaque))
    if (
        collapse::fnunique(lengths) != 1L ||
            any(is.infinite(c(total, baseline_total, baseline_opaque))) ||
            any(is.nan(c(total, baseline_total, baseline_opaque)))
    ) {
        cli::cli_abort(
            "Total and opaque sky-cover vectors must have matching lengths and finite or missing values."
        )
    }
    known <- is.finite(total) &
        is.finite(baseline_total) &
        is.finite(baseline_opaque)
    fraction <- data.table::fifelse(
        baseline_total[known] > .Machine$double.eps,
        baseline_opaque[known] / baseline_total[known],
        fallback_fraction
    )
    opaque <- rep.int(NA_real_, length(total))
    opaque[known] <- pmin(total[known], pmax(0, total[known] * fraction))
    if (isTRUE(integer)) {
        opaque <- as.integer(round(opaque))
        opaque <- pmin(as.integer(round(total)), opaque)
    }
    opaque
}
# }}}

# Close a method-defined specific-humidity target and retain the unclipped,
# saturation, closed, RH, dew-point, and status states for method diagnostics.
# epwphys__close_specific_humidity {{{
epwphys__close_specific_humidity <- function(
    temperature,
    pressure,
    target_specific_humidity,
    bound_dew_point = FALSE
) {
    checkmate::assert_flag(bound_dew_point)
    temperature <- as.numeric(temperature)
    pressure <- as.numeric(pressure)
    target <- as.numeric(target_specific_humidity)
    if (
        collapse::fnunique(c(
            length(temperature),
            length(pressure),
            length(target)
        )) !=
            1L
    ) {
        cli::cli_abort(
            "Temperature, pressure, and target specific humidity must have equal lengths."
        )
    }
    valid <- is.finite(temperature) &
        is.finite(pressure) &
        pressure > 0 &
        is.finite(target)
    saturation <- rep.int(NA_real_, length(target))
    specific <- rep.int(NA_real_, length(target))
    relative <- rep.int(NA_real_, length(target))
    dew <- rep.int(NA_real_, length(target))
    status <- rep.int("missing", length(target))
    if (any(valid)) {
        saturation[valid] <- epwphys__saturation_huss_si(
            temperature[valid],
            pressure[valid]
        )
        specific[valid] <- pmin(
            saturation[valid],
            pmax(0, target[valid])
        )
        status[valid] <- "ok"
        status[valid & target < 0] <- "zero_clipped"
        status[valid & target > saturation] <- "saturation_clipped"
        relative[valid] <- epwphys__hurs_from_huss_si(
            specific[valid],
            temperature[valid] + 273.15,
            pressure[valid]
        )
        relative[valid] <- pmin(100, pmax(0, relative[valid]))
        dew[valid] <- epwphys__dew_point_from_rh(
            temperature[valid],
            pmax(relative[valid], .Machine$double.eps) / 100
        )
        dew[valid] <- pmin(dew[valid], temperature[valid])
    }
    dew_raw <- dew
    dew_clipped <- 0L
    if (isTRUE(bound_dew_point)) {
        bounded <- epwphys__bound_field(dew, "dew_point_temperature")
        dew <- pmin(temperature, bounded$value)
        dew_clipped <- as.integer(sum(
            abs(dew - dew_raw) > 1e-9,
            na.rm = TRUE
        ))
    }
    list(
        relative_humidity = relative,
        dew_point_temperature = dew,
        target_specific_humidity = target,
        specific_humidity = specific,
        saturation_specific_humidity = saturation,
        status = status,
        zero_clipped = as.integer(sum(status == "zero_clipped")),
        saturation_clipped = as.integer(sum(
            status == "saturation_clipped"
        )),
        dew_point_clipped = dew_clipped
    )
}
# }}}

# Preserve baseline specific humidity across a projected temperature/pressure
# state, leaving invalid baseline rows unchanged for legacy EPW compatibility.
# epwphys__preserve_specific_humidity {{{
epwphys__preserve_specific_humidity <- function(template, weather) {
    required <- c(
        "dry_bulb_temperature",
        "relative_humidity",
        "dew_point_temperature",
        "atmospheric_pressure"
    )
    missing <- setdiff(required, intersect(names(template), names(weather)))
    if (length(missing)) {
        cli::cli_abort(
            "Specific-humidity preservation requires EPW field(s): {.val {missing}}."
        )
    }
    baseline_temperature <- as.numeric(template[["dry_bulb_temperature"]])
    baseline_rh <- as.numeric(template[["relative_humidity"]])
    baseline_pressure <- as.numeric(template[["atmospheric_pressure"]])
    temperature <- as.numeric(weather[["dry_bulb_temperature"]])
    pressure <- as.numeric(weather[["atmospheric_pressure"]])
    valid <- is.finite(baseline_temperature) &
        is.finite(baseline_rh) &
        baseline_rh >= 0 &
        baseline_rh <= 100 &
        is.finite(baseline_pressure) &
        baseline_pressure > 0 &
        is.finite(temperature) &
        is.finite(pressure) &
        pressure > 0
    baseline_huss <- rep.int(NA_real_, nrow(template))
    baseline_huss[valid] <- epwphys__huss_from_rh_si(
        baseline_temperature[valid],
        baseline_rh[valid],
        baseline_pressure[valid]
    )
    closed <- epwphys__close_specific_humidity(
        temperature,
        pressure,
        baseline_huss
    )
    closed$baseline_specific_humidity <- baseline_huss
    closed$status[valid & closed$status == "ok"] <- "inherited"
    closed$status[!valid] <- "missing_baseline_state"
    closed
}
# }}}

# Close a relative-humidity target against projected dry-bulb temperature and
# optionally apply the strict bounds used by absolute model fields.
# epwphys__close_relative_humidity {{{
epwphys__close_relative_humidity <- function(
    temperature,
    relative_humidity,
    clip_relative = FALSE,
    bound_dew_point = FALSE
) {
    checkmate::assert_flag(clip_relative)
    checkmate::assert_flag(bound_dew_point)
    temperature <- as.numeric(temperature)
    relative_raw <- as.numeric(relative_humidity)
    relative <- if (isTRUE(clip_relative)) {
        epwphys__bound_field(
            relative_raw,
            "relative_humidity",
            upper = 100
        )
    } else {
        list(value = relative_raw, clipped = 0L)
    }
    dew_raw <- epwphys__dew_point_from_rh(
        temperature,
        pmax(relative$value, .Machine$double.eps) / 100
    )
    dew <- pmin(dew_raw, temperature)
    if (isTRUE(bound_dew_point)) {
        bounded <- epwphys__bound_field(dew, "dew_point_temperature")
        dew <- pmin(temperature, bounded$value)
    }
    list(
        relative_humidity = relative$value,
        dew_point_temperature = dew,
        relative_humidity_clipped = relative$clipped,
        dew_point_clipped = as.integer(sum(
            abs(dew - dew_raw) > 1e-9,
            na.rm = TRUE
        ))
    )
}
# }}}

# Enforce the EPW shortwave identity jointly. Optional night-time zeroing and
# extraterrestrial horizontal irradiance capping are selected by policy because
# legacy Belcher behavior must remain reproducible.
# epwphys__close_shortwave {{{
epwphys__close_shortwave <- function(
    global_horizontal,
    diffuse_horizontal,
    geometry,
    zero_night = FALSE,
    cap_etr = FALSE
) {
    checkmate::assert_flag(zero_night)
    checkmate::assert_flag(cap_etr)
    global_raw <- as.numeric(global_horizontal)
    diffuse_raw <- as.numeric(diffuse_horizontal)
    missing_global <- is.na(global_raw)
    global <- pmax(0, global_raw)
    diffuse <- pmax(0, diffuse_raw)
    projection <- as.numeric(geometry[["effective_solar_projection"]])
    ext_direct <- pmax(
        0,
        as.numeric(geometry[["extraterrestrial_direct_normal_radiation"]])
    )
    ext_horizontal <- pmax(
        0,
        as.numeric(geometry[["extraterrestrial_horizontal_radiation"]])
    )
    daylight <- is.finite(projection) & projection > 1e-8
    night_changed <- 0L
    if (isTRUE(zero_night)) {
        night_changed <- as.integer(sum(
            !missing_global & !daylight & (global > 0 | diffuse > 0),
            na.rm = TRUE
        ))
        global[!missing_global & !daylight] <- 0
        diffuse[!missing_global & !daylight] <- 0
    }
    etr_clipped <- 0L
    if (isTRUE(cap_etr)) {
        over_etr <- !missing_global &
            is.finite(ext_horizontal) &
            global > ext_horizontal
        etr_clipped <- as.integer(sum(over_etr))
        if (any(over_etr)) {
            global[over_etr] <- ext_horizontal[over_etr]
        }
    }
    diffuse_above_global <- daylight & diffuse > global
    constrained_diffuse <- pmin(global, diffuse)

    # Beam energy is limited before deriving DNI so the horizontal identity
    # remains exact after the extraterrestrial-direct constraint is applied.
    beam_horizontal <- pmax(0, global - constrained_diffuse)
    max_beam_horizontal <- projection * ext_direct
    beam_horizontal <- pmin(beam_horizontal, max_beam_horizontal)
    no_projection <- !is.finite(projection) |
        projection <= .Machine$double.eps
    beam_horizontal[no_projection] <- 0
    closed_diffuse <- global - beam_horizontal
    direct <- data.table::fifelse(
        no_projection,
        0,
        beam_horizontal / projection
    )
    direct <- pmin(ext_direct, pmax(0, direct))
    if (any(missing_global)) {
        global[missing_global] <- NA_real_
        closed_diffuse[missing_global] <- NA_real_
        direct[missing_global] <- NA_real_
    }
    closure_error <- global - (closed_diffuse + direct * pmax(projection, 0))
    finite_error <- is.finite(closure_error)
    list(
        ghi = global,
        dhi = closed_diffuse,
        dni = direct,
        night_values_zeroed = night_changed,
        etr_global_clipped = etr_clipped,
        negative_global_clipped = as.integer(sum(global_raw < 0, na.rm = TRUE)),
        negative_diffuse_clipped = as.integer(sum(
            diffuse_raw < 0,
            na.rm = TRUE
        )),
        diffuse_above_global_clipped = as.integer(sum(
            diffuse_above_global,
            na.rm = TRUE
        )),
        excess_beam_reallocated = as.integer(sum(
            closed_diffuse - constrained_diffuse > 1e-9,
            na.rm = TRUE
        )),
        maximum_closure_error = if (any(finite_error)) {
            max(abs(closure_error[finite_error]))
        } else {
            0
        }
    )
}
# }}}

# Overlay method-provided EPW-native fields while preserving the template's
# row order, column types, and undeclared weather fields.
# epwphys__overlay_fields {{{
epwphys__overlay_fields <- function(template, fields) {
    weather <- data.table::as.data.table(data.table::copy(template))
    for (field in names(fields)) {
        data.table::set(weather, j = field, value = fields[[field]])
    }
    weather
}
# }}}

# Identify row-level humidity and pressure inconsistencies without correcting a
# paper-faithful result. Retaining the masks lets method adapters combine the
# shared checks with method-specific diagnostics without repeating equations.
# epwphys__inconsistency_state {{{
epwphys__inconsistency_state <- function(weather) {
    rows <- nrow(weather)
    required <- c(
        "dry_bulb_temperature",
        "relative_humidity",
        "dew_point_temperature"
    )
    humidity <- rep.int(FALSE, rows)
    if (all(required %in% names(weather))) {
        humidity <- weather[["relative_humidity"]] < 0 |
            weather[["relative_humidity"]] > 100 |
            weather[["dew_point_temperature"]] >
                weather[["dry_bulb_temperature"]]
        humidity[is.na(humidity)] <- TRUE
    }

    pressure <- rep.int(FALSE, rows)
    if ("atmospheric_pressure" %in% names(weather)) {
        pressure <- weather[["atmospheric_pressure"]] <= 0
        pressure[is.na(pressure)] <- TRUE
    }

    list(
        humidity = humidity,
        pressure = pressure,
        thermodynamic = humidity | pressure
    )
}
# }}}

# Convert eastward and northward wind components to scalar speed and the
# meteorological direction from which the wind originates.
# epwphys__wind_from_components {{{
epwphys__wind_from_components <- function(eastward, northward) {
    eastward <- as.numeric(eastward)
    northward <- as.numeric(northward)
    if (
        length(eastward) != length(northward) ||
            any(!is.finite(eastward)) ||
            any(!is.finite(northward))
    ) {
        cli::cli_abort(
            "Wind components must contain matching finite numeric values."
        )
    }
    speed <- sqrt(eastward^2 + northward^2)
    direction <- (atan2(-eastward, -northward) * 180 / pi) %% 360
    # Direction is conventionally set to zero for calm conditions, where an
    # angle would otherwise be undefined.
    direction[speed <= sqrt(.Machine$double.eps)] <- 0
    list(speed = speed, direction = direction)
}
# }}}

# Apply one temperature-only candidate through the shared physical boundary.
# Method adapters retain policy selection and all method-specific diagnostics.
# epwphys__apply_temperature {{{
epwphys__apply_temperature <- function(
    template,
    temperature,
    policy,
    adapter
) {
    checkmate::assert_string(adapter, min.chars = 1L)
    epwphys__apply(
        EpwPhysicalRequest(
            template = template,
            fields = list(dry_bulb_temperature = temperature),
            provenance = list(adapter = adapter)
        ),
        policy
    )
}
# }}}

# Apply one validated policy to a method-neutral request. Method adapters own
# statistical transforms; this executor owns only EPW physical interpretation.
# epwphys__apply {{{
epwphys__apply <- function(request, policy) {
    if (!S7::S7_inherits(request, EpwPhysicalRequest)) {
        cli::cli_abort("`request` must be an EpwPhysicalRequest object.")
    }
    if (!S7::S7_inherits(policy, EpwPhysicalPolicy)) {
        cli::cli_abort("`policy` must be an EpwPhysicalPolicy object.")
    }
    weather <- epwphys__overlay_fields(request@template, request@fields)
    corrections <- list(
        temperature_clipped = 0L,
        pressure_clipped = 0L,
        humidity_saturation_clipped = 0L,
        specific_humidity_clipped = 0L,
        dew_point_clipped = 0L,
        wind_speed_clipped = 0L,
        total_sky_cover_clipped = 0L,
        opaque_sky_cover_clipped = 0L,
        radiation_night_values_zeroed = 0L,
        radiation_negative_global_clipped = 0L,
        radiation_negative_diffuse_clipped = 0L,
        radiation_diffuse_above_global_clipped = 0L,
        radiation_excess_beam_reallocated = 0L,
        radiation_maximum_closure_error = 0,
        infrared_negative_clipped = 0L,
        humidity_inconsistent = 0L
    )
    for (field in intersect(policy@bounded_fields, names(request@fields))) {
        bounded <- epwphys__bound_field(weather[[field]], field)
        # EPW sky-cover fields occupy a discrete 0-10 lattice. Preserve that
        # storage contract after generic numeric boundary enforcement.
        if (field %in% c("total_sky_cover", "opaque_sky_cover")) {
            bounded$value <- as.integer(round(bounded$value))
        }
        data.table::set(weather, j = field, value = bounded$value)
        correction <- switch(
            field,
            dry_bulb_temperature = "temperature_clipped",
            atmospheric_pressure = "pressure_clipped",
            horizontal_infrared_radiation_intensity_from_sky = "infrared_negative_clipped",
            total_sky_cover = "total_sky_cover_clipped",
            opaque_sky_cover = "opaque_sky_cover_clipped",
            NULL
        )
        if (!is.null(correction)) {
            corrections[[correction]] <- bounded$clipped
        }
    }
    if (
        all(
            c("total_sky_cover", "opaque_sky_cover") %in%
                names(request@fields)
        )
    ) {
        opaque_raw <- weather[["opaque_sky_cover"]]
        opaque <- pmin(weather[["total_sky_cover"]], opaque_raw)
        corrections$opaque_sky_cover_clipped <-
            corrections$opaque_sky_cover_clipped +
            as.integer(sum(opaque != opaque_raw, na.rm = TRUE))
        data.table::set(
            weather,
            j = "opaque_sky_cover",
            value = as.integer(opaque)
        )
    }

    state <- list()
    if (identical(policy@humidity, "preserve_specific_humidity")) {
        humidity <- epwphys__preserve_specific_humidity(
            request@template,
            weather
        )
        valid <- humidity$status != "missing_baseline_state"
        data.table::set(
            weather,
            i = which(valid),
            j = "relative_humidity",
            value = humidity$relative_humidity[valid]
        )
        data.table::set(
            weather,
            i = which(valid),
            j = "dew_point_temperature",
            value = humidity$dew_point_temperature[valid]
        )
        corrections$humidity_saturation_clipped <-
            humidity$saturation_clipped
        corrections$specific_humidity_clipped <-
            humidity$saturation_clipped
        state$humidity <- humidity
    } else if (identical(policy@humidity, "specific_humidity_target")) {
        target <- request@humidity$target_specific_humidity
        humidity <- epwphys__close_specific_humidity(
            weather[["dry_bulb_temperature"]],
            weather[["atmospheric_pressure"]],
            target
        )
        if (
            identical(policy@missing_action, "error") &&
                any(humidity$status == "missing")
        ) {
            cli::cli_abort(
                "Specific-humidity closure requires finite temperature, pressure, and target values."
            )
        }
        data.table::set(
            weather,
            j = "relative_humidity",
            value = humidity$relative_humidity
        )
        data.table::set(
            weather,
            j = "dew_point_temperature",
            value = humidity$dew_point_temperature
        )
        corrections$humidity_saturation_clipped <-
            humidity$saturation_clipped
        corrections$specific_humidity_clipped <-
            humidity$zero_clipped + humidity$saturation_clipped
        state$humidity <- humidity
    } else if (identical(policy@humidity, "absolute")) {
        sources <- intersect(
            c("relative_humidity", "target_specific_humidity"),
            names(request@humidity)
        )
        if (length(sources) != 1L) {
            cli::cli_abort(
                "Absolute EPW physics requires exactly one humidity source."
            )
        }
        if (identical(sources, "relative_humidity")) {
            humidity <- epwphys__close_relative_humidity(
                weather[["dry_bulb_temperature"]],
                request@humidity$relative_humidity,
                clip_relative = TRUE,
                bound_dew_point = TRUE
            )
            corrections$humidity_saturation_clipped <-
                humidity$relative_humidity_clipped
        } else {
            target <- as.numeric(request@humidity$target_specific_humidity)
            if (any(!is.finite(target) | target < 0 | target >= 1)) {
                cli::cli_abort(
                    "Mapped `huss` must stay in the physical interval [0, 1)."
                )
            }
            humidity <- epwphys__close_specific_humidity(
                weather[["dry_bulb_temperature"]],
                weather[["atmospheric_pressure"]],
                target,
                bound_dew_point = TRUE
            )
            corrections$humidity_saturation_clipped <-
                humidity$saturation_clipped
            corrections$specific_humidity_clipped <-
                humidity$saturation_clipped
        }
        data.table::set(
            weather,
            j = "relative_humidity",
            value = humidity$relative_humidity
        )
        data.table::set(
            weather,
            j = "dew_point_temperature",
            value = humidity$dew_point_temperature
        )
        corrections$dew_point_clipped <- humidity$dew_point_clipped
        state$humidity <- humidity
    }

    if (identical(policy@wind, "absolute")) {
        has_speed <- identical(names(request@wind), "speed")
        has_directed_speed <- setequal(
            names(request@wind),
            c("speed", "direction")
        )
        has_vector <- setequal(names(request@wind), c("eastward", "northward"))
        if (sum(c(has_speed, has_directed_speed, has_vector)) != 1L) {
            cli::cli_abort(
                paste(
                    "Absolute EPW physics requires scalar speed, directed",
                    "scalar speed, or paired vector wind."
                )
            )
        }
        if (has_speed || has_directed_speed) {
            speed_raw <- request@wind$speed
            if (has_directed_speed) {
                direction <- as.numeric(request@wind$direction)
                if (any(!is.finite(direction))) {
                    cli::cli_abort(
                        "Supplied wind direction must contain finite values."
                    )
                }
                direction <- direction %% 360
                direction_policy <- "supplied_wind_direction"
            } else {
                direction <- as.numeric(request@template[["wind_direction"]])
                direction_policy <- "inherit_epw_template"
            }
        } else {
            vector <- epwphys__wind_from_components(
                request@wind$eastward,
                request@wind$northward
            )
            speed_raw <- vector$speed
            direction <- vector$direction
            direction_policy <- "derive_from_uas_vas"
        }
        speed <- epwphys__bound_field(speed_raw, "wind_speed")
        data.table::set(weather, j = "wind_speed", value = speed$value)
        data.table::set(weather, j = "wind_direction", value = direction)
        corrections$wind_speed_clipped <- speed$clipped
        state$wind <- list(
            speed = speed$value,
            direction = direction,
            direction_policy = direction_policy
        )
    }

    if (identical(policy@shortwave, "absolute")) {
        if (
            !setequal(
                names(request@shortwave),
                c("global_horizontal", "diffuse_horizontal")
            ) ||
                is.null(request@geometry)
        ) {
            cli::cli_abort(
                "Absolute EPW physics requires GHI, DHI, and solar geometry."
            )
        }
        radiation <- epwphys__close_shortwave(
            request@shortwave$global_horizontal,
            request@shortwave$diffuse_horizontal,
            request@geometry,
            zero_night = TRUE
        )
        data.table::set(
            weather,
            j = "global_horizontal_radiation",
            value = radiation$ghi
        )
        data.table::set(
            weather,
            j = "diffuse_horizontal_radiation",
            value = radiation$dhi
        )
        data.table::set(
            weather,
            j = "direct_normal_radiation",
            value = radiation$dni
        )
        corrections$radiation_night_values_zeroed <-
            radiation$night_values_zeroed
        corrections$radiation_negative_global_clipped <-
            radiation$negative_global_clipped
        corrections$radiation_negative_diffuse_clipped <-
            radiation$negative_diffuse_clipped
        corrections$radiation_diffuse_above_global_clipped <-
            radiation$diffuse_above_global_clipped
        corrections$radiation_excess_beam_reallocated <-
            radiation$excess_beam_reallocated
        corrections$radiation_maximum_closure_error <-
            radiation$maximum_closure_error
        state$radiation <- radiation
    }

    if (isTRUE(policy@diagnose_inconsistency)) {
        inconsistency <- epwphys__inconsistency_state(weather)
        corrections$humidity_inconsistent <-
            as.integer(sum(inconsistency$humidity))
        state$inconsistency <- inconsistency
    }
    EpwPhysicalResult(
        weather = weather[],
        policy = policy,
        state = state,
        corrections = corrections,
        provenance = c(
            list(physical_policy = policy@name),
            request@provenance
        )
    )
}
# }}}

# Apply one physical policy independently to every complete weather case while
# preserving the original cross-case row order used by Belcher backends.
# epwphys__apply_groups {{{
epwphys__apply_groups <- function(
    weather,
    policy,
    group_columns = character(),
    expected_rows = NULL
) {
    weather <- data.table::as.data.table(data.table::copy(weather))
    checkmate::assert_subset(group_columns, names(weather))
    checkmate::assert_count(expected_rows, positive = TRUE, null.ok = TRUE)
    n <- nrow(weather)
    if (!n) {
        return(list(weather = weather[], results = list()))
    }
    if (!length(group_columns)) {
        if (!is.null(expected_rows) && n != expected_rows) {
            cli::cli_abort(
                "EPW physical case contains {n} rows; expected {expected_rows}."
            )
        }
        res <- epwphys__apply(
            EpwPhysicalRequest(template = weather),
            policy
        )
        return(list(weather = res@weather, results = list(res)))
    }
    g <- collapse::GRP(
        collapse::get_vars(weather, group_columns),
        sort = FALSE,
        return.groups = FALSE,
        return.order = FALSE
    )
    if (g$N.groups == 1L) {
        if (!is.null(expected_rows) && n != expected_rows) {
            cli::cli_abort(
                "EPW physical case contains {n} rows; expected {expected_rows}."
            )
        }
        res <- epwphys__apply(
            EpwPhysicalRequest(template = weather),
            policy
        )
        return(list(weather = res@weather, results = list(res)))
    }
    data.table::set(
        weather,
        j = ".epwphys_order",
        value = seq_len(n)
    )
    rows <- collapse::gsplit(seq_len(n), g, use.g.names = FALSE)
    results <- lapply(rows, function(index) {
        if (!is.null(expected_rows) && length(index) != expected_rows) {
            cli::cli_abort(
                "EPW physical case contains {length(index)} rows; expected {expected_rows}."
            )
        }
        subset_dt <- collapse::ss(weather, index, check = FALSE) |>
            data.table::copy() |>
            data.table::setDT()
        epwphys__apply(
            EpwPhysicalRequest(template = subset_dt),
            policy
        )
    })
    output <- data.table::rbindlist(
        lapply(results, function(result) {
            result@weather
        }),
        use.names = TRUE,
        fill = TRUE
    )
    data.table::setorderv(output, ".epwphys_order")
    data.table::set(output, j = ".epwphys_order", value = NULL)
    list(weather = output[], results = results)
}
# }}}

# Shared EPW location and interval-solar helpers
# morpher__epw_location_numeric {{{
morpher__epw_location_numeric <- function(epw, names, default = NA_real_) {
    loc <- tryCatch(epw$location(), error = function(e) NULL)
    if (is.null(loc)) {
        return(default)
    }
    for (name in names) {
        if (name %in% names(loc)) {
            value <- suppressWarnings(as.numeric(loc[[name]][[1L]]))
            if (length(value) && !is.na(value) && is.finite(value)) {
                return(value)
            }
        }
    }
    default
}
# }}}

# Extract numeric site latitude, longitude, and timezone tuple from an EpwFile.
# morpher__epw_location {{{
morpher__epw_location <- function(epw) {
    list(
        latitude = morpher__epw_location_numeric(
            epw,
            c("latitude", "lat", "N2_latitude")
        ),
        longitude = morpher__epw_location_numeric(
            epw,
            c("longitude", "lon", "N3_longitude")
        ),
        timezone = morpher__epw_location_numeric(
            epw,
            c("time_zone", "timezone", "N4_time_zone"),
            default = 0
        )
    )
}
# }}}

# Integrate solar geometry at one-minute midpoints over the EPW interval that
# precedes each record time. Irradiance multiplied by 1/60 hour yields the
# Wh/m2 values required by EPW N10 and N11.
# solar__epw_interval_geometry {{{
solar__epw_interval_geometry <- function(
    data,
    latitude,
    longitude,
    timezone,
    solar_constant = 1367
) {
    n <- nrow(data)
    if (!n) {
        return(data.table::data.table())
    }
    latitude <- as.numeric(latitude)
    longitude <- as.numeric(longitude)
    timezone <- as.numeric(timezone)
    if (!is.finite(latitude) || !is.finite(longitude) || !is.finite(timezone)) {
        cli::cli_abort(
            "EPW LOCATION must provide finite latitude, longitude, and time zone for enhanced solar geometry."
        )
    }

    year_i <- as.integer(data$year)
    month_i <- as.integer(data$month)
    day_i <- as.integer(data$day)
    hour_num <- as.numeric(data$hour)

    # Deduplicate (year, month, day, hour) before minute-midpoint integration so
    # stacked multi-case EPW tables evaluate at most one calendar year instead
    # of allocating N x 60 dense matrices across every case.
    fast_key <- !anyNA(year_i) &&
        !anyNA(month_i) &&
        !anyNA(day_i) &&
        !anyNA(hour_num) &&
        min(year_i) >= 0L &&
        max(year_i) <= 9999L &&
        min(month_i) >= 1L &&
        max(month_i) <= 12L &&
        min(day_i) >= 1L &&
        max(day_i) <= 31L
    if (fast_key) {
        hour_i <- as.integer(hour_num)
        fast_key <- all(hour_i == hour_num) &&
            min(hour_i) >= 0L &&
            max(hour_i) <= 24L
    }

    key_input <- if (fast_key) {
        ((year_i * 13L + month_i) * 32L + day_i) * 25L + hour_i
    } else {
        list(year_i, month_i, day_i, hour_num)
    }
    g_key <- collapse::GRP(
        key_input,
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    uniq_pos <- g_key$group.starts
    m <- g_key$N.groups
    expand_needed <- m < n
    back_idx <- if (expand_needed) {
        g_key$group.id
    } else {
        NULL
    }

    u_year <- year_i[uniq_pos]
    u_month <- month_i[uniq_pos]
    u_day <- day_i[uniq_pos]
    u_hour <- hour_num[uniq_pos]

    # Compute day-of-year arithmetically for valid Gregorian dates and fall back
    # to as.Date() when any date is missing or outside calendar bounds.
    regular_date <- !anyNA(u_year) &&
        !anyNA(u_month) &&
        !anyNA(u_day) &&
        min(u_year) >= 1L &&
        max(u_year) <= 9999L &&
        min(u_month) >= 1L &&
        max(u_month) <= 12L
    if (regular_date) {
        leap <- u_year %% 4L == 0L &
            (u_year %% 100L != 0L | u_year %% 400L == 0L)
        month_days <- c(
            31L,
            28L,
            31L,
            30L,
            31L,
            30L,
            31L,
            31L,
            30L,
            31L,
            30L,
            31L
        )
        regular_date <- all(
            u_day >= 1L & u_day <= month_days[u_month] + (u_month == 2L & leap)
        )
    }
    day_of_year <- if (regular_date) {
        month_start <- c(
            0L,
            31L,
            59L,
            90L,
            120L,
            151L,
            181L,
            212L,
            243L,
            273L,
            304L,
            334L
        )
        month_start[u_month] + u_day + as.integer(u_month > 2L & leap)
    } else {
        as.integer(format(
            as.Date(sprintf("%04d-%02d-%02d", u_year, u_month, u_day)),
            "%j"
        ))
    }

    # Spencer's Fourier series supplies Earth-Sun distance, declination, and
    # equation of time at every minute midpoint without external dependencies.
    minute_midpoint <- (seq_len(60L) - 0.5) / 60
    base_hour <- u_hour - 1
    day_minus_1 <- day_of_year - 1
    two_pi_365 <- 2 * pi / 365
    lon_tz_offset <- 4 * (longitude - 15 * timezone)
    latitude_radian <- solar__radians(latitude)

    horizontal_sum <- numeric(m)
    direct_normal_sum <- numeric(m)
    apparent_sum <- numeric(m)

    for (k in seq_len(60L)) {
        clock_hour <- base_hour + minute_midpoint[[k]]
        gamma <- two_pi_365 * (day_minus_1 + (clock_hour - 12) / 24)
        eccentricity <- 1.000110 +
            0.034221 * cos(gamma) +
            0.001280 * sin(gamma) +
            0.000719 * cos(2 * gamma) +
            0.000077 * sin(2 * gamma)
        declination <- solar__spencer_declination(gamma)
        equation_of_time <- solar__spencer_equation_of_time(gamma)
        apparent_solar_minutes <- clock_hour *
            60 +
            lon_tz_offset +
            equation_of_time
        hour_angle <- solar__radians(apparent_solar_minutes / 4 - 180)
        cos_zenith <- solar__cos_zenith(
            latitude_radian,
            declination,
            hour_angle
        )
        extraterrestrial_direct <- solar_constant * eccentricity
        horizontal_sum <- horizontal_sum +
            extraterrestrial_direct * pmax(cos_zenith, 0)
        direct_normal_sum <- direct_normal_sum +
            extraterrestrial_direct * (cos_zenith > 0)
        apparent_sum <- apparent_sum + apparent_solar_minutes
    }

    horizontal <- horizontal_sum / 60
    direct_normal <- direct_normal_sum / 60
    projection <- data.table::fifelse(
        direct_normal > .Machine$double.eps,
        horizontal / direct_normal,
        0
    )
    apparent_hour <- (apparent_sum / 60) / 60
    apparent_hour <- apparent_hour %% 24

    ext_hor <- pmax(0, horizontal)
    ext_dni <- pmax(0, direct_normal)
    eff_proj <- pmin(1, pmax(0, projection))
    zenith <- acos(pmin(1, pmax(-1, projection)))
    altitude <- asin(pmin(1, pmax(-1, projection))) * 180 / pi

    if (expand_needed) {
        ext_hor <- ext_hor[back_idx]
        ext_dni <- ext_dni[back_idx]
        eff_proj <- eff_proj[back_idx]
        zenith <- zenith[back_idx]
        altitude <- altitude[back_idx]
        apparent_hour <- apparent_hour[back_idx]
    }

    data.table::data.table(
        extraterrestrial_horizontal_radiation = ext_hor,
        extraterrestrial_direct_normal_radiation = ext_dni,
        effective_solar_projection = eff_proj,
        solar_zenith = zenith,
        solar_altitude = altitude,
        apparent_solar_time = apparent_hour
    )
}
# }}}

# Compute relative optical air mass using the Kasten expression used with the
# Perez daylight parameterization; values at and below the horizon are absent.
# solar__relative_air_mass {{{
solar__relative_air_mass <- function(zenith_radian) {
    zenith_degree <- as.numeric(zenith_radian) * 180 / pi
    out <- rep(NA_real_, length(zenith_degree))
    daylight <- is.finite(zenith_degree) & zenith_degree < 90
    out[daylight] <- 1 /
        (cos(zenith_radian[daylight]) +
            0.15 * (93.885 - zenith_degree[daylight])^(-1.253))
    out
}
# }}}

# Shared EPW radiation and illuminance models
# Canonical EPW calendar and identity columns carried through radiation tables.
EPW_PHYS_TIME_COLS <- c(
    "datetime",
    "year",
    "month",
    "day",
    "hour",
    "minute"
)
EPW_PHYS_RADIATION_BASE_COLS <- c(
    "activity_drs",
    "institution_id",
    "source_id",
    "experiment_id",
    "member_id",
    "table_id",
    "lon",
    "lat",
    "interval",
    EPW_PHYS_TIME_COLS,
    "delta",
    "alpha"
)

# Derive direct normal radiation from global and diffuse horizontal components
# using midpoint solar altitude, zeroing dark intervals and capping beam values
# at three times GHI to preserve legacy Belcher radiation behavior.
# radiation__direct_normal {{{
radiation__direct_normal <- function(
    ghi,
    dhi,
    day_of_year,
    hour,
    latitude,
    longitude,
    timezone = 0,
    equation_of_time = c("two_term", "spencer")
) {
    equation_of_time <- match.arg(equation_of_time)
    n <- length(ghi)
    if (!n) {
        return(numeric())
    }
    ghi <- as.numeric(ghi)
    dhi <- as.numeric(dhi)
    lat_calc <- rep_len(as.numeric(latitude), n)
    lon_calc <- rep_len(as.numeric(longitude), n)
    if (is.null(timezone) || is.na(timezone)) {
        timezone <- 0
    }
    g_sol <- collapse::GRP(
        list(lat_calc, lon_calc, day_of_year, hour),
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    sg <- g_sol$groups
    u_ang <- solar__midpoint_cos_zenith(
        sg[[1L]],
        sg[[2L]],
        sg[[3L]],
        sg[[4L]],
        timezone,
        equation_of_time = equation_of_time
    )
    sin_altitude <- if (g_sol$N.groups < n) {
        u_ang[g_sol$group.id]
    } else {
        u_ang
    }
    dni <- data.table::fifelse(
        is.finite(sin_altitude) & sin_altitude > 0 & is.finite(ghi) & ghi > 0,
        pmax(0, (ghi - dhi) / sin_altitude),
        0
    )
    as.numeric(pmin(dni, pmax(0, ghi) * 3))
}
# }}}

# Ridley-Boland-Lauret (2010) expresses hourly diffuse fraction as a logistic
# function of hourly/daily clearness, apparent solar time, solar altitude, and
# persistence. The output is clamped to the physically admissible [0, 1].
# radiation__rbl_2010_diffuse {{{
radiation__rbl_2010_diffuse <- function(
    ghi,
    geometry,
    day_key,
    case_key = rep("case", length(ghi))
) {
    if (!length(ghi)) {
        return(numeric())
    }
    ghi <- pmax(0, as.numeric(ghi))
    ext_horizontal <- as.numeric(geometry$extraterrestrial_horizontal_radiation)
    kt <- data.table::fifelse(
        ext_horizontal > .Machine$double.eps,
        ghi / ext_horizontal,
        0
    )
    case_list <- if (is.list(case_key)) {
        unclass(case_key)
    } else {
        list(as.character(case_key))
    }
    day_list <- if (is.list(day_key)) {
        unclass(day_key)
    } else {
        list(as.character(day_key))
    }
    g_day <- collapse::GRP(
        c(case_list, day_list),
        sort = FALSE,
        return.groups = FALSE,
        return.order = FALSE
    )
    sum_ghi <- collapse::fsum(ghi, g_day, TRA = "fill", na.rm = TRUE)
    ext_obs <- data.table::fifelse(is.na(ghi), NA_real_, ext_horizontal)
    sum_ext <- collapse::fsum(
        ext_obs,
        g_day,
        TRA = "fill",
        na.rm = TRUE
    )
    daily_kt <- data.table::fifelse(
        sum_ext > .Machine$double.eps,
        sum_ghi / sum_ext,
        0
    )

    g_case <- collapse::GRP(
        case_list,
        sort = FALSE,
        return.groups = FALSE,
        return.order = FALSE
    )
    if (g_case$N.groups <= 1L) {
        prev_kt <- collapse::flag(kt, 1L)
        next_kt <- collapse::flag(kt, -1L)
    } else {
        # Supplying within-group rowidv() as `t` keeps collapse::flag() safe
        # when case groups are interleaved rather than contiguous.
        t_id <- data.table::rowidv(case_list)
        prev_kt <- collapse::flag(kt, 1L, g = g_case, t = t_id)
        next_kt <- collapse::flag(kt, -1L, g = g_case, t = t_id)
    }
    p_ok <- is.finite(prev_kt)
    n_ok <- is.finite(next_kt)
    persistence <- data.table::fcase(
        p_ok & n_ok               ,
        0.5 * (prev_kt + next_kt) ,
        p_ok                      ,
        prev_kt                   ,
        n_ok                      ,
        next_kt                   ,
        default = kt
    )

    linear_predictor <- -5.38 +
        6.63 * kt +
        0.006 * as.numeric(geometry$apparent_solar_time) +
        -0.007 * as.numeric(geometry$solar_altitude) +
        1.75 * daily_kt +
        1.31 * persistence
    diffuse_fraction <- 1 / (1 + exp(linear_predictor))
    diffuse_fraction <- pmin(1, pmax(0, diffuse_fraction))
    diffuse <- ghi * diffuse_fraction
    dark <- ext_horizontal <= .Machine$double.eps
    diffuse[dark] <- ghi[dark]
    pmin(ghi, pmax(0, diffuse))
}
# }}}

# Perez et al. (1990), Table 4. Rows correspond to the eight sky-clearness
# bins; columns are the four coefficients in each published transfer equation.
ILLUMINANCE__PEREZ_GLOBAL <- rbind(
    c(96.63, -0.47, 11.50, -9.16),
    c(107.54, 0.79, 1.79, -1.19),
    c(98.73, 0.70, 4.40, -6.95),
    c(92.72, 0.56, 8.36, -8.31),
    c(86.73, 0.98, 7.10, -10.94),
    c(88.34, 1.39, 6.06, -7.60),
    c(78.63, 1.47, 4.93, -11.37),
    c(99.65, 1.86, -4.46, -3.15)
)
ILLUMINANCE__PEREZ_DIFFUSE <- rbind(
    c(97.24, -0.46, 12.00, -8.91),
    c(107.22, 1.15, 0.59, -3.95),
    c(104.97, 2.96, -5.53, -8.77),
    c(102.39, 5.59, -13.95, -13.90),
    c(100.71, 5.94, -22.75, -23.74),
    c(106.42, 3.83, -36.15, -28.83),
    c(141.88, 1.90, -53.24, -14.03),
    c(152.23, 0.35, -45.27, -7.98)
)
ILLUMINANCE__PEREZ_DIRECT <- rbind(
    c(57.20, -4.55, -2.98, 117.12),
    c(98.99, -3.46, -1.21, 12.38),
    c(109.83, -4.90, -1.71, -8.81),
    c(110.34, -5.84, -1.99, -4.56),
    c(106.36, -3.97, -1.75, -6.16),
    c(107.19, -1.25, -1.51, -26.73),
    c(105.75, 0.77, -1.26, -34.44),
    c(101.18, 1.58, -1.10, -8.29)
)
ILLUMINANCE__PEREZ_ZENITH <- rbind(
    c(40.86, 26.77, -29.59, -45.75),
    c(26.58, 14.73, 58.46, -21.25),
    c(19.34, 2.28, 100.00, 0.25),
    c(13.25, -1.39, 124.79, 15.66),
    c(14.47, -5.09, 160.09, 9.13),
    c(19.76, -3.88, 154.61, -19.21),
    c(28.39, -9.67, 151.58, -69.39),
    c(42.91, -19.62, 130.80, -164.08)
)

# Map Perez sky clearness to the eight published bins.
# illuminance__perez_bin {{{
illuminance__perez_bin <- function(clearness) {
    findInterval(
        as.numeric(clearness),
        c(1.065, 1.230, 1.500, 1.950, 2.800, 4.500, 6.200),
        left.open = FALSE
    ) +
        1L
}
# }}}

# Recalculate EPW N16-N19 with the Perez 1990 luminous-efficacy and zenith
# luminance equations. Nighttime values are zero; invalid daytime inputs remain
# NA so EpwFile can serialize the field-specific missing sentinel.
# illuminance__perez_1990 {{{
illuminance__perez_1990 <- function(ghi, dhi, dni, geometry, dew_point) {
    ghi <- as.numeric(ghi)
    dhi <- as.numeric(dhi)
    dni <- as.numeric(dni)
    zenith <- as.numeric(geometry$solar_zenith)
    ext_direct <- as.numeric(geometry$extraterrestrial_direct_normal_radiation)
    projection <- as.numeric(geometry$effective_solar_projection)
    daylight <- projection > .Machine$double.eps &
        ext_direct > .Machine$double.eps
    air_mass <- solar__relative_air_mass(zenith)
    brightness <- dhi * air_mass / pmax(ext_direct, .Machine$double.eps)
    brightness <- pmax(brightness, 0.01)
    clearness <- ((dhi + dni) /
        pmax(dhi, .Machine$double.eps) +
        1.041 * zenith^3) /
        (1 + 1.041 * zenith^3)
    clearness[!is.finite(clearness)] <- 6.201
    bin <- illuminance__perez_bin(clearness)
    water <- exp(0.07 * as.numeric(dew_point) - 0.075)
    coefficient <- function(table) table[bin, , drop = FALSE]
    global_coef <- coefficient(ILLUMINANCE__PEREZ_GLOBAL)
    diffuse_coef <- coefficient(ILLUMINANCE__PEREZ_DIFFUSE)
    direct_coef <- coefficient(ILLUMINANCE__PEREZ_DIRECT)
    zenith_coef <- coefficient(ILLUMINANCE__PEREZ_ZENITH)

    global_efficacy <- global_coef[, 1L] +
        global_coef[, 2L] * water +
        global_coef[, 3L] * cos(zenith) +
        global_coef[, 4L] * log(brightness)
    diffuse_efficacy <- diffuse_coef[, 1L] +
        diffuse_coef[, 2L] * water +
        diffuse_coef[, 3L] * cos(zenith) +
        diffuse_coef[, 4L] * log(brightness)
    direct_efficacy <- direct_coef[, 1L] +
        direct_coef[, 2L] * water +
        direct_coef[, 3L] * exp(5.73 * zenith - 5) +
        direct_coef[, 4L] * brightness
    zenith_for_model <- data.table::fifelse(
        bin == 1L,
        pmax(zenith, 0.6),
        zenith
    )
    zenith_efficacy <- zenith_coef[, 1L] +
        zenith_coef[, 2L] * cos(zenith_for_model) +
        zenith_coef[, 3L] * exp(-3 * zenith_for_model) +
        zenith_coef[, 4L] * brightness

    output <- data.table::data.table(
        global_horizontal_illuminance = pmax(0, ghi * global_efficacy),
        direct_normal_illuminance = pmax(0, dni * direct_efficacy),
        diffuse_horizontal_illuminance = pmax(0, dhi * diffuse_efficacy),
        zenith_luminance = pmax(0, dhi * zenith_efficacy)
    )
    night_idx <- collapse::whichv(daylight, FALSE)
    day_idx <- collapse::whichv(daylight, TRUE)
    for (field in names(output)) {
        if (length(night_idx)) {
            data.table::set(output, i = night_idx, j = field, value = 0)
        }
        if (length(day_idx)) {
            vals <- output[[field]][day_idx]
            bad_day <- day_idx[!is.finite(vals)]
            if (length(bad_day)) {
                data.table::set(
                    output,
                    i = bad_day,
                    j = field,
                    value = NA_real_
                )
            }
        }
    }
    output[]
}
# }}}

# Execute the enhanced radiation chain once so N10-N19 share the same integrated
# solar geometry and the GHI/DHI/DNI closure is exact by construction.
# radiation__enhanced_chain {{{
radiation__enhanced_chain <- function(
    data_epw,
    glob_rad,
    epw,
    tdew,
    diffuse_model = "rbl_2010",
    illuminance_model = "perez_1990",
    zero_night = FALSE,
    cap_etr = FALSE
) {
    if (!nrow(glob_rad)) {
        empty <- data.table::data.table()
        return(list(
            solar = empty,
            glob_rad = empty,
            diff_rad = empty,
            norm_rad = empty,
            illuminance = empty
        ))
    }
    glob_rad <- data.table::copy(glob_rad)
    loc <- morpher__epw_location(epw)
    geometry <- solar__epw_interval_geometry(
        glob_rad,
        latitude = loc$latitude,
        longitude = loc$longitude,
        timezone = loc$timezone
    )
    ghi <- pmax(0, as.numeric(glob_rad$global_horizontal_radiation))
    if (identical(diffuse_model, "rbl_2010")) {
        day_key <- collapse::get_vars(glob_rad, c("year", "month", "day"))
        case_columns <- intersect(
            c("source_id", "experiment_id", "member_id", "interval"),
            names(glob_rad)
        )
        case_key <- if (length(case_columns)) {
            collapse::get_vars(glob_rad, case_columns)
        } else {
            rep("case", nrow(glob_rad))
        }
        dhi <- radiation__rbl_2010_diffuse(ghi, geometry, day_key, case_key)
    } else {
        baseline_match <- collapse::join(
            collapse::get_vars(glob_rad, EPW_PHYS_TIME_COLS),
            collapse::get_vars(
                data_epw,
                c(
                    EPW_PHYS_TIME_COLS,
                    "global_horizontal_radiation",
                    "diffuse_horizontal_radiation"
                )
            ),
            on = EPW_PHYS_TIME_COLS,
            how = "left",
            verbose = 0L,
            overid = 2L
        )
        dhi <- radiation__preserved_diffuse(baseline_match, ghi)
    }
    closed <- epwphys__close_shortwave(
        ghi,
        dhi,
        geometry,
        zero_night = zero_night,
        cap_etr = cap_etr
    )
    data.table::set(
        glob_rad,
        j = "global_horizontal_radiation",
        value = closed$ghi
    )

    base_cols <- intersect(
        EPW_PHYS_RADIATION_BASE_COLS,
        names(glob_rad)
    )
    base_dt <- collapse::get_vars(glob_rad, base_cols)
    clone_base <- function() {
        data.table::copy(base_dt) |> data.table::setDT()
    }
    solar <- clone_base()
    data.table::set(
        solar,
        j = "extraterrestrial_horizontal_radiation",
        value = geometry$extraterrestrial_horizontal_radiation
    )
    data.table::set(
        solar,
        j = "extraterrestrial_direct_normal_radiation",
        value = geometry$extraterrestrial_direct_normal_radiation
    )
    diff_rad <- clone_base()
    data.table::set(
        diff_rad,
        j = "diffuse_horizontal_radiation",
        value = closed$dhi
    )
    norm_rad <- clone_base()
    data.table::set(
        norm_rad,
        j = "direct_normal_radiation",
        value = closed$dni
    )

    illuminance <- data.table::data.table()
    if (identical(illuminance_model, "perez_1990")) {
        dew_point <- rep(NA_real_, nrow(glob_rad))
        if (nrow(tdew)) {
            join_cols <- intersect(
                c(
                    "source_id",
                    "experiment_id",
                    "member_id",
                    "interval",
                    EPW_PHYS_TIME_COLS
                ),
                intersect(names(glob_rad), names(tdew))
            )
            dew_rows <- collapse::join(
                collapse::get_vars(glob_rad, join_cols),
                collapse::get_vars(tdew, c(join_cols, "dew_point_temperature")),
                on = join_cols,
                how = "left",
                verbose = 0L,
                overid = 2L
            )
            dew_point <- dew_rows$dew_point_temperature
        }
        missing_dew <- !is.finite(dew_point)
        if (any(missing_dew)) {
            baseline_match <- collapse::join(
                collapse::get_vars(glob_rad, EPW_PHYS_TIME_COLS),
                collapse::get_vars(
                    data_epw,
                    c(EPW_PHYS_TIME_COLS, "dew_point_temperature")
                ),
                on = EPW_PHYS_TIME_COLS,
                how = "left",
                verbose = 0L,
                overid = 2L
            )
            dew_point[missing_dew] <- baseline_match$dew_point_temperature[
                missing_dew
            ]
        }
        values <- illuminance__perez_1990(
            closed$ghi,
            closed$dhi,
            closed$dni,
            geometry,
            dew_point
        )
        illuminance <- clone_base()
        for (field in names(values)) {
            data.table::set(illuminance, j = field, value = values[[field]])
        }
    }
    list(
        solar = solar,
        glob_rad = glob_rad,
        diff_rad = diff_rad,
        norm_rad = norm_rad,
        illuminance = illuminance
    )
}
# }}}

# vim: fdm=marker :
