EPW_FILE_COLUMNS <- c(
    "year",
    "month",
    "day",
    "hour",
    "minute",
    "data_source",
    "dry_bulb_temperature",
    "dew_point_temperature",
    "relative_humidity",
    "atmospheric_pressure",
    "extraterrestrial_horizontal_radiation",
    "extraterrestrial_direct_normal_radiation",
    "horizontal_infrared_radiation_intensity_from_sky",
    "global_horizontal_radiation",
    "direct_normal_radiation",
    "diffuse_horizontal_radiation",
    "global_horizontal_illuminance",
    "direct_normal_illuminance",
    "diffuse_horizontal_illuminance",
    "zenith_luminance",
    "wind_direction",
    "wind_speed",
    "total_sky_cover",
    "opaque_sky_cover",
    "visibility",
    "ceiling_height",
    "present_weather_observation",
    "present_weather_codes",
    "precipitable_water",
    "aerosol_optical_depth",
    "snow_depth",
    "days_since_last_snow",
    "albedo",
    "liquid_precip_depth",
    "liquid_precip_rate"
)

# Canonical column storage classes shared across weather normalization,
# abnormal-value filling, and readback verification so integer, text, and
# double fields never drift between write and validation paths.
EPW_FILE_INTEGER_FIELDS <- c(
    "year",
    "month",
    "day",
    "hour",
    "minute",
    "total_sky_cover",
    "opaque_sky_cover",
    "present_weather_observation",
    "days_since_last_snow"
)

EPW_FILE_CHARACTER_FIELDS <- c("data_source", "present_weather_codes")

EPW_FILE_NUMERIC_FIELDS <- setdiff(
    EPW_FILE_COLUMNS,
    c(EPW_FILE_INTEGER_FIELDS, EPW_FILE_CHARACTER_FIELDS)
)

EPW_FILE_UNITS <- c(
    dry_bulb_temperature = "degC",
    dew_point_temperature = "degC",
    relative_humidity = "%",
    atmospheric_pressure = "Pa",
    extraterrestrial_horizontal_radiation = "Wh/m^2",
    extraterrestrial_direct_normal_radiation = "Wh/m^2",
    horizontal_infrared_radiation_intensity_from_sky = "Wh/m^2",
    global_horizontal_radiation = "Wh/m^2",
    direct_normal_radiation = "Wh/m^2",
    diffuse_horizontal_radiation = "Wh/m^2",
    global_horizontal_illuminance = "lx",
    direct_normal_illuminance = "lx",
    diffuse_horizontal_illuminance = "lx",
    zenith_luminance = "cd/m^2",
    wind_direction = "degree",
    wind_speed = "m/s",
    visibility = "km",
    ceiling_height = "m",
    precipitable_water = "mm",
    aerosol_optical_depth = "thousandths",
    snow_depth = "cm",
    days_since_last_snow = "d",
    liquid_precip_depth = "mm",
    liquid_precip_rate = "h"
)

# Construct one EPW numeric-field definition with distinct exact-code and
# threshold semantics. Illuminance is missing from 999900 upwards but is
# serialized with 999999, while most fields use one exact missing code.
# epw_file__field_spec {{{
epw_file__field_spec <- function(
    minimum = -Inf,
    maximum = Inf,
    missing_value,
    missing_from = NA_real_
) {
    list(
        minimum = as.numeric(minimum),
        maximum = as.numeric(maximum),
        missing_value = as.numeric(missing_value),
        missing_from = as.numeric(missing_from)
    )
}
# }}}

# Principal EPW limits and missing sentinels are defined once so raw-file
# preservation, calculation views, validation, physical closure, and file
# serialization cannot silently diverge. Most fields match `missing_value`
# exactly; only fields with a finite `missing_from` use threshold detection.
EPW_FILE_FIELD_SPECS <- list(
    dry_bulb_temperature = epw_file__field_spec(-70, 70, 99.9),
    dew_point_temperature = epw_file__field_spec(-70, 70, 99.9),
    relative_humidity = epw_file__field_spec(0, 110, 999),
    atmospheric_pressure = epw_file__field_spec(31000, 120000, 999999),
    extraterrestrial_horizontal_radiation = epw_file__field_spec(0, Inf, 9999),
    extraterrestrial_direct_normal_radiation = epw_file__field_spec(
        0,
        Inf,
        9999
    ),
    horizontal_infrared_radiation_intensity_from_sky = epw_file__field_spec(
        0,
        Inf,
        9999
    ),
    global_horizontal_radiation = epw_file__field_spec(0, Inf, 9999),
    direct_normal_radiation = epw_file__field_spec(0, Inf, 9999),
    diffuse_horizontal_radiation = epw_file__field_spec(0, Inf, 9999),
    global_horizontal_illuminance = epw_file__field_spec(
        0,
        Inf,
        999999,
        999900
    ),
    direct_normal_illuminance = epw_file__field_spec(0, Inf, 999999, 999900),
    diffuse_horizontal_illuminance = epw_file__field_spec(
        0,
        Inf,
        999999,
        999900
    ),
    zenith_luminance = epw_file__field_spec(0, Inf, 9999, 9999),
    wind_direction = epw_file__field_spec(0, 360, 999),
    wind_speed = epw_file__field_spec(0, 40, 999),
    total_sky_cover = epw_file__field_spec(0, 10, 99),
    opaque_sky_cover = epw_file__field_spec(0, 10, 99),
    visibility = epw_file__field_spec(0, Inf, 9999),
    ceiling_height = epw_file__field_spec(0, Inf, 99999),
    present_weather_observation = epw_file__field_spec(0, 9, 9),
    precipitable_water = epw_file__field_spec(0, Inf, 999),
    aerosol_optical_depth = epw_file__field_spec(0, Inf, 0.999),
    snow_depth = epw_file__field_spec(0, Inf, 999),
    days_since_last_snow = epw_file__field_spec(0, Inf, 99),
    albedo = epw_file__field_spec(0, 1, 999),
    liquid_precip_depth = epw_file__field_spec(0, Inf, 999),
    liquid_precip_rate = epw_file__field_spec(0, Inf, 99)
)

# Present-weather codes are the sole non-numeric EPW weather field with a
# documented missing code. Keep it separate so leading zeroes in valid weather
# codes are never lost through numeric conversion.
EPW_FILE_TEXT_MISSING_CODES <- c(
    present_weather_codes = "999999999"
)

EPW_FILE_HEADER_NAMES <- c(
    "LOCATION",
    "DESIGN CONDITIONS",
    "TYPICAL/EXTREME PERIODS",
    "GROUND TEMPERATURES",
    "HOLIDAYS/DAYLIGHT SAVINGS",
    "COMMENTS 1",
    "COMMENTS 2",
    "DATA PERIODS"
)

# Split a comma record while preserving a final empty field, which base
# strsplit() otherwise discards. Exact untouched text is retained separately
# for field-for-field legacy header round trips independent of platform EOLs.
# epw_file__split_header {{{
epw_file__split_header <- function(line) {
    marker <- "\u001f"
    fields <- strsplit(paste0(line, marker), ",", fixed = TRUE)[[1L]]
    fields[[length(fields)]] <- sub(
        paste0(marker, "$"),
        "",
        fields[[length(fields)]]
    )
    fields
}
# }}}

# Normalize a caller-supplied record name against the fixed eight-line EPW
# header sequence.
# epw_file__header_name {{{
epw_file__header_name <- function(name) {
    checkmate::assert_string(name, min.chars = 1L)
    key <- toupper(trimws(name))
    if (!key %in% EPW_FILE_HEADER_NAMES) {
        cli::cli_abort("Unknown EPW header record: {.val {name}}.")
    }
    key
}
# }}}

# Parse all eight records and reject reordered, duplicated, or malformed
# headers. Strict ordering prevents a changed count field from shifting the
# interpretation of later records.
# epw_file__parse_headers {{{
epw_file__parse_headers <- function(lines, path = NULL) {
    if (length(lines) != length(EPW_FILE_HEADER_NAMES)) {
        cli::cli_abort(
            "An EPW file must contain exactly eight header records before hourly data."
        )
    }
    records <- lapply(lines, function(line) {
        fields <- epw_file__split_header(line)
        if (!length(fields) || !nzchar(trimws(fields[[1L]]))) {
            cli::cli_abort("An EPW header record has an empty name.")
        }
        list(
            name = toupper(trimws(fields[[1L]])),
            label = fields[[1L]],
            fields = fields[-1L],
            raw = line,
            dirty = FALSE
        )
    })
    names_found <- vapply(records, `[[`, character(1L), "name")
    if (!identical(names_found, EPW_FILE_HEADER_NAMES)) {
        location <- if (is.null(path)) "the input" else path
        cli::cli_abort(c(
            "Invalid or reordered EPW header in {.path {location}}.",
            "i" = "Expected: {.val {EPW_FILE_HEADER_NAMES}}.",
            "x" = "Found: {.val {names_found}}."
        ))
    }
    records
}
# }}}

# Serialize one structured record. Untouched records use their original raw
# bytes for the legacy profile; changed records use canonical names and reject
# commas or line breaks only where they would corrupt field boundaries.
# epw_file__serialize_header {{{
epw_file__serialize_header <- function(record) {
    if (
        !isTRUE(record$dirty) && length(record$raw) == 1L && !is.na(record$raw)
    ) {
        return(record$raw)
    }
    name <- epw_file__header_name(record$name)
    fields <- as.character(record$fields)
    if (anyNA(fields) || any(grepl("[\r\n]", fields))) {
        cli::cli_abort(
            "EPW header fields cannot be missing or contain line breaks."
        )
    }
    paste(c(name, fields), collapse = ",")
}
# }}}

# Parse and write the small, fixed EPW text format without depending on a full
# EnergyPlus object model. The methods intentionally cover only operations used
# by the morphing workflow.
# EpwFile {{{
EpwFile <- R6::R6Class(
    "EpwFile",
    public = list(
        # Read one EPW header and its fixed 35-column hourly data section.
        # initialize {{{
        initialize = function(path) {
            checkmate::assert_file_exists(path)
            path <- normalizePath(path, winslash = "/", mustWork = TRUE)
            header <- epw_file__parse_headers(
                readLines(path, n = 8L, warn = FALSE),
                path = path
            )
            weather <- data.table::fread(
                path,
                skip = 8L,
                header = FALSE,
                colClasses = list(character = c(6L, 28L)),
                showProgress = FALSE
            )
            if (ncol(weather) != length(EPW_FILE_COLUMNS) || !nrow(weather)) {
                cli::cli_abort(
                    "EPW data in {.path {path}} must contain {length(EPW_FILE_COLUMNS)} columns and at least one row."
                )
            }
            data.table::setnames(weather, EPW_FILE_COLUMNS)
            private$source_path <- path
            private$header_records <- header
            private$weather <- epw_file_normalize_weather(
                weather,
                copy = FALSE
            )
            private$weather_owner <- self
            invisible(self)
        },
        # }}}

        # Return the current source or saved path.
        # path {{{
        path = function() {
            private$source_path
        },
        # }}}

        # Parse the LOCATION record into stable site metadata.
        # location {{{
        location = function() {
            epw_file_location(epw_file__serialize_header(
                private$header_records[[1L]]
            ))
        },
        # }}}

        # Return a deep copy of all eight structured header records so callers
        # can inspect fields without mutating the EPW through list semantics.
        # headers {{{
        headers = function() {
            unserialize(serialize(private$header_records, NULL))
        },
        # }}}

        # Read or replace one structured header record. Replacement values are
        # fields after the record name; serialization validates line safety and
        # emits the canonical EPW record label.
        # header {{{
        header = function(name, value = NULL) {
            key <- epw_file__header_name(name)
            index <- match(key, EPW_FILE_HEADER_NAMES)
            if (is.null(value)) {
                return(private$header_records[[index]]$fields)
            }
            value <- as.character(value)
            if (anyNA(value) || any(grepl("[\r\n]", value))) {
                cli::cli_abort(
                    "EPW header fields cannot be missing or contain line breaks."
                )
            }
            private$header_records[[index]] <- list(
                name = key,
                label = key,
                fields = value,
                raw = NA_character_,
                dirty = TRUE
            )
            invisible(self)
        },
        # }}}

        # Return a copy so data.table reference semantics cannot mutate the EPW
        # outside the explicit set() method.
        # data {{{
        data = function() {
            weather <- data.table::copy(private$weather)
            weather[, datetime := epw_file__datetime(year, month, day, hour)]
            data.table::setcolorder(weather, c("datetime", EPW_FILE_COLUMNS))
            weather[]
        },
        # }}}

        # Unit attachment was an implementation detail of the previous object;
        # units now live in explicit metadata and calculations stay numeric.
        # add_unit {{{
        add_unit = function() {
            invisible(self)
        },
        # }}}

        # Numeric EPW data need no class-stripping operation.
        # drop_unit {{{
        drop_unit = function() {
            invisible(self)
        },
        # }}}

        # Replace hourly data while preserving the original EPW header.
        # Callers that audit raw numeric values before integer coercion can
        # pass the resulting `fill_audit` table to preserve it on `$fill_audit()`.
        # set {{{
        set = function(data, fill_audit = NULL) {
            missing <- setdiff(EPW_FILE_COLUMNS, names(data))
            if (length(missing)) {
                cli::cli_abort(
                    "Replacement EPW data are missing field(s): {.field {missing}}."
                )
            }
            if (nrow(data) != nrow(private$weather)) {
                cli::cli_abort(
                    "Replacement EPW data must have {nrow(private$weather)} rows, not {nrow(data)}."
                )
            }
            if (!is.null(fill_audit)) {
                checkmate::assert_data_frame(fill_audit)
            }
            selected <- if (data.table::is.data.table(data)) {
                data[, EPW_FILE_COLUMNS, with = FALSE]
            } else {
                data.table::as.data.table(data[EPW_FILE_COLUMNS])
            }
            private$weather <- epw_file_normalize_weather(
                selected,
                copy = FALSE
            )
            private$weather_owner <- self
            private$last_fill_audit <- if (is.null(fill_audit)) {
                NULL
            } else {
                data.table::as.data.table(data.table::copy(fill_audit))
            }
            invisible(self)
        },
        # }}}

        # Read or replace COMMENTS 1 without touching other header records.
        # comment1 {{{
        comment1 = function(value = NULL) {
            if (is.null(value)) {
                return(paste(
                    private$header_records[[6L]]$fields,
                    collapse = ","
                ))
            }
            checkmate::assert_string(value)
            self$header("COMMENTS 1", gsub("[\r\n]+", " ", value))
        },
        # }}}

        # Replace missing or invalid morph results with EPW missing-value
        # sentinels so a malformed numeric field is never written silently.
        # Per-field audit counts are captured and readable via `$fill_audit()`.
        # fill_abnormal {{{
        fill_abnormal = function(
            missing = TRUE,
            out_of_range = TRUE,
            special = TRUE,
            baseline = NULL
        ) {
            checkmate::assert_flag(missing)
            checkmate::assert_flag(out_of_range)
            checkmate::assert_flag(special)
            owned <- identical(private$weather_owner, self)
            filled <- epw_file_fill_abnormal(
                private$weather,
                missing = missing,
                out_of_range = out_of_range,
                special = special,
                copy = !owned,
                baseline = baseline,
                audit = TRUE
            )
            private$weather <- filled$weather
            private$last_fill_audit <- filled$audit
            private$weather_owner <- self
            invisible(self)
        },
        # }}}

        # Return a copy of the per-field abnormal-replacement audit table from
        # the most recent `$fill_abnormal()` call, or NULL if never run.
        # fill_audit {{{
        fill_audit = function() {
            if (is.null(private$last_fill_audit)) {
                NULL
            } else {
                data.table::copy(private$last_fill_audit)
            }
        },
        # }}}

        # Save the preserved header and fixed data columns through a temporary
        # file, optionally verifying lossless readback before atomic rename so
        # interrupted or malformed writes never publish a partial EPW.
        # save {{{
        save = function(path, overwrite = FALSE, verify_readback = TRUE) {
            checkmate::assert_string(path, min.chars = 1L)
            checkmate::assert_flag(overwrite)
            checkmate::assert_flag(verify_readback)
            path <- normalizePath(
                path.expand(path),
                winslash = "/",
                mustWork = FALSE
            )
            if (dir.exists(path)) {
                cli::cli_abort(
                    "Cannot save EPW output because target path is an existing directory: {.path {path}}."
                )
            }
            if (file.exists(path) && !isTRUE(overwrite)) {
                cli::cli_abort("EPW output already exists: {.path {path}}.")
            }
            dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
            temp <- tempfile(
                "epw-write-",
                tmpdir = dirname(path),
                fileext = ".epw"
            )
            on.exit(unlink(temp), add = TRUE)
            header_lines <- vapply(
                private$header_records,
                epw_file__serialize_header,
                character(1L)
            )
            writeLines(
                header_lines,
                temp,
                useBytes = TRUE
            )
            data.table::fwrite(
                private$weather[, ..EPW_FILE_COLUMNS],
                temp,
                append = TRUE,
                col.names = FALSE,
                quote = FALSE,
                na = ""
            )
            if (isTRUE(verify_readback)) {
                epw_file__verify_readback(
                    path = temp,
                    expected_headers = header_lines,
                    expected_weather = private$weather
                )
            }
            # Prefer POSIX atomic rename over existing target; only fall back to a
            # reversible sibling backup when direct replacement fails (e.g. Windows).
            renamed <- suppressWarnings(epw_file__rename(temp, path))
            if (!isTRUE(renamed) && file.exists(path) && !dir.exists(path)) {
                backup <- tempfile(
                    pattern = paste0(".", basename(path), ".bak-"),
                    tmpdir = dirname(path)
                )
                if (epw_file__rename(path, backup)) {
                    renamed <- suppressWarnings(epw_file__rename(temp, path))
                    if (isTRUE(renamed)) {
                        unlink(backup)
                    } else {
                        epw_file__rename(backup, path)
                    }
                }
            }
            if (!isTRUE(renamed)) {
                cli::cli_abort("Failed to save EPW output to {.path {path}}.")
            }
            private$source_path <- normalizePath(
                path,
                winslash = "/",
                mustWork = TRUE
            )
            invisible(self)
        }
        # }}}
    ),
    private = list(
        source_path = NULL,
        header_records = NULL,
        weather = NULL,
        weather_owner = NULL,
        last_fill_audit = NULL,
        deep_clone = function(name, value) {
            if (identical(name, "weather") && !is.null(value)) {
                data.table::copy(value)
            } else if (identical(name, "last_fill_audit") && !is.null(value)) {
                data.table::copy(value)
            } else if (identical(name, "header_records") && !is.null(value)) {
                unserialize(serialize(value, NULL))
            } else {
                value
            }
        }
    )
)
# }}}

# Isolate atomic EPW rename calls so tests can deterministically exercise
# overwrite failure and backup recovery without modifying base bindings.
# epw_file__rename {{{
epw_file__rename <- function(from, to) {
    file.rename(from, to)
}
# }}}

# Create the internal EPW representation used throughout the package.
# epw_file_read {{{
epw_file_read <- function(path) {
    EpwFile$new(path)
}
# }}}

# Identify an eplusr-compatible EPW object by its stable public class contract
# without importing, suggesting, or loading the eplusr package.
# epw_file_is_external {{{
epw_file_is_external <- function(epw) {
    inherits(epw, "Epw") && !inherits(epw, "EpwFile")
}
# }}}

# Convert EPW object inputs into the package's internal representation. External
# Epw objects are deep-cloned before saving so conversion never changes the
# caller's object path or unsaved state.
# epw_file_coerce {{{
epw_file_coerce <- function(epw, dir = NULL) {
    if (!inherits(epw, "EpwFile") && !epw_file_is_external(epw)) {
        cli::cli_abort(
            "`epw` must be an EPW path or an object inheriting from {.cls Epw} or {.cls EpwFile}."
        )
    }

    source <- if (inherits(epw, "EpwFile")) {
        epw$path()
    } else {
        snapshot <- tryCatch(
            epw$clone(deep = TRUE),
            error = function(e) {
                cli::cli_abort(
                    "An external {.cls Epw} object must provide `$clone(deep = TRUE)`.",
                    parent = e
                )
            }
        )
        path <- tempfile("epwshiftr-external-epw-", fileext = ".epw")
        tryCatch(
            snapshot$save(path = path, overwrite = TRUE),
            error = function(e) {
                cli::cli_abort(
                    "Failed to save the external {.cls Epw} object as an internal EPW snapshot.",
                    parent = e
                )
            }
        )
        if (!file.exists(path)) {
            cli::cli_abort(
                "The external {.cls Epw} object's `$save()` method did not create an EPW file."
            )
        }
        path
    }
    checkmate::assert_file_exists(source)

    if (!is.null(dir)) {
        checkmate::assert_string(dir, min.chars = 1L)
        dir <- normalizePath(path.expand(dir), winslash = "/", mustWork = FALSE)
        dir.create(dir, recursive = TRUE, showWarnings = FALSE)
        checksum <- store_hash_file(source, "sha256")
        target <- file.path(
            dir,
            sprintf("epw-%s.epw", substr(checksum, 1L, 16L))
        )
        if (
            !identical(
                normalizePath(source, winslash = "/", mustWork = TRUE),
                normalizePath(target, winslash = "/", mustWork = FALSE)
            ) &&
                !file.exists(target)
        ) {
            if (!isTRUE(file.copy(source, target, overwrite = FALSE))) {
                cli::cli_abort(
                    "Failed to persist the EPW object snapshot in {.path {dir}}."
                )
            }
        }
        source <- target
    }

    epw_file_read(source)
}
# }}}

# Normalize column storage types after reads and replacements.
# epw_file_normalize_weather {{{
epw_file_normalize_weather <- function(weather, copy = TRUE) {
    weather <- if (isTRUE(copy) || !data.table::is.data.table(weather)) {
        data.table::as.data.table(data.table::copy(weather))
    } else {
        weather
    }
    for (field in intersect(EPW_FILE_INTEGER_FIELDS, names(weather))) {
        col <- weather[[field]]
        if (!is.integer(col) || !is.null(attributes(col))) {
            data.table::set(
                weather,
                j = field,
                value = as.integer(col)
            )
        }
    }
    for (field in intersect(EPW_FILE_CHARACTER_FIELDS, names(weather))) {
        col <- weather[[field]]
        if (!is.character(col) || !is.null(attributes(col))) {
            data.table::set(
                weather,
                j = field,
                value = as.character(col)
            )
        }
    }
    for (field in intersect(EPW_FILE_NUMERIC_FIELDS, names(weather))) {
        col <- weather[[field]]
        if (!is.double(col) || !is.null(attributes(col))) {
            data.table::set(
                weather,
                j = field,
                value = as.numeric(col)
            )
        }
    }
    weather[]
}
# }}}

# Return a calculation-only copy in which every documented EPW missing
# sentinel is represented by NA. The EpwFile object keeps its original values,
# so untouched fields still round-trip with the source file's exact sentinel.
# epw_file__calculation_weather {{{
epw_file__calculation_weather <- function(weather, fields = NULL) {
    weather <- data.table::as.data.table(data.table::copy(weather))
    known_fields <- c(
        names(EPW_FILE_FIELD_SPECS),
        names(EPW_FILE_TEXT_MISSING_CODES)
    )
    if (is.null(fields)) {
        fields <- intersect(known_fields, names(weather))
    } else {
        checkmate::assert_character(
            fields,
            any.missing = FALSE,
            unique = TRUE
        )
        unknown <- setdiff(fields, known_fields)
        if (length(unknown)) {
            cli::cli_abort(
                "Unknown EPW missing-code specification{?s}: {.field {unknown}}."
            )
        }
        fields <- intersect(fields, names(weather))
    }

    for (field in intersect(fields, names(EPW_FILE_FIELD_SPECS))) {
        spec <- EPW_FILE_FIELD_SPECS[[field]]
        original <- weather[[field]]
        numeric_value <- suppressWarnings(as.numeric(original))
        missing <- !is.finite(numeric_value) |
            numeric_value == spec$missing_value
        if (is.finite(spec$missing_from)) {
            missing <- missing | numeric_value >= spec$missing_from
        }
        # Assign through the original vector so unit-bearing weather columns
        # keep their units while integer EPW fields keep their storage type.
        value <- original
        value[missing] <- NA
        data.table::set(weather, j = field, value = value)
    }
    for (field in intersect(fields, names(EPW_FILE_TEXT_MISSING_CODES))) {
        original <- as.character(weather[[field]])
        missing <- is.na(original) |
            original == EPW_FILE_TEXT_MISSING_CODES[[field]]
        original[missing] <- NA_character_
        data.table::set(weather, j = field, value = original)
    }
    weather[]
}
# }}}

# Count documented EPW missing sentinels by field and month before a method
# discards them from its calculation view. These counts support diagnostics
# without mutating or reparsing the original EPW data.
# epw_file__missing_summary {{{
epw_file__missing_summary <- function(weather, fields = NULL) {
    weather <- data.table::as.data.table(weather)
    known_fields <- c(
        names(EPW_FILE_FIELD_SPECS),
        names(EPW_FILE_TEXT_MISSING_CODES)
    )
    if (is.null(fields)) {
        fields <- intersect(known_fields, names(weather))
    } else {
        checkmate::assert_character(
            fields,
            any.missing = FALSE,
            unique = TRUE
        )
        unknown <- setdiff(fields, known_fields)
        if (length(unknown)) {
            cli::cli_abort(
                "Unknown EPW missing-code specification{?s}: {.field {unknown}}."
            )
        }
        fields <- intersect(fields, names(weather))
    }
    if (!length(fields)) {
        return(data.table::data.table())
    }

    month <- if ("month" %in% names(weather)) {
        as.integer(weather[["month"]])
    } else {
        rep.int(NA_integer_, nrow(weather))
    }
    rows <- lapply(fields, function(field) {
        if (field %in% names(EPW_FILE_FIELD_SPECS)) {
            spec <- EPW_FILE_FIELD_SPECS[[field]]
            value <- suppressWarnings(as.numeric(weather[[field]]))
            missing <- !is.finite(value) | value == spec$missing_value
            if (is.finite(spec$missing_from)) {
                missing <- missing | value >= spec$missing_from
            }
        } else {
            value <- as.character(weather[[field]])
            missing <- is.na(value) |
                value == EPW_FILE_TEXT_MISSING_CODES[[field]]
        }
        data.table::data.table(month = month, missing = missing)[,
            .(
                missing_hours = sum(missing),
                total_hours = .N
            ),
            by = "month"
        ][, epw_field := field]
    })
    out <- data.table::rbindlist(rows, use.names = TRUE, fill = TRUE)
    data.table::setcolorder(
        out,
        c("epw_field", "month", "missing_hours", "total_hours")
    )
    out[]
}
# }}}

# Construct end-of-hour timestamps from EPW date columns.
# epw_file__datetime {{{
epw_file__datetime <- function(year, month, day, hour) {
    safe_year <- as.integer(year)
    safe_year[is.na(safe_year) | safe_year < 1600L | safe_year > 9999L] <- 2001L
    month <- as.integer(month)
    day <- as.integer(day)
    size <- length(safe_year)
    # EPW supplies numeric Gregorian fields. Avoid formatting and parsing every
    # hourly row when these fields already describe a valid date. Keep unusual
    # lengths and invalid dates on the original parser path below.
    regular <- size > 0L &&
        length(month) == size &&
        length(day) == size &&
        !anyNA(month) &&
        !anyNA(day) &&
        all(month >= 1L & month <= 12L)
    if (regular) {
        leap <- safe_year %% 4L == 0L &
            (safe_year %% 100L != 0L | safe_year %% 400L == 0L)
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
        regular <- all(
            day >= 1L & day <= month_days[month] + (month == 2L & leap)
        )
    }
    if (regular) {
        # Count complete Gregorian years and months from the Unix epoch. There
        # are 477 leap days through 1969; century years need the 400-year rule.
        prior_year <- safe_year - 1
        days <- 365 *
            (safe_year - 1970) +
            prior_year %/% 4 -
            prior_year %/% 100 +
            prior_year %/% 400 -
            477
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
        days <- days + month_start[month] + (month > 2L & leap) + day - 1L
        start <- as.POSIXct(days * 86400, origin = "1970-01-01", tz = "UTC")
    } else {
        start <- as.POSIXct(
            sprintf("%04d-%02d-%02d 00:00:00", safe_year, month, day),
            tz = "UTC"
        )
    }
    start + as.numeric(hour) * 3600
}
# }}}

# Decode the nine values in the EPW LOCATION header.
# epw_file_location {{{
epw_file_location <- function(line) {
    fields <- strsplit(line, ",", fixed = TRUE)[[1L]]
    if (length(fields) < 10L) {
        cli::cli_abort("The EPW LOCATION record must contain nine values.")
    }
    list(
        city = fields[[2L]],
        state_province = fields[[3L]],
        country = fields[[4L]],
        data_source = fields[[5L]],
        wmo_number = fields[[6L]],
        latitude = suppressWarnings(as.numeric(fields[[7L]])),
        longitude = suppressWarnings(as.numeric(fields[[8L]])),
        time_zone = suppressWarnings(as.numeric(fields[[9L]])),
        elevation = suppressWarnings(as.numeric(fields[[10L]]))
    )
}
# }}}

# Format recalculated header numbers compactly and deterministically. EPW header
# fields are decimal text rather than fixed-width records.
# epw_file__header_number {{{
epw_file__header_number <- function(value, digits = 2L) {
    out <- formatC(as.numeric(value), format = "f", digits = digits)
    out <- sub("0+$", "", out)
    out <- sub("\\.$", "", out)
    out[out %in% c("-0", "")] <- "0"
    out
}
# }}}

# Parse existing ground-temperature groups. Each depth owns four soil fields
# followed by twelve monthly temperatures; malformed groups are discarded so
# the documented default soil can be generated safely.
# epw_file__ground_properties {{{
epw_file__ground_properties <- function(fields) {
    fields <- as.character(fields)
    count <- suppressWarnings(as.integer(fields[[1L]]))
    width <- 16L
    if (is.na(count) || count <= 0L || length(fields) < 1L + count * width) {
        return(data.table::data.table())
    }
    rows <- lapply(seq_len(count), function(i) {
        start <- 2L + (i - 1L) * width
        values <- suppressWarnings(as.numeric(fields[start:(start + 3L)]))
        if (
            any(!is.finite(values)) || values[[1L]] < 0 || any(values[-1L] <= 0)
        ) {
            return(NULL)
        }
        data.table::data.table(
            depth = values[[1L]],
            conductivity = values[[2L]],
            density = values[[3L]],
            specific_heat = values[[4L]]
        )
    })
    rows <- Filter(Negate(is.null), rows)
    if (!length(rows)) {
        data.table::data.table()
    } else {
        data.table::rbindlist(rows, use.names = TRUE, fill = TRUE)
    }
}
# }}}

# Calculate Kusuda-Achenbach monthly soil temperatures. The implemented
# equation is T(z,t) = Tmean - A exp(-z d) cos(2 pi (t-tmin)/P - z d), where
# d = sqrt(pi/(alpha P)); alpha is converted from m2/s to m2/day and P is one
# year. This produces the expected exponential damping and phase delay.
# epw_file__ground_temperatures {{{
epw_file__ground_temperatures <- function(weather, properties) {
    weather <- data.table::as.data.table(weather)
    temperature <- suppressWarnings(as.numeric(
        weather$dry_bulb_temperature
    ))
    valid <- is.finite(temperature) & temperature >= -70 & temperature <= 70
    monthly <- data.table::data.table(
        month = as.integer(weather$month[valid]),
        temperature = temperature[valid]
    )[, .(temperature = mean(temperature)), by = month]
    if (!all(seq_len(12L) %in% monthly$month)) {
        return(NULL)
    }
    data.table::setorder(monthly, month)
    annual_mean <- mean(temperature[valid])
    amplitude <- (max(monthly$temperature) - min(monthly$temperature)) / 2
    month_midpoint <- cumsum(c(
        0,
        c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30)
    )) +
        c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31) / 2
    t_min <- month_midpoint[[which.min(monthly$temperature)]]
    period_days <- 365
    output <- vector("list", nrow(properties))
    for (i in seq_len(nrow(properties))) {
        property <- properties[i]
        alpha_day <- property$conductivity[[1L]] /
            (property$density[[1L]] * property$specific_heat[[1L]]) *
            86400
        if (!is.finite(alpha_day) || alpha_day <= 0) {
            return(NULL)
        }
        damping <- sqrt(pi / (alpha_day * period_days))
        depth <- property$depth[[1L]]
        phase <- 2 *
            pi *
            (month_midpoint - t_min) /
            period_days -
            depth * damping
        soil <- annual_mean - amplitude * exp(-depth * damping) * cos(phase)
        output[[i]] <- c(
            epw_file__header_number(depth, 2L),
            epw_file__header_number(property$conductivity[[1L]], 3L),
            epw_file__header_number(property$density[[1L]], 1L),
            epw_file__header_number(property$specific_heat[[1L]], 1L),
            epw_file__header_number(soil, 2L)
        )
    }
    c(as.character(nrow(properties)), unlist(output, use.names = FALSE))
}
# }}}

# Convert hourly temperatures to one cyclic calendar year for complete rolling
# seven-day selection. Invalid EPW sentinel temperatures are excluded.
# epw_file__daily_temperatures {{{
epw_file__daily_temperatures <- function(weather) {
    weather <- data.table::as.data.table(weather)
    value <- suppressWarnings(as.numeric(weather$dry_bulb_temperature))
    valid <- is.finite(value) & value >= -70 & value <= 70
    daily <- data.table::data.table(
        month = as.integer(weather$month[valid]),
        day = as.integer(weather$day[valid]),
        value = value[valid]
    )[, .(temperature = mean(value)), by = .(month, day)]
    leap <- any(daily$month == 2L & daily$day == 29L)
    year <- if (leap) 2000L else 2001L
    daily[, date := as.Date(sprintf("%04d-%02d-%02d", year, month, day))]
    daily <- daily[!is.na(date)]
    data.table::setorder(daily, date)
    expected <- if (leap) 366L else 365L
    if (
        nrow(daily) != expected ||
            any(diff(as.integer(daily$date)) != 1L)
    ) {
        return(data.table::data.table())
    }
    daily[, index := seq_len(.N)]
    daily[]
}
# }}}

# Define meteorological seasons by hemisphere. Equatorial locations use the
# northern ordering only as a deterministic header convention.
# epw_file__season_months {{{
epw_file__season_months <- function(latitude) {
    if (is.finite(latitude) && latitude < 0) {
        list(
            spring = 9:11,
            summer = c(12L, 1L, 2L),
            autumn = 3:5,
            winter = 6:8
        )
    } else {
        list(
            spring = 3:5,
            summer = 6:8,
            autumn = 9:11,
            winter = c(12L, 1L, 2L)
        )
    }
}
# }}}

# Select one full rolling seven-day window. Extreme summer/winter windows use
# maximum/minimum weekly mean temperature; typical windows minimize absolute
# distance to the corresponding seasonal daily mean. Ties use the earliest
# calendar start index.
# epw_file__select_week {{{
epw_file__select_week <- function(
    daily,
    months,
    kind = c("typical", "maximum", "minimum")
) {
    kind <- match.arg(kind)
    count <- nrow(daily)
    if (!count) {
        return(NULL)
    }
    wrap_idx <- seq_len(6L)
    temp <- daily[["temperature"]]
    in_season <- as.integer(daily[["month"]] %in% months)
    ext_in_season <- c(in_season, in_season[wrap_idx])
    season_count <- data.table::frollsum(
        ext_in_season,
        n = 7L,
        align = "left",
        algo = "exact"
    )[seq_len(count)]
    valid <- which(season_count == 7)
    if (!length(valid)) {
        return(NULL)
    }
    ext_temp <- c(temp, temp[wrap_idx])
    week_temp <- data.table::frollmean(
        ext_temp,
        n = 7L,
        align = "left",
        algo = "exact"
    )[valid]

    if (identical(kind, "maximum")) {
        best_pos <- which.max(week_temp)
        if (!length(best_pos)) {
            best_pos <- 1L
        }
        best_start <- valid[[best_pos]]
        return(data.table::data.table(
            start = best_start,
            stop = ((best_start + 5L) %% count) + 1L,
            temperature = week_temp[[best_pos]]
        ))
    }
    if (identical(kind, "minimum")) {
        best_pos <- which.min(week_temp)
        if (!length(best_pos)) {
            best_pos <- 1L
        }
        best_start <- valid[[best_pos]]
        return(data.table::data.table(
            start = best_start,
            stop = ((best_start + 5L) %% count) + 1L,
            temperature = week_temp[[best_pos]]
        ))
    }
    target <- mean(temp[in_season == 1L])
    distance <- abs(week_temp - target)
    best_pos <- which.min(distance)
    if (!length(best_pos)) {
        best_pos <- 1L
    }
    best_start <- valid[[best_pos]]
    data.table::data.table(
        start = best_start,
        stop = ((best_start + 5L) %% count) + 1L,
        temperature = week_temp[[best_pos]],
        distance = distance[[best_pos]]
    )
}
# }}}

# Generate the six EPW typical/extreme period groups from complete rolling
# windows, using hemisphere-aware meteorological seasons.
# epw_file__typical_extreme_periods {{{
epw_file__typical_extreme_periods <- function(weather, latitude) {
    daily <- epw_file__daily_temperatures(weather)
    if (!nrow(daily)) {
        return(NULL)
    }
    seasons <- epw_file__season_months(latitude)
    definitions <- list(
        list("Summer - Extreme Week", "Extreme", "summer", "maximum"),
        list("Summer - Typical Week", "Typical", "summer", "typical"),
        list("Winter - Extreme Week", "Extreme", "winter", "minimum"),
        list("Winter - Typical Week", "Typical", "winter", "typical"),
        list("Spring - Typical Week", "Typical", "spring", "typical"),
        list("Autumn - Typical Week", "Typical", "autumn", "typical")
    )
    fields <- list("6")
    for (definition in definitions) {
        week <- epw_file__select_week(
            daily,
            seasons[[definition[[3L]]]],
            definition[[4L]]
        )
        if (is.null(week)) {
            return(NULL)
        }
        start <- daily[week$start[[1L]]]
        stop <- daily[week$stop[[1L]]]
        fields <- c(
            fields,
            list(
                definition[[1L]],
                definition[[2L]],
                sprintf("%d/%d", start$month[[1L]], start$day[[1L]]),
                sprintf("%d/%d", stop$month[[1L]], stop$day[[1L]])
            )
        )
    }
    unlist(fields, use.names = FALSE)
}
# }}}

# Apply the profile's three header policies to one persisted morphed hourly
# result. Recalculation happens immediately before final EPW serialization, so
# resumed writes derive identical headers from the durable Parquet artifact.
# epw_file__apply_morph_headers {{{
epw_file__apply_morph_headers <- function(epw, weather, options) {
    if (!inherits(epw, "EpwFile") || is.null(options)) {
        return(invisible(epw))
    }
    if (identical(options$design_conditions, "drop")) {
        epw$header("DESIGN CONDITIONS", "0")
    }
    if (identical(options$ground_temperatures, "recalculate")) {
        properties <- epw_file__ground_properties(
            epw$header("GROUND TEMPERATURES")
        )
        if (!nrow(properties)) {
            properties <- data.table::data.table(
                depth = c(0.5, 2, 4),
                conductivity = 1.08,
                density = 962,
                specific_heat = 2576
            )
        }
        fields <- epw_file__ground_temperatures(weather, properties)
        if (!is.null(fields)) {
            epw$header("GROUND TEMPERATURES", fields)
        }
    }
    if (identical(options$typical_extreme_periods, "recalculate")) {
        latitude <- suppressWarnings(as.numeric(epw$location()$latitude))
        fields <- epw_file__typical_extreme_periods(weather, latitude)
        if (!is.null(fields)) {
            epw$header("TYPICAL/EXTREME PERIODS", fields)
        }
    }
    invisible(epw)
}
# }}}

# Return the explicit physical unit associated with an EPW weather field.
# epw_file_unit {{{
epw_file_unit <- function(field) {
    value <- unname(EPW_FILE_UNITS[field])
    if (is.null(value) || !length(value) || is.na(value)) {
        NA_character_
    } else {
        value
    }
}
# }}}

# Identify finite values that match a numeric EPW field's documented missing
# sentinel (exact code or threshold). Non-finite values (NA/NaN/Inf) are always
# FALSE so they remain distinct from inherent EPW missing sentinels.
# epw_file__is_missing_sentinel {{{
epw_file__is_missing_sentinel <- function(value, spec) {
    finite <- is.finite(value)
    sentinel <- finite & value == spec$missing_value
    if (is.finite(spec$missing_from)) {
        sentinel <- sentinel | (finite & value >= spec$missing_from)
    }
    sentinel
}
# }}}

# Read back a freshly written temporary EPW file through the standard parser.
# Isolated as a named helper so readback verification failures can be tested
# deterministically without fragile filesystem permission hacks.
# epw_file__readback_read {{{
epw_file__readback_read <- function(path) {
    epw_file_read(path)
}
# }}}

# Verify that a serialized temporary EPW file parses cleanly and round-trips
# all eight header records, row count, timeline columns, and hourly weather
# values before atomic publication to the target path.
# epw_file__verify_readback {{{
epw_file__verify_readback <- function(
    path,
    expected_headers,
    expected_weather
) {
    reloaded <- tryCatch(
        epw_file__readback_read(path),
        error = function(e) {
            cli::cli_abort(
                c(
                    "EPW readback verification failed for {.path {path}}.",
                    "x" = conditionMessage(e)
                ),
                parent = e
            )
        }
    )
    actual_headers <- vapply(
        reloaded$headers(),
        epw_file__serialize_header,
        character(1L)
    )
    if (!identical(actual_headers, expected_headers)) {
        cli::cli_abort(
            "EPW readback verification failed: header records in {.path {path}} did not round-trip losslessly."
        )
    }
    actual_weather <- reloaded$data()
    if (nrow(actual_weather) != nrow(expected_weather)) {
        cli::cli_abort(
            "EPW readback verification failed: expected {nrow(expected_weather)} rows in {.path {path}}, found {nrow(actual_weather)}."
        )
    }
    missing_cols <- setdiff(EPW_FILE_COLUMNS, names(actual_weather))
    if (length(missing_cols)) {
        cli::cli_abort(
            "EPW readback verification failed: missing column(s) {.field {missing_cols}} in {.path {path}}."
        )
    }
    for (col in EPW_FILE_INTEGER_FIELDS) {
        if (
            !identical(
                as.integer(actual_weather[[col]]),
                as.integer(expected_weather[[col]])
            )
        ) {
            cli::cli_abort(
                "EPW readback verification failed: integer field {.field {col}} changed during serialization."
            )
        }
    }
    for (col in EPW_FILE_CHARACTER_FIELDS) {
        exp_chr <- as.character(expected_weather[[col]])
        exp_chr[is.na(exp_chr)] <- ""
        act_chr <- as.character(actual_weather[[col]])
        act_chr[is.na(act_chr)] <- ""
        if (!identical(act_chr, exp_chr)) {
            cli::cli_abort(
                "EPW readback verification failed: text field {.field {col}} changed during serialization."
            )
        }
    }
    for (col in EPW_FILE_NUMERIC_FIELDS) {
        exp_num <- as.numeric(expected_weather[[col]])
        act_num <- as.numeric(actual_weather[[col]])
        exp_fin <- is.finite(exp_num)
        act_fin <- is.finite(act_num)
        if (!identical(act_fin, exp_fin)) {
            cli::cli_abort(
                "EPW readback verification failed: finite mask of field {.field {col}} changed during serialization."
            )
        }
        if (any(exp_fin)) {
            diff_val <- abs(act_num[exp_fin] - exp_num[exp_fin])
            tol <- 1e-8 * pmax(1, abs(exp_num[exp_fin]))
            if (any(diff_val > tol)) {
                cli::cli_abort(
                    "EPW readback verification failed: numeric field {.field {col}} diverged during serialization."
                )
            }
        }
    }
    invisible(reloaded)
}
# }}}

# Apply the EPW missing sentinels and principal physical bounds used by fields
# that morphing can change. When `audit = TRUE`, returns both the filled table
# and per-field counts separating baseline-inherent missingness (sentinels or
# baseline-propagated plain NAs on rows already missing in `baseline`) from
# newly introduced non-finite, out-of-range, or pre-filled sentinel anomalies.
# epw_file_fill_abnormal {{{
epw_file_fill_abnormal <- function(
    weather,
    missing = TRUE,
    out_of_range = TRUE,
    special = TRUE,
    copy = TRUE,
    baseline = NULL,
    audit = FALSE
) {
    checkmate::assert_flag(missing)
    checkmate::assert_flag(out_of_range)
    checkmate::assert_flag(special)
    checkmate::assert_flag(copy)
    checkmate::assert_flag(audit)
    if (!is.null(baseline)) {
        checkmate::assert_data_frame(baseline)
    }
    weather <- if (isTRUE(copy) || !data.table::is.data.table(weather)) {
        data.table::as.data.table(data.table::copy(weather))
    } else {
        weather
    }
    numeric_fields <- intersect(names(EPW_FILE_FIELD_SPECS), names(weather))
    text_fields <- intersect(names(EPW_FILE_TEXT_MISSING_CODES), names(weather))
    checked_fields <- c(numeric_fields, text_fields)
    n_fields <- length(checked_fields)
    if (isTRUE(audit)) {
        inherent_missing <- integer(n_fields)
        replaced_nonfinite <- integer(n_fields)
        replaced_out_of_range <- integer(n_fields)
        replaced_sentinel <- integer(n_fields)
        replaced_total <- integer(n_fields)
    }
    has_aligned_baseline <- !is.null(baseline) &&
        nrow(baseline) == nrow(weather)
    field_idx <- 0L

    for (field in numeric_fields) {
        field_idx <- field_idx + 1L
        spec <- EPW_FILE_FIELD_SPECS[[field]]
        orig <- weather[[field]]
        value <- if (is.double(orig) && is.null(attributes(orig))) {
            orig
        } else {
            suppressWarnings(as.numeric(orig))
        }
        is_nonfinite <- !is.finite(value)
        is_sentinel <- epw_file__is_missing_sentinel(value, spec)
        is_oor <- !is_nonfinite &
            !is_sentinel &
            (value < spec$minimum | value > spec$maximum)

        replace_nonfinite <- if (isTRUE(missing) || isTRUE(special)) {
            is_nonfinite
        } else {
            rep.int(FALSE, length(value))
        }
        replace_oor <- if (isTRUE(out_of_range)) {
            is_oor
        } else {
            rep.int(FALSE, length(value))
        }
        canonicalize_sentinel <- if (isTRUE(special)) {
            is_sentinel
        } else {
            rep.int(FALSE, length(value))
        }

        if (isTRUE(audit)) {
            n_prop_na <- 0L
            n_inherent_sentinel <- as.integer(sum(is_sentinel))
            n_new_sentinel <- 0L
            has_nf <- any(replace_nonfinite)
            # Only audit baseline-valid sentinels as newly replaced when
            # `special = TRUE`; with `special = FALSE` no sentinel
            # canonicalization or replacement occurs.
            has_sent <- isTRUE(special) && n_inherent_sentinel > 0L
            if (
                isTRUE(has_aligned_baseline) &&
                    field %in% names(baseline) &&
                    (has_nf || has_sent)
            ) {
                # Only rows already missing in the baseline EPW (missing
                # sentinel or plain NA) count as baseline-inherent missingness.
                # A sentinel now present on a baseline-valid row (e.g., from a
                # backend that pre-fills EPW sentinels before write) is audited
                # as a newly introduced abnormal replacement when `special = TRUE`.
                base_val <- suppressWarnings(as.numeric(baseline[[field]]))
                base_missing <- epw_file__is_missing_sentinel(base_val, spec) |
                    (is.na(base_val) & !is.nan(base_val))
                if (has_nf) {
                    plain_na <- replace_nonfinite &
                        is.na(value) &
                        !is.nan(value)
                    if (any(plain_na)) {
                        n_prop_na <- as.integer(sum(plain_na & base_missing))
                    }
                }
                if (has_sent) {
                    n_inherent_sentinel <- as.integer(sum(
                        is_sentinel & base_missing
                    ))
                    n_new_sentinel <- as.integer(sum(
                        is_sentinel & !base_missing
                    ))
                }
            }
            n_nf <- as.integer(sum(replace_nonfinite)) - n_prop_na
            n_oor <- as.integer(sum(replace_oor))
            inherent_missing[[field_idx]] <- n_inherent_sentinel + n_prop_na
            replaced_nonfinite[[field_idx]] <- n_nf
            replaced_out_of_range[[field_idx]] <- n_oor
            replaced_sentinel[[field_idx]] <- n_new_sentinel
            replaced_total[[field_idx]] <- n_nf + n_oor + n_new_sentinel
        }

        invalid <- replace_nonfinite | replace_oor | canonicalize_sentinel
        has_invalid <- any(invalid)
        is_int_field <- field %in% EPW_FILE_INTEGER_FIELDS
        if (
            !has_invalid &&
                is.null(attributes(orig)) &&
                ((is_int_field && is.integer(orig)) ||
                    (!is_int_field && is.double(orig)))
        ) {
            next
        }
        if (has_invalid) {
            value[invalid] <- spec$missing_value
        }
        if (is_int_field) {
            value <- as.integer(round(value))
        }
        data.table::set(weather, j = field, value = value)
    }

    for (field in text_fields) {
        field_idx <- field_idx + 1L
        missing_code <- EPW_FILE_TEXT_MISSING_CODES[[field]]
        orig <- weather[[field]]
        value <- if (is.character(orig) && is.null(attributes(orig))) {
            orig
        } else {
            as.character(orig)
        }
        is_na_val <- is.na(value)
        is_sentinel <- !is_na_val & value == missing_code
        replace_na <- if (isTRUE(missing) || isTRUE(special)) {
            is_na_val
        } else {
            rep.int(FALSE, length(value))
        }
        canonicalize_sentinel <- if (isTRUE(special)) {
            is_sentinel
        } else {
            rep.int(FALSE, length(value))
        }

        if (isTRUE(audit)) {
            n_prop_na <- 0L
            n_inherent_sentinel <- as.integer(sum(is_sentinel))
            n_new_sentinel <- 0L
            has_na <- any(replace_na)
            has_sent <- isTRUE(special) && n_inherent_sentinel > 0L
            if (
                isTRUE(has_aligned_baseline) &&
                    field %in% names(baseline) &&
                    (has_na || has_sent)
            ) {
                base_val <- as.character(baseline[[field]])
                base_missing <- is.na(base_val) | base_val == missing_code
                if (has_na) {
                    n_prop_na <- as.integer(sum(replace_na & base_missing))
                }
                if (has_sent) {
                    n_inherent_sentinel <- as.integer(sum(
                        is_sentinel & base_missing
                    ))
                    n_new_sentinel <- as.integer(sum(
                        is_sentinel & !base_missing
                    ))
                }
            }
            n_nf <- as.integer(sum(replace_na)) - n_prop_na
            inherent_missing[[field_idx]] <- n_inherent_sentinel + n_prop_na
            replaced_nonfinite[[field_idx]] <- n_nf
            replaced_out_of_range[[field_idx]] <- 0L
            replaced_sentinel[[field_idx]] <- n_new_sentinel
            replaced_total[[field_idx]] <- n_nf + n_new_sentinel
        }

        invalid <- replace_na | canonicalize_sentinel
        has_invalid <- any(invalid)
        if (!has_invalid && is.character(orig) && is.null(attributes(orig))) {
            next
        }
        if (has_invalid) {
            value[invalid] <- missing_code
        }
        data.table::set(weather, j = field, value = value)
    }

    if (isTRUE(audit)) {
        audit_dt <- data.table::data.table(
            epw_field = checked_fields,
            inherent_missing = inherent_missing,
            replaced_nonfinite = replaced_nonfinite,
            replaced_out_of_range = replaced_out_of_range,
            replaced_sentinel = replaced_sentinel,
            replaced_total = replaced_total
        )
        return(list(weather = weather[], audit = audit_dt))
    }
    weather[]
}
# }}}

# EPW output helpers
# disclaimer_comment {{{
disclaimer_comment <- function(case) {
    paste0(
        "This climate change adapted weather file, which bases on ",
        case,
        " ",
        "ensemble data, has been generated using the epwshiftr tool V",
        utils::packageVersion("epwshiftr"),
        ". ",
        "The original weather file used for generating this climate change ",
        "adapted weather data may be copyrighted material. Therefore, generated ",
        "weather files can only be used by persons or entities who possess the ",
        "corresponding licensed weather file. ",
        "DISCLAIMER OF WARRANTIES: ",
        "The data is provided 'as is' without warranty of any kind, either expressed or implied. ",
        "The entire risk as to the quality and performance of the calculated climate change ",
        "weather data in this file is with you. In no event will the authors of the ",
        "weather file generation tool be liable to you for any damages, including ",
        "without limitation any lost profits, lost savings, or other incidental or ",
        "consequential damages arising out of the use or inability to use this data."
    )
}
# }}}

# vim: fdm=marker :
