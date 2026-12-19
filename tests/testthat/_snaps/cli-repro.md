# shift config validate checks Draft 2020-12 Specs, baselines, and paths

    Code
      invisible(epwshiftr_cli(c("shift", "config", "example", "--output", ex_human_path)))
    Message
      ══ Shift config example ════════════════════════════════════════════════════════════════════════════════════════════════
      
      ── Summary ─────────────────────────────────────────────────────────────────────────────────────────────────────────────
      Status: written
      Output: <tempdir>/run/spec-human.json
    Code
      invisible(epwshiftr_cli(c("shift", "config", "validate", "--config", ex_human_path, "--baseline", paste0("Singapore=",
        epw_copy), "--dir", file.path(tmp, "outputs"))))
    Message
      ══ Shift config validation ═════════════════════════════════════════════════════════════════════════════════════════════
      
      ── Requested workflow ──────────────────────────────────────────────────────────────────────────────────────────────────
      Baseline: Singapore: <tempdir>/run/baselines/SGP_Singapore.486980_IWEC.epw
      Methods: original_morphing / monthly / original_morphing_field_equations [production]
      Models: BCC-CSM2-MR
      Common Models: ✔
      Scenarios: ssp126, ssp585
      Periods: 2060s (2055–2065)
      Reference: model_historical · historical · reference 1995–2014
      Calibration: none
      Output: <tempdir>/run/outputs
      
      ── Summary ─────────────────────────────────────────────────────────────────────────────────────────────────────────────
      Status: valid
      Config: <tempdir>/run/spec-human.json
      Validation: local
      Readiness: local_checks_passed
      
      ── Cases ───────────────────────────────────────────────────────────────────────────────────────────────────────────────
      ℹ No rows.
      
      ── Plan ────────────────────────────────────────────────────────────────────────────────────────────────────────────────
      ┌───────────┬─────────────────────────────────────────────────────────────┐
      │ Step      │ Detail                                                      │
      │ <char>    │ <char>                                                      │
      ├───────────┼─────────────────────────────────────────────────────────────┤
      │ methods   │ monthly original_morphing original_morphing_field_equations │
      │ models    │ BCC-CSM2-MR                                                 │
      │ discovery │ Not checked locally; use --network or shift run --dry-run   │
      └───────────┴─────────────────────────────────────────────────────────────┘
      
      ── Selected models ─────────────────────────────────────────────────────────────────────────────────────────────────────
      ℹ No rows.
      
      ── Readiness checks ────────────────────────────────────────────────────────────────────────────────────────────────────
      ℹ No rows.

