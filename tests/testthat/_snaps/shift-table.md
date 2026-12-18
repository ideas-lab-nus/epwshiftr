# print.shift_table() renders compact views and formatting edge cases

    Code
      print(tr, n = 4L, width = 100L)
    Output
      # <shift_table: transforms> 17 x 21
      +---------+-------------------+----------------+---------------------+--------------+
      | scale   | method            | reconstruction | output_type         | status       |
      | <char>  | <char>            | <char>         | <char>              | <char>       |
      +---------+-------------------+----------------+---------------------+--------------+
      | monthly | original_morphing | -              | representative_year | production   |
      | monthly | epwshiftr         | -              | representative_year | production   |
      | monthly | bws_btws          | -              | representative_year | experimental |
      | daily   | epwshiftr         | power          | representative_year | experimental |
      +---------+-------------------+----------------+---------------------+--------------+
      # i 13 more row(s). Use `print(x, n = Inf)` for all rows.
      # i 16 more column(s): label, reconstruction_label, default_reconstruction, required_inputs,
      #   optional_inputs, source_frequencies, ... (+10 more). Use `data.table::as.data.table(x)` or
      #   `print(x, all = TRUE)`.
    Code
      print(tr, n = 4L, width = 80L)
    Output
      # <shift_table: transforms> 17 x 21
      +---------+-------------------+----------------+---------------------+
      | scale   | method            | reconstruction | output_type         |
      | <char>  | <char>            | <char>         | <char>              |
      +---------+-------------------+----------------+---------------------+
      | monthly | original_morphing | -              | representative_year |
      | monthly | epwshiftr         | -              | representative_year |
      | monthly | bws_btws          | -              | representative_year |
      | daily   | epwshiftr         | power          | representative_year |
      +---------+-------------------+----------------+---------------------+
      # i 13 more row(s). Use `print(x, n = Inf)` for all rows.
      # i 17 more column(s): label, reconstruction_label, default_reconstruction,
      #   required_inputs, optional_inputs, source_frequencies, ... (+11 more). Use
      #   `data.table::as.data.table(x)` or `print(x, all = TRUE)`.
    Code
      print(narrow_tbl, width = 40L)
    Output
      # <shift_table> 2 x 3
      +-------------------+------------+
      | method            | long_col   |
      | <char>            | <char>     |
      +-------------------+------------+
      | original_morphing | production |
      | epwshiftr         | production |
      +-------------------+------------+
      # i 1 more column(s):
      #   mean_global_horizontal_radiation_wh_
      #   m2.
      #   Use `data.table::as.data.table(x)`
      #   or `print(x, all = TRUE)`.
    Code
      print(tr[scale == "monthly"], width = 100L)
    Output
      # <shift_table: transforms> 3 x 21
      +---------+-------------------+----------------+---------------------+--------------+
      | scale   | method            | reconstruction | output_type         | status       |
      | <char>  | <char>            | <char>         | <char>              | <char>       |
      +---------+-------------------+----------------+---------------------+--------------+
      | monthly | original_morphing | -              | representative_year | production   |
      | monthly | epwshiftr         | -              | representative_year | production   |
      | monthly | bws_btws          | -              | representative_year | experimental |
      +---------+-------------------+----------------+---------------------+--------------+
      # i 16 more column(s): label, reconstruction_label, default_reconstruction, required_inputs,
      #   optional_inputs, source_frequencies, ... (+10 more). Use `data.table::as.data.table(x)` or
      #   `print(x, all = TRUE)`.
    Code
      print(tr[1:3, .(method, status)], width = 100L)
    Output
      # <shift_table> 3 x 2
      +-------------------+--------------+
      | method            | status       |
      | <char>            | <char>       |
      +-------------------+--------------+
      | original_morphing | production   |
      | epwshiftr         | production   |
      | bws_btws          | experimental |
      +-------------------+--------------+
    Code
      print(tr_copy, n = 3L, width = 120L)
    Output
      # <shift_table: transforms> 17 x 22
      +---------+-------------------+----------------+---------------------+--------------+------------------+-------------+
      | scale   | method            | reconstruction | output_type         | status       | min_period_years | custom_note |
      | <char>  | <char>            | <char>         | <char>              | <char>       | <int>            | <char>      |
      +---------+-------------------+----------------+---------------------+--------------+------------------+-------------+
      | monthly | original_morphing | -              | representative_year | production   |                1 | ok          |
      | monthly | epwshiftr         | -              | representative_year | production   |                1 | ok          |
      | monthly | bws_btws          | -              | representative_year | experimental |                1 | ok          |
      +---------+-------------------+----------------+---------------------+--------------+------------------+-------------+
      # i 14 more row(s). Use `print(x, n = Inf)` for all rows.
      # i 15 more column(s): label, reconstruction_label, default_reconstruction, required_inputs, optional_inputs,
      #   source_frequencies, ... (+9 more). Use `data.table::as.data.table(x)` or `print(x, all = TRUE)`.
    Code
      print(tr[1:2, .(method, `my note` = label)], width = 40L)
    Output
      # <shift_table> 2 x 2
      +-------------------+------------------+
      | method            | my note          |
      | <char>            | <char>           |
      +-------------------+------------------+
      | original_morphing | Original mont... |
      | epwshiftr         | Enhanced epws... |
      +-------------------+------------------+
    Code
      print(tr[1:2, .(method, required_inputs)], width = 100L)
    Output
      # <shift_table> 2 x 2
      +-------------------+--------------------------+
      | method            | required_inputs          |
      | <char>            | <list>                   |
      +-------------------+--------------------------+
      | original_morphing | <3 WeatherInputRequir... |
      | epwshiftr         | <2 WeatherInputRequir... |
      +-------------------+--------------------------+
    Code
      print(tr[1L, .(mean_global_horizontal_radiation_wh_m2 = label)], width = 40L)
    Output
      # <shift_table> 1 x 1
      +--------------------------------------+
      | mean_global_horizontal_radiation_... |
      | <char>                               |
      +--------------------------------------+
      | Original monthly morphing            |
      +--------------------------------------+
    Code
      print(tr[1L, .(method, method = toupper(method))], width = 80L)
    Output
      # <shift_table> 1 x 2
      +-------------------+-------------------+
      | method            | method            |
      | <char>            | <char>            |
      +-------------------+-------------------+
      | original_morphing | ORIGINAL_MORPHING |
      +-------------------+-------------------+
    Code
      print(outs_det, width = 160L)
    Output
      # <shift_table: outputs> 1 x 10
      +-------------------+-----------+---------------+--------+-----------+-------------------+---------------------+----------------+
      | method            | model     | experiment_id | period | qa_status | readback_verified | output_type         | export_path    |
      | <char>            | <char>    | <char>        | <char> | <char>    | <lgcl>            | <char>              | <char>         |
      +-------------------+-----------+---------------+--------+-----------+-------------------+---------------------+----------------+
      | original_morphing | EC-Earth3 | ssp585        | 2060s  | ok        | yes               | representative_year | /tmp/out-a.epw |
      +-------------------+-----------+---------------+--------+-----------+-------------------+---------------------+----------------+
      # i 2 more column(s): weather_year, path. Use `data.table::as.data.table(x)` or `print(x, all = TRUE)`.
    Code
      print(outs_multi, width = 120L)
    Output
      # <shift_table: outputs> 1 x 10
      +-------------------+-----------+---------------+--------+--------------+-----------+-------------------+--------------+
      | method            | model     | experiment_id | period | weather_year | qa_status | readback_verified | output_type  |
      | <char>            | <char>    | <char>        | <char> | <int>        | <char>    | <lgcl>            | <char>       |
      +-------------------+-----------+---------------+--------+--------------+-----------+-------------------+--------------+
      | original_morphing | EC-Earth3 | ssp585        | 2060s  |         2060 | ok        | yes               | represent... |
      +-------------------+-----------+---------------+--------+--------------+-----------+-------------------+--------------+
      # i 2 more column(s): export_path, path. Use `data.table::as.data.table(x)` or `print(x, all = TRUE)`.
    Code
      print(outs_mixed, width = 200L)
    Output
      # <shift_table: outputs> 2 x 10
      +-------------------+-----------+---------------+--------+-----------+-------------------+---------------------+----------------+---------------+
      | method            | model     | experiment_id | period | qa_status | readback_verified | output_type         | export_path    | path          |
      | <char>            | <char>    | <char>        | <char> | <char>    | <lgcl>            | <char>              | <char>         | <char>        |
      +-------------------+-----------+---------------+--------+-----------+-------------------+---------------------+----------------+---------------+
      | original_morphing | EC-Earth3 | ssp585        | 2060s  | ok        | yes               | representative_year | -              | outputs/a.epw |
      | original_morphing | EC-Earth3 | ssp585        | 2060s  | ok        | yes               | representative_year | /tmp/out-a.epw | outputs/a.epw |
      +-------------------+-----------+---------------+--------+-----------+-------------------+---------------------+----------------+---------------+
      # i 1 more column(s): weather_year. Use `data.table::as.data.table(x)` or `print(x, all = TRUE)`.
    Code
      print(sum_plain, width = 92L)
    Output
      # <shift_table: summary> 1 x 7
      +-----------+-----------+----------+--------+-----------+-----------+
      | method    | model     | scenario | period | status    | epw_files |
      | <char>    | <char>    | <char>   | <char> | <char>    | <int>     |
      +-----------+-----------+----------+--------+-----------+-----------+
      | epwshiftr | EC-Earth3 | ssp585   | 2060s  | completed |         1 |
      +-----------+-----------+----------+--------+-----------+-----------+
      # i 1 more column(s): site_id. Use `data.table::as.data.table(x)` or `print(x, all =
      #   TRUE)`.
    Code
      print(sum_weather, width = 120L)
    Output
      # <shift_table: summary> 1 x 8
      +-----------+-----------+----------+--------+-----------+--------------------+-----------+
      | method    | model     | scenario | period | epw_files | mean_temperature_c | status    |
      | <char>    | <char>    | <char>   | <char> | <int>     | <num>              | <char>    |
      +-----------+-----------+----------+--------+-----------+--------------------+-----------+
      | epwshiftr | EC-Earth3 | ssp585   | 2060s  |         1 |              28.12 | completed |
      +-----------+-----------+----------+--------+-----------+--------------------+-----------+
      # i 1 more column(s): site_id. Use `data.table::as.data.table(x)` or `print(x, all = TRUE)`.
    Code
      print(explain_det, width = 120L)
    Output
      # <shift_table: explain> 1 x 4
      +-----------+-----------+-----------+----------------------------+
      | method    | model     | step      | detail                     |
      | <char>    | <char>    | <char>    | <char>                     |
      +-----------+-----------+-----------+----------------------------+
      | epwshiftr | EC-Earth3 | transform | Daily temperature morphing |
      +-----------+-----------+-----------+----------------------------+
    Code
      print(multiline_tbl, width = 90L)
    Output
      # <shift_table> 1 x 6
      +----------+--------+-------------------+-----------+-----------+------------------------+
      | severity | stage  | method            | model     | code      | message                |
      | <char>   | <char> | <char>            | <char>    | <char>    | <char>                 |
      +----------+--------+-------------------+-----------+-----------+------------------------+
      | warning  | morph  | original_morphing | EC-Earth3 | multiline | line1 line2 ok long... |
      +----------+--------+-------------------+-----------+-----------+------------------------+
    Code
      print(tr[0L])
    Output
      # <shift_table: transforms> 0 x 21
      # Columns (21): scale, method, label, reconstruction, reconstruction_label, default_reconstruction, required_inputs, optional_inputs, ... (+13 more)

