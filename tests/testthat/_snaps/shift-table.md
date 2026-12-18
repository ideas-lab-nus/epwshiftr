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

