# openalexEcosystemCore (development)

* Shared helpers that replace copies in the ecosystem packages: `eco_duckdb()`,
  `eco_con()`, `eco_parse_bytes()`, `eco_total_ram_bytes()`, `eco_sql_str()`,
  `eco_sql_list()`, `eco_normalize_doi()`, `eco_oa_id()`, `eco_is_oa_id()`,
  `eco_id_key()`, `eco_id_block()`, `eco_real_path()`, `eco_check_name()`,
  `eco_copy_partitions()`, `eco_replace_file()`, `eco_request()`,
  `eco_requests()`, `eco_write_query_json()` (writes `writer: "<package> <version>"`),
  `eco_html_escape()`, `eco_parquet_files()` and `standard_link_columns()`.
* httr2 is suggested, not imported: only `eco_request()` needs it.
