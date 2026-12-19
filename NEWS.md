# openalexEcosystemCore (development version)

# openalexEcosystemCore 0.3.0

* `eco_oql_format()` lays out an OQL query for reading (#4): the head line, one condition per line, `has (...)` lists with one term per line (split only at a top-level `OR`), `is (...)` lists broken only when longer than `width`; `or` and the `and` joining conditions in capitals. Reads the OQL OpenAlex returns (multi-line lists are joined) and the flat form. Renderers `eco_oql_render_text()`, `eco_oql_render_html()` and `eco_oql_render_pandoc()` (Word via pandoc, with the styles of `eco_oql_docx_styles()`). The formatted query translates to the same OQO (checked against `/query`); an `and` inside a list keeps its case, since OQL's proximity form fails with `AND`.
  Settings (`width`, `indent_first`, `indent_or`, `break_is_lists`, and the `word` font, size, shading and colours) come from the arguments, then the project's `oql_format.json`, then the defaults; `eco_oql_config()` returns them. A missing `oql_format.json` is written with all defaults (with a message); `config = NULL` reads and writes nothing.

# openalexEcosystemCore 0.2.0

* Moved to its own repository, <https://github.com/openalexPro/openalexEcosystemCore> (was `pkg/` of openalexPro_Ecosystem). Install from GitHub with `pak::pak("openalexPro/openalexEcosystemCore")`; `use_compliance()` writes that `Remotes:` entry.
* Agent skills (#7): `skill_list()` and `skill_install()` list and install package skills (`inst/skills/`) and the ecosystem skills of the root repository (`skills/`, downloaded from `main` or `rev`) for Claude, Codex, Gemini, `.agents` or as zip; `check_skills()` and `expect_valid_skills()` check them; `check_package()` checks STANDARD P11. Ships its own skill `openalex-ecosystemcore`.
  The setting `skills_source` installs the ecosystem skills from a local folder; their version is the folder's last commit (`-dirty` with uncommitted changes), so `skill_list()` shows `"outdated"` after the skills change.
* Tests no longer see the user's saved settings.

* **Breaking:** argument names follow STANDARD P10: `compliance_report(output =)` (was `out_dir`), `standard_example_corpus(output)` and `eco_copy_partitions(project_folder, output)` (were `out`). `check_package()` checks P10.

* Shared helpers that replace copies in the ecosystem packages: `eco_duckdb()`,
  `eco_con()`, `eco_parse_bytes()`, `eco_total_ram_bytes()`, `eco_sql_str()`,
  `eco_sql_list()`, `eco_normalize_doi()`, `eco_oa_id()`, `eco_is_oa_id()`,
  `eco_id_key()`, `eco_id_block()`, `eco_real_path()`, `eco_check_name()`,
  `eco_copy_partitions()`, `eco_replace_file()`, `eco_request()`,
  `eco_requests()`, `eco_write_query_json()` (writes `writer: "<package> <version>"`),
  `eco_html_escape()`, `eco_parquet_files()` and `standard_link_columns()`.
* httr2 is suggested, not imported: only `eco_request()` needs it.
