---
name: openalex-ecosystemcore
description: Configure the openalexPro ecosystem R packages with openalexEcosystemCore — settings (eco_set, eco_get, eco_list, eco_save/eco_load), API keys kept in the keyring (eco_key, keyring::key_set), and installing the ecosystem's agent skills (skill_list, skill_install). Use when the user asks how to set an API key or option for openalexPro, openalexImportZenodo, openalexImportOverton or another ecosystem package, why a key is "missing", where settings are saved, or how to install or update the ecosystem's skills for Claude, Codex or Gemini.
---

# openalexEcosystemCore: settings, keys and skills

openalexEcosystemCore is the base package every ecosystem package imports. Users meet
it for three things.

## Settings

Every package registers its settings here; they are not `options()`.

```r
library(openalexEcosystemCore)
eco_list("openalexPro")                       # name, value, source (set / env / default)
eco_set("openalexPro", ratelimit_check = TRUE) # saved at once, kept across sessions
eco_reset("openalexPro", "ratelimit_check")
eco_save("my_settings.json"); eco_load("my_settings.json")
```

A setting can also come from an environment variable `<PACKAGE>_<NAME>`
(e.g. `OPENALEXPRO_RATELIMIT_CHECK=true`); a value set with `eco_set()` wins.
`eco_config_file()` shows where settings are saved.

## API keys

Keys are never stored in settings. A key setting (`api_key`, and e.g. openalexPro's
`collection_api_key`) holds the **name of a keyring entry**:

```r
keyring::key_set("API_openalex")              # store the key once
eco_key("openalexPro")                        # read it (NULL if missing)
eco_set("openalexPro", api_key = "API_openalex_work")  # use another entry
```

Default entries: `API_openalex` (openalexPro), `API_openalex_collection`
(openalexPro collections), `API_zenodo`, `API_overton`, `API_zotero_local`
(openalexConvert), `API_embedding` (openalexVectorComp). Check with `eco_list()`.
On CI use `R_KEYRING_BACKEND=env` and an environment variable named like the entry.
Never print a key.

## Skills

```r
skill_list("all")                              # package and ecosystem skills, with status
skill_install(which = "packages", target = "claude")
skill_install(which = "ecosystem", target = "codex", overwrite = TRUE)  # refresh
skill_install("openalex-pro", which = "packages", target = "zip", output = ".")
```

`target`: `claude`, `codex`, `gemini`, `agents` (shared `.agents/skills`) or `zip`;
`scope = "project"` installs below a project folder instead of the home folder.
Ecosystem skills come from the root repository's `main`; `rev =` picks another ref.

## Related skills

- Writing or checking an ecosystem package: `openalex-ecosystem-standard`,
  `openalex-compliance-report`, `openalex-compliance-fix`.
