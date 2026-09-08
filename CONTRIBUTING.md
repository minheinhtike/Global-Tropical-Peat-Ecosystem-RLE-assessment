# Contributing

Use a short-lived branch and open a pull request against the repository's default branch. Keep structural, formatting, data, and scientific-method changes in separate commits whenever practical.

## Project conventions

- Use lowercase `snake_case` names and ISO dates (`YYYY-MM-DD`).
- Put reusable functions in `R/`, ordered analyses in `analysis/`, parameters in `config/`, and acquisition/validation utilities in `workflows/`.
- Document purpose, inputs, outputs, dependencies, CRS, resolution, assessment period, maintainer, substantive update date, and run command in each main analysis.
- Never commit credentials, local configuration, source data of unknown licence, restricted data, or large geospatial files.
- Add or update manifest records when an input changes. State units explicitly in names or metadata.
- Explain any category, threshold, reference state, collapse state, spatial-unit, projection, or temporal-window change with scientific evidence.

## Review expectations

Pull requests should describe validation performed and any change in numerical results. Category-changing changes require an independent assessment-method review. A formatting or file-movement pull request must not silently alter methods or results. Data contributions require documented provenance, licence, redistribution status, checksum where appropriate, and confirmation that no sensitive information is present.

Use the issue templates for bugs, data problems, and proposed methodological changes. Repository outputs are preliminary unless formal review status is explicitly documented.
