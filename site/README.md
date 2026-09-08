# Website source and GitHub Pages

GitHub Pages currently appears to publish from the repository root: `index.html` is the homepage and `assessments/*.html` are linked pages. No local Actions workflow or `/docs` site exists. Confirm the Pages source in GitHub settings before changing it.

To avoid breaking existing URLs, the editable homepage remains at repository-root `index.Rmd` and generated pages remain in their existing locations during this migration. The original workspace contains legacy regional Rmd sources, but they embed absolute Windows paths and unresolved scientific logic; they have deliberately not been copied pending refactoring and review.

Preview from the repository root with:

```sh
Rscript -e 'rmarkdown::run("index.Rmd", shiny_args = list(launch.browser = TRUE))'
```

For a static rebuild, use `Rscript -e 'rmarkdown::render("index.Rmd")'` only after reviewing results, because it overwrites the published `index.html`.
