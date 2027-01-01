# Developer and compatibility documentation

The [earlier documentation at the reviewed source](https://github.com/shmercer/rubricLLM/tree/c91f65cc513130cd33594bc76baa31ae986c6337)
preserves exact instructions for historical configurations. See the earlier
[backend setup](https://github.com/shmercer/rubricLLM/blob/c91f65cc513130cd33594bc76baa31ae986c6337/vignettes/backend-setup.Rmd),
[provider Batch and retry recipes](https://github.com/shmercer/rubricLLM/blob/c91f65cc513130cd33594bc76baa31ae986c6337/vignettes/batch-workflows.Rmd),
[prepared prompts](https://github.com/shmercer/rubricLLM/blob/c91f65cc513130cd33594bc76baa31ae986c6337/vignettes/prompt-templates-and-previews.Rmd),
and [research exports](https://github.com/shmercer/rubricLLM/blob/c91f65cc513130cd33594bc76baa31ae986c6337/vignettes/results-and-reproducibility.Rmd)
for version-specific reopening. Compatibility pins and evidence remain in
[documentation and release records](documentation-release.md).

To verify the website, stage tracked sources in a disposable directory
without the root `AGENTS.md`, which pkgdown would otherwise render as a
standalone page. Build without installing or deploying from the staging
directory after installing the R and documentation dependencies. Output is
written to `_site` so the source documentation directory remains available.

```sh
site_source=$(mktemp -d)
git archive HEAD | tar --exclude=AGENTS.md -xf - -C "$site_source"
cd "$site_source"
Rscript --vanilla -e 'pkgdown::build_site(new_process = FALSE, install = FALSE)'
```
