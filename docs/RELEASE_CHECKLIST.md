# Private pre-publication checks

- [x] Use the three author-supplied December 26 scripts as authoritative; no scientific code modifications.
- [x] Link the Smithsonian data DOI in README and data README.
- [ ] Add the full preferred data citation from the record when available.
- [ ] Confirm authors, code license (the September archive had an MIT draft), and data licenses with coauthors.
- [x] Document the weather and raster citations from manuscript Table 1 and the forest-age metadata; include exact weather, raster, boundary and sampling lookup files in the private repository staging update.
- [ ] Verify individual source licenses and the boundary source/custodian, then confirm rights to redistribute the exact weather/spatial inputs. If a file is not cleared, exclude it from public Git history and provide exact versioned source/download or access instructions. Keep the repository private pending this review.
- [ ] Run preflight and stage 01 in R 4.5.2. Run stage 00 weekly comparison and resolve any differences rather than overwriting the benchmark.
- [ ] Confirm stable serialization and restoration of terra raster/vector objects across R sessions; the supplied stage 01 explicitly packs spatial objects using terra::wrap() and stage 03 unwraps them.
- [ ] Fit final BRTs and mixed models; compare folds, tree counts, learning rates and metrics with submitted manuscript. Verify rolling code version, not old September RDS.
- [ ] Confirm the supplied figure script produces all final plotted elements and tables, including aspect analyses, sampling map, and supplemental tables. Check final composite layout (Figure 1 was also assembled in PowerPoint).
- [ ] Resolve whether sampling-map effort counts should match earlier 1,662 values or the final 1,625 analytical weeks. Do not change the original lookup without comparing the actual submitted figure. Clear the lookup for redistribution, as stage 03 requires it.
- [ ] Confirm all reported analyses are represented in the three supplied scripts; the previous weather-only comparison is not in the supplied modeling script.
- [ ] Capture current sessionInfo() for all stages; use renv::init() and renv::snapshot() in the tested RStudio project; test renv::restore() in a separate clean copy.
- [ ] Check git status: code/docs plus the explicit weather, spatial and sampling lookup allowlist; no field observation RDS, weekly benchmark, private notes, RStudio history, fitted models or generated predictions. See .gitignore. It does not untrack files already committed.
- [ ] Publish private draft first. Make public only after final data-access, code-version, output and licensing checks. Tag the accepted manuscript release, arrange an archival software DOI if appropriate, cross-link the Smithsonian data record.
