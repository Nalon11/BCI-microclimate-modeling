# Apply this update to the existing repository

Use the existing repository, not a second GitHub repository.

1. Verify the repository is private for now. Resolve third-party redistribution
   rights recorded in data/SOURCES.md before switching it to public.
2. Clone the existing repository using GitHub Desktop if you do not already
   have a local working copy. If you have a copy, fetch/pull first.
3. Extract the update ZIP outside the repository. Copy the **contents** of its
   BCI-microclimate-modeling directory into the existing local repository root
   (the directory holding README.md and the .git folder). Merge folders and
   replace identically named files. Do not replace/delete the .git folder.
   Do not commit the ZIP itself. This update has the latest author-supplied
   scripts, including the intended modeling scope, and the allowlisted inputs.
4. Existing local copies of the Smithsonian observations and weekly benchmark
   may stay in place; they are deliberately ignored. If those files were
   previously committed, .gitignore alone will not remove them from Git;
   untrack them explicitly if they should not be duplicated online. Check history
   if a restricted input was already committed to a public repository.
5. In GitHub Desktop, review Changes. The new weather input, all 17 predictor
   GeoTIFFs, boundary components, forest-age lookup and sampling scheme lookup
   should be tracked. Raw logger files, benchmark files, generated outputs and
   fitted model caches should not appear as new files.
6. Commit (e.g. 'Add analysis-ready inputs and source citations; update final
   scripts') and push only to a private repository pending clearance.
7. Open the RStudio project and run the preflight, data preparation and weekly
   benchmark validation before fitting models. See README.md.
