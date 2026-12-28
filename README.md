# rp-monitoring-reports
This repository generates restoration efficacy monitoring reports for River Partners restoration projects. 

## Scripts 

- **`functions.R`** contains code that reads in shared data files, functions that generate plots present in both reports, and thresholds that are used for data context.
- **`make_maps.R`** creates restoration site maps and monitoring site maps. 
- **`sac-floodplain-report.qmd`** generates the floodplain report in Microsoft Word.
- **`sac-side-channel-report.qmd`** generates the side channel report in Microsoft Word. 

- **`styles-reference.docx`** creates style formatting for document generation.
- **`floodplain-references.bib`** lists citations for the floodplain report. These are linked in the yaml header of the .qmd file.
- **`sac-channel-references.bib`** lists citations for the side channel report. These are linked in the yaml header of the .qmd file.


## Generating Report

- To generate reports, click the "Render" button in the toolbar of the relevant `.qmd` file. Microsoft Word will open with the rendered file.