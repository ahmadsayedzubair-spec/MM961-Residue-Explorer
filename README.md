# Residue Explorer

A local R Shiny dashboard for ThinTin Toy Traders. The initial view is labelled Example data and uses a short synthetic series. Upload a lab CSV to replace it.

## Run

Extract the project. Open app.R in RStudio and click Run App. Alternatively, in the directory containing app.R, run the following in the R console. Only install the packages once.

```r
install.packages(c("shiny", "ggplot2", "shinycssloaders", "nortest", "scales"))
shiny::runApp(".")
```

Tested locally with R 4.6.0, shiny 1.15.0, ggplot2 4.0.3, shinycssloaders 1.1.0, nortest 1.0-4 and scales 1.4.0. Use recent packages that support updateActionButton(disabled = ...), geom_density(bounds = ...) and spinner captions. The app does not install packages at runtime.

## Read a report

1. Upload a comma-separated UTF-8 CSV. Use one header row, dates in YYYY-MM-DD in the first column, and unique product headings in the remaining columns. A blank is a non-production day. A zero is a measured result. Readings must be non-negative whole numbers in micrograms per part. Use one physical line per record.
2. Choose a product and both dates. Both endpoints count. Dates can span unmeasured days. A new file repopulates the product list and sets its full date range. Rule settings carry over until changed or reset.
3. The default rules flag a result strictly above 140 or every member of a run of at least three readings strictly above 70. A measurement of 140 may still belong to a run. Non-production gaps are skipped. A measured zero breaks a run. Measurements are ordered by date, then original CSV row for ties.
4. The default checks runs inside the report period. Tick Include runs crossing the date range to check the whole product history before filtering. This can flag part of a run that started in the previous month.
5. Click a point or use Inspect a result. Row 1 is the CSV header. The table shows the exact date, row, reading, flag and decision. Flags are listed first in the selector. If points overlap, use the selector. Open Review results as a table and clear Investigate only to see every measured row.
6. Keep is the default. Use Exclude result or Restore result on individual flagged readings. The source file and original flags stay intact. Crosses mark exclusions on the trend, and Investigate is the original flagged count. Excluded rows do not contribute to the zero count, positive sample, density or test. Changing the file, product, dates, run scope or numerical rules clears the exclusions. Selecting a point does not clear them.
7. Density requires at least two distinct retained positive results here. The Anderson-Darling test uses at least eight retained positive results with nonzero variation. A missing statistic is explained. A p-value concerns normality, not product safety.
8. Trend PNG and Density PNG download white-background images at 2400 by 1440 pixels. The second button appears only when a curve is available. No bookmarks are created. Reloading starts a fresh review.

## Accessibility and design

The header uses Nursery Teal #2F7F7B with white text (4.73:1). The large title on Cream #FFF8EE gives 4.48:1, above the large-text minimum of 3:1 but below 4.5:1 for ordinary text. Smaller labels sit on white or pale Blush #FFF9FB (4.55:1 with teal). Original Blush #E8A0B4 provides accents. Sunshine #F2B705 remains decorative because white on it gives only 1.82:1 and teal gives 2.60:1. Buttons use darkened Sunshine #8D6500 with white (5.26:1), deepening to #725000 on hover. Nunito falls back to Segoe UI, Arial and sans-serif.

Green circles and red triangles, different threshold line styles, text labels, plot alternatives, a keyboard selector and data tables support non-colour access. Local checks do not certify WCAG conformance. Test with actual assistive technology before organisational deployment.

## Repository and interview

Keep app.R, functions.R, analysis.R and plots.R at the repository root, with www/styles.css in its folder. The supplied functions.R is unchanged. The separate equipment files are uploaded at runtime and do not have to be published. All files use relative paths. Do not add confidential datasets or credentials.

For a public GitHub repository, replace all three placeholders with real values in a fresh R session.

```r
shiny::runGitHub(repo = "REPOSITORY", username = "ACCOUNT",
                 ref = "FULL_40_CHARACTER_COMMIT_HASH")
```

Use the full hash of the version actually submitted. Do not change a submitted repository or rewrite its history. An archive of these files is not a GitHub deployment.
