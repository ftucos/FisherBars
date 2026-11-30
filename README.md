# FisherBars

**Compare proportions between groups with Fisher's exact test, and get a publication-ready stacked bar plot.**

FisherBars is a small R Shiny app. Paste a table of counts with one group per row and two outcomes in columns, such as positive and negative nuclei for a staining. You get a 100% stacked bar plot with the statistical comparisons already on it.

<p align="center">
  <img src="images/example_plot.png" alt="Stacked bar plot of positive and negative nuclei in three groups, with significance bars" width="480">
</p>

## Why I made it

I made FisherBars to supplement a feature that GraphPad Prism doesn't support: as far as I know, it has no built-in way to **compare every pair of groups with Fisher's exact test, adjust the p-values and add the results to the plot** in one go.

Prism can analyse these tables, and [since version 10.1.0](https://www.graphpad.com/guides/prism/latest/statistics/stat_howto_contingency_tables.htm) it can also run Fisher's exact test on tables larger than 2 × 2. What I needed was to know *which* groups differ. You can do this in Prism, but only with some uncomfortable workarounds, for example:

1. Make a separate 2 × 2 table for each pair of groups and run Fisher's exact test on each one.
2. Copy the p-values into another table and adjust them with [a separate analysis](https://www.graphpad.com/guides/prism/latest/statistics/stat_how_to_analyzing_a_stack_of_p_.htm).
3. Add the adjusted results to the plot by hand.

Five groups already mean 10 tables, and you have to repeat the steps whenever the data change. FisherBars does it all from one table and updates the results as you edit it.

## Features

- **Easy input:** type your data or paste it from Excel or Prism. If you include the header row, it sets the names of the two conditions. Invalid entries are reported by row.
- **Statistics:** one two-sided Fisher's exact test for two groups, or every pairwise test for three or more. Choose Holm (default), Benjamini-Hochberg (BH) or no p-value adjustment.
- **Plot:** bars filled to 100%, with the number of nuclei below each group name. Show asterisks, adjusted p-values or no labels, and hide non-significant comparisons if you want.
- **Exact sizes:** set the height of the plot area and the width of each column in cm. Significance bars are drawn above the plot area, so they don't squash it.
- **Customisation:** change the colours, font, text sizes, line thickness, bar width, axis titles, label angle and legend.
- **Export:** save the plot as PNG (300, 600 or 1200 dpi) or PDF, and the raw data, percentages and statistics as an Excel file.

![The FisherBars app with example data](images/app_screenshot.png)

## Installation

You need [R](https://cran.r-project.org/). The package versions were recorded with R 4.5.1. [RStudio](https://posit.co/download/rstudio-desktop/) is optional. On macOS, PDF export also needs [XQuartz](https://www.xquartz.org/).

1. Download this repository (**Code → Download ZIP**, then unzip it) or clone it.
2. Open the `.Rproj` file in RStudio, or start R in the project folder.
3. Install the packages. You only need to do this once:

   ```r
   renv::restore()
   ```

4. Start the app:

   ```r
   shiny::runApp()
   ```

The project uses [renv](https://rstudio.github.io/renv/) to install the recorded package versions in a separate library, so your other R projects aren't affected.

## How to use it

1. **Enter the data.** Use raw counts, not percentages:

   | Group   | Positive | Negative |
   |---------|---------:|---------:|
   | Control |       24 |       96 |
   | Drug A  |       51 |       69 |
   | Drug B  |       78 |       47 |

   Paste your data starting from the first cell of the **Group** column. Click **Clear table** before pasting a new dataset, so that no old rows are left in the analysis. To try the app with the data above, click **Load example**.
2. **Choose the p-value adjustment.** It is used when there are three or more groups.
3. **Adjust the plot** in the **Plot appearance** panel.
4. **Download** the plot and the Excel file.

The app was designed for nuclei, but the test works for any independent observations with two possible outcomes. You can change the y axis title, but some labels in the app and the Excel file will still say "nuclei".

### Default plot settings

| Setting | Default |
|---|---|
| Plot area height | 3 cm |
| Column width, for each group | 1.5 cm |
| Lines | 0.75 pt |
| Axis labels | 8 pt |
| Axis titles | 10 pt |
| Significance labels | 8 pt |

## About the statistics

- **Tests:** p-values, odds ratios and 95% confidence intervals come from `fisher.test()` in R. P-values are adjusted with `p.adjust()` across **all** pairwise comparisons. Hiding non-significant comparisons only changes the plot.
- **Asterisks:** these are based on the adjusted p-value. With two groups, or with no adjustment, this is the same as the original p-value.

  | Label | P-value |
  |:---:|---|
  | ns | > 0.05 |
  | \* | ≤ 0.05 |
  | \*\* | ≤ 0.01 |
  | \*\*\* | ≤ 0.001 |
  | \*\*\*\* | ≤ 0.0001 |

- **Odds ratios:** these compare the odds of the first condition in group 1 with those in group 2. Their confidence intervals are not adjusted for multiple comparisons. R calculates the two-sided p-value and the interval differently, so they can occasionally disagree near p = 0.05.

> [!IMPORTANT]
> Fisher's exact test treats every observation as independent. Nuclei from the same animal, well or image usually aren't, and pooling them can make p-values too small. If you have biological replicates, consider an analysis that accounts for them, such as comparing the percentages of each replicate or using a mixed-effects model.

## Project structure

| File | Contents |
|---|---|
| `global.R` | Packages and default colours |
| `ui.R`, `server.R` | Shiny app |
| `R/data_input.R` | Reading and checking the input table |
| `R/fisher_stats.R` | Percentages, statistics and Excel export |
| `R/fisher_plot.R` | Plot, figure size, and PNG and PDF export |
| `R/adjust_signif_position.R` | Position of the significance bars |
| `renv.lock` | Package versions |

## Built with

[Shiny](https://shiny.posit.co/), [bslib](https://rstudio.github.io/bslib/), [rhandsontable](https://jrowen.github.io/rhandsontable/), [colourpicker](https://github.com/daattali/colourpicker), [dplyr](https://dplyr.tidyverse.org/), [ggplot2](https://ggplot2.tidyverse.org/), [ggh4x](https://teunbrand.github.io/ggh4x/), [ragg](https://ragg.r-lib.org/) and [openxlsx](https://ycphs.github.io/openxlsx/).

---

FisherBars is an independent project, not affiliated with or endorsed by GraphPad. GraphPad and Prism are trademarks of their respective owners.
