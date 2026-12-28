I analyzed the raw Ames data (2,930 houses, 82 columns) with DataExplorer 1.0.0 and built an HTML report with charts. As you didn't name a goal, I looked at what predicts `SalePrice`. An AI (me) wrote the summary and next steps from DataExplorer's findings.

**What matters most**
1. **Price is quite predictable.** A plain linear regression reaches R² = 0.863 on held-out houses. Its error (RMSE) is about 31,200, against 84,300 for always guessing the mean. That is from a single train/test split.
2. **Quality, location and size have the strongest links to price.** The top columns are `Overall Qual` (correlation 0.799), `Neighborhood` (correlation ratio 0.755), exterior and basement quality (both 0.71) and living area (0.707).
3. **Many "missing" values probably mean the house lacks that feature.** Houses with no garage type sell for 105,000 on average, against 185,000 for the rest. `Pool QC` is 99.6% missing, and the same share of houses have a pool area of 0.
4. **A few records need checking.** One garage has a build year of 2207, and the living area chart shows three very large houses that sold cheaply.
5. **Don't rank the individual floor-area columns.** They add up exactly to total living area, so the way the model splits importance between them is arbitrary.

**What to do next:** fix the 2207 date, recode those missing values as "None", then model the log of price. The score to beat is an RMSE of 31,150. Before using `Sale Type` and `Sale Condition`, check that you'd know them at prediction time.

**Limits**
- DataExplorer skipped the principal component analysis because no row is complete.
- I haven't viewed the finished page in a browser.
- The charts are separate PNG files, so keep them in the same folder as the report.
- `build_report.py` is an unused leftover you can delete.

The cleaned version of this data, `AmesHousing::make_ames()`, may be a quicker starting point for modelling.

The report is at `[…]/report.html`. That's a temporary folder, so copy the whole folder somewhere permanent if you want to keep it.
