# jaspMachineLearning Changelog

> **HOW TO READ AND UPDATE THIS CHANGELOG:**
> 
> This document follows a modified [Keep a Changelog](https://keepachangelog.com/) format adapted for the R/JASP ecosystem. Releases are listed in reverse chronological order (newest first).
> As an example see [jaspModuleTemplate](https://github.com/jasp-stats/jaspModuleTemplate/blob/master/NEWS.md)
> * **Adding New Changes (For Contributors):** All new commits should be logged at the very top of the file under the `# jaspModuleTemplate (development version)` header. Place your bullet point under the appropriate category (`## Added`, `## Fixed`, etc.). 
> * **Issue References:** Please reference the relevant GitHub Issue (if any) at the end of your line (e.g., `([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)`). 
> * **Format Categories:** >   * **Added:** New template features, QML examples, or build tools.
>   * **Changed:** Updates to default configurations, boilerplate code, or dependencies. 
>   * **Fixed:** Bug fixes in the build pipeline, R wrappers, or QML layouts.
>   * **Deprecated / Removed:** Outdated template components or legacy code.


---

# jaspMachineLearning (development version)
## Changed
* K-medians clustering now uses Gmedian 1.2.8 or later. Its corrected distance calculation and new default step size can change cluster assignments and the number of clusters selected by BIC.

## Fixed
* Correct the Gaussian neural-network activation function to exp(-x^2), and document activation values at zero. This changes results for networks using the Gaussian activation.
* Translate previously hardcoded method and clustering selector labels without changing their internal values.
* Remove a stray closing HTML tag from the R-squared footnote.
* Translate data-split and neural-network legends and label the boosting training-error curve accurately; preserve internal grouping values.
* Boosting regression and classification: adding the predictions or the test set indicator to the data failed with "object '...' not found" because the model was fitted on the wrong columns of the data.
* Prediction: assigning predictors without loading a trained model crashed the analysis ("invalid subscript type 'list'"). The tables stay empty until a model is loaded.
* Classification: the Threat Score in the evaluation metrics table was computed as TP / (FP + FN + FP) instead of TP / (TP + FN + FP), which gave values above 1 (or infinity) and wrong averages.

---

# jaspMachineLearning 0.96.5
## Added
* Export soft membership and t-SNE coordinates

## Changed
* `Export Results` moved into a separate section to better organize the GUI
