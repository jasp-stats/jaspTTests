# jaspTTests Changelog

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

# jaspTTests (development version)

## Fixed
* Bayesian independent samples Mann-Whitney U test: `.rankSumGibbsSampler()` no longer overwrites `oldDeltaProp` inside the per-observation loop, which previously shrank latent group separation toward 0 and attenuated Bayes factors toward H0.
* Paired and one-sample Wilcoxon signed-rank tests (classical and Bayesian): compute `W`, `p`, the Hodges-Lehmann location estimate, and its confidence interval consistently on non-zero differences across all sample sizes and R versions so R >= 4.6 Pratt zero-handling (`n < 50`) no longer produces `|r_rb| > 1`, `NaN` effect-size CIs, inconsistent `z`-statistics, or version-dependent location estimates. Note that for data with zero differences, `p`-values now come from the exact test on the non-zero differences rather than the normal approximation used in JASP 0.99.
* Independent-samples t-test no longer returns NaN for the test statistic when the effect size type is Hedges' g but "Effect size" is unchecked.
* Independent samples t-test: the confidence interval and standard error of Glass' delta no longer assume equal group variances; they now use the variance of both groups (Algina, Keselman & Penfield, 2006; Bonett, 2008) ([Issue #4762](https://github.com/jasp-stats/jasp-issues/issues/4762)).
* Independent samples t-test: the standard error of Cohen's d and Hedges' g now uses the size of both groups, as in Borenstein et al. (2009, eq. 4.20 and 4.24); before, its d^2 term used only the size of group 1, so it depended on the order of the groups ([Issue #4763](https://github.com/jasp-stats/jasp-issues/issues/4763)).

## Changed
* Normality assumption in the help and info text now refers to the residuals being normally distributed (matching the residual-based Q-Q plots and Shapiro-Wilk test) instead of the dependent variable, across one-sample, independent-samples, and paired-samples t-tests (frequentist and Bayesian).
* Normality tests do not crash for sample sizes larger than 5000, but instead return an info message in a footnote.

## Fixed
* The one-sample t-test no longer stops with "object 'rowResults' not found" when a variable contains infinite values; the table shows the footnote about it instead.
* Independent samples t-test: rows with a score but no group no longer count towards the Mann-Whitney ranks in the descriptives table, and no longer make the Bayesian robustness and sequential analysis plots fail ([Issue #4719](https://github.com/jasp-stats/jasp-issues/issues/4719)).
* Bayesian t-tests: with BF01 chosen, the Bayes factor robustness check now shows the maximum BF01 and its prior width; before, it showed the minimum ([Issue #4511](https://github.com/jasp-stats/jasp-issues/issues/4511)).
* Paired samples t-test (classical and Bayesian): the descriptives plots and bar plots now use only the complete pairs, as the raincloud plots already did, so all plots of a pair show the same cases and the within-subject error bars no longer count cases with a missing value ([Issue #4723](https://github.com/jasp-stats/jasp-issues/issues/4723)).
* Paired samples t-test (classical and Bayesian): a pair where one measure is constant now gets its tests and Bayes factor, because only the difference between the measures needs variance ([INTERNAL-jasp#2871](https://github.com/jasp-stats/INTERNAL-jasp/issues/2871)).

---

# jaspModuleTemplate 0.2.0
## Added
* Added NEWS.md
* Added workflow to remind users to update their `NEWS.md`.
* Added workflow to auto-bump version when user does not do so.

---

# jaspModuleTemplate 0.1.0

## Added
* Initial examples to showcase JASP module development

## Changed
* Use best practices for checking input ([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)).
* The main results table now defaults to displaying 95% Confidence Intervals for effect sizes.

## Fixed
* Remove deprecated dependencies from qml files ([Issue #14](https://github.com/jasp-stats/jaspModuleTemplate/issues/14)).
