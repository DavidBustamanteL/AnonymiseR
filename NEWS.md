# AnonymiseR 0.0.0.9000 (Development Version)

## Package Infrastructure

* Established the initial R package architecture.
* Created the GitHub development repository.
* Added package metadata and dependency specifications.
* Added MIT licensing information.
* Added R package citation infrastructure.
* Added GitHub citation metadata.
* Established the initial testing infrastructure.
* Established the development documentation structure.
* Established an IDE-independent development environment.

## Planned Statistical Framework

* Selective variable anonymisation.
* Fully and partially synthetic data generation.
* Automatic variable-type detection.
* Continuous and discrete distribution modelling.
* Bayesian categorical generation.
* Dirichlet-multinomial generation.
* Conditional and multivariate synthetic generation.
* Missing-data modelling.
* Logical constraint enforcement.
* Grouped, hierarchical and longitudinal data support.

## Planned Privacy Framework

* Direct identifier detection.
* Quasi-identifier assessment.
* Uniqueness and similarity assessment.
* Disclosure-risk diagnostics.
* Structured privacy warnings.
* Differential privacy mechanisms.
* Privacy budget accounting.
* Controlled external data export.

## Development

* Initial development version of AnonymiseR.
* Statistical generation engines are not yet implemented.
* Privacy mechanisms are not yet implemented or validated.


## Stage 1 — Error and Condition Handling

* Implemented centralised condition handling infrastructure.
* Implemented standardised condition codes and message formatting.
* Introduced custom S3 error, warning and message classes.
* Added machine-readable condition metadata.
* Ensured compatibility with standard R condition handling.
* Added comprehensive automated tests.
* Successfully passed all 41 test assertions without failures,
  warnings or skipped tests.
* Introduced the package startup message.


## Stage 2 — Input Validation

* Implemented comprehensive dataset validation.
* Added column-name and column-structure validation.
* Added support for standard data frames and compatible subclasses.
* Implemented synthetic sample-size validation.
* Implemented random-seed validation.
* Added exact argument-choice validation.
* Added logical and numerical argument validation.
* Implemented probability and numerical boundary validation.
* Added combined input validation.
* Established structural condition codes ANON-S301 to ANON-S316.
* Added support for missing, constant and entirely missing variables.
* Ensured input validation does not modify the original dataset.
* Ensured input validation does not alter the random-number generator state.
* Ensured validated metadata does not retain original data records.
* Added 144 passing test assertions.
* Cumulative test results: 185 PASS, 0 FAIL, 0 WARN, 0 SKIP.


## Stage 3 — Selective Variable Handling

* Implemented selective variable anonymisation.
* Implemented explicit variable preservation, exclusion and transformation.
* Established default variable-handling rules.
* Added distinction between explicit and implicit variable selections.
* Implemented variable-selection validation and normalisation.
* Implemented pairwise selection conflict detection.
* Added variable-specific statistical method specifications.
* Added variable-specific transformation specifications.
* Added support for method-specific and transformation-specific arguments.
* Implemented unified variable-selection tables.
* Implemented comprehensive selection summaries.
* Preserved original variable names and column ordering.
* Introduced preliminary privacy warnings for implicitly preserved variables.
* Introduced preliminary privacy warnings when no variables are anonymised.
* Ensured warning suppression does not remove internal diagnostics.
* Established structural condition codes ANON-S317 to ANON-S326.
* Established privacy warning codes ANON-P103 and ANON-P104.
* Ensured selection resolution does not modify original data.
* Ensured selection resolution does not alter the random-number generator state.
* Introduced no additional runtime dependencies.
* Added 144 passing test assertions.
* Cumulative test results: 329 PASS, 0 FAIL, 0 WARN, 0 SKIP.


## Stage 4 — Automatic Variable-Type Detection

* Implemented automatic statistical variable-type detection.
* Established 12 supported statistical variable types.
* Introduced an internal unknown-type classification.
* Implemented continuous, discrete and count variable detection.
* Implemented binary, nominal and ordinal variable detection.
* Implemented proportion variable detection.
* Implemented date, datetime and duration detection.
* Implemented free-text and potential identifier detection.
* Implemented variable-name normalisation.
* Added numerical and structural variable characteristics.
* Added missingness and cardinality diagnostics.
* Added constant and entirely missing variable detection.
* Added infinite-value detection.
* Added integer-valued and non-negative variable diagnostics.
* Added bounded numerical variable detection.
* Added preliminary zero-inflation candidate detection.
* Implemented sequential identifier detection.
* Implemented identifier-name heuristics.
* Separated statistical classification from potential identifier assessment.
* Introduced manual statistical type overrides.
* Implemented statistical type compatibility validation.
* Added classification ambiguity and alternative-type diagnostics.
* Added automatic and manual classification source tracking.
* Implemented dataset-level classification tables and summaries.
* Preserved original variable names, classes and ordering.
* Established condition codes ANON-T801 and ANON-T802.
* Ensured type detection does not modify original data.
* Ensured type detection does not alter the random-number generator state.
* Ensured classification results do not retain original data records.
* Introduced no additional runtime dependencies.
* Added 167 passing test assertions.
* Cumulative test results: 496 PASS, 0 FAIL, 0 WARN, 0 SKIP.


## Stage 5 — Structured Privacy Warning System

* Implemented a centralised privacy warning infrastructure.
* Established five warning severity levels: INFO, LOW, MEDIUM, HIGH and CRITICAL.
* Implemented severity ranking and validation.
* Established a central privacy warning registry.
* Registered privacy warning codes ANON-P101 to ANON-P112.
* Established general condition codes ANON-G004 to ANON-G012.
* Introduced the anonymiser_privacy_warning S3 class.
* Introduced the anonymiser_privacy_assessment S3 class.
* Implemented structured warning construction and validation.
* Added machine-readable warning metadata.
* Implemented warning recommendations and affected-variable tracking.
* Implemented warning collection and consolidation.
* Implemented severity-dependent warning and message emission.
* Implemented warning filtering by severity, category, variable and blocking status.
* Implemented warning sorting and exact-duplicate removal.
* Implemented maximum-severity detection.
* Implemented blocking-warning detection.
* Implemented comprehensive warning summaries and tables.
* Established five preliminary export-status classifications.
* Implemented preliminary direct identifier assessment.
* Implemented preserved potential identifier diagnostics.
* Implemented preserved free-text diagnostics.
* Implemented high-cardinality categorical variable diagnostics.
* Implemented ambiguous and unknown statistical type diagnostics.
* Implemented constant-variable disclosure diagnostics.
* Implemented preserved unique-value diagnostics.
* Implemented unverified transformation diagnostics.
* Integrated existing selection warnings into the central warning infrastructure.
* Maintained compatibility with all existing selection tests.
* Ensured warning suppression does not remove stored diagnostics.
* Ensured critical warnings are automatically classified as blocking.
* Ensured incomplete privacy assessments cannot receive a completed-assessment status.
* Ensured preliminary privacy assessment does not modify original data.
* Ensured preliminary privacy assessment does not alter the random-number generator state.
* Ensured preliminary assessment does not retain original data records.
* Introduced no additional runtime dependencies.
* Corrected assignment syntax within testthat expectations.
* Added 193 passing test assertions.
* Cumulative test results: 689 PASS, 0 FAIL, 0 WARN, 0 SKIP.


## Stage 6 — Main Public Function and S3 Object

* Introduced the public anonymise() function.
* Established the initial public API with 17 arguments.
* Introduced the anonymiser S3 result class.
* Established a unified result structure with ten components.
* Integrated input validation into the public processing pipeline.
* Integrated selective variable handling.
* Integrated automatic statistical type detection.
* Integrated manual statistical type overrides.
* Integrated preliminary privacy assessment.
* Integrated centralised structured privacy warnings.
* Implemented public argument validation.
* Established supported generation strategy specifications.
* Established supported dataset structure specifications.
* Established supported missing-value strategy specifications.
* Established supported privacy framework specifications.
* Implemented preliminary differential privacy argument validation.
* Implemented structural constraint specification validation.
* Implemented feature availability validation.
* Established explicit errors for unavailable functionality.
* Implemented anonymisation specification construction.
* Implemented generation status metadata.
* Implemented statistical utility status metadata.
* Implemented processing and dataset dimension metadata.
* Implemented S3 result construction and validation.
* Implemented planned-result integrity validation.
* Added fully synthetic and partial synthetic request indicators.
* Added package version metadata to returned objects.
* Implemented consolidated diagnostic emission.
* Prevented duplicate warning emission across processing stages.
* Preserved structured diagnostics when warning emission is suppressed.
* Prevented original records from being returned as synthetic records.
* Prevented planned results from being classified as export eligible.
* Ensured preliminary privacy assessments remain explicitly incomplete.
* Ensured statistical utility assessments remain explicitly incomplete.
* Ensured the public planning function does not modify original data.
* Ensured the public planning function does not alter the random-number generator state.
* Established condition codes ANON-G013 to ANON-G015.
* Established constraint condition code ANON-C501.
* Established differential privacy condition codes ANON-D701 and ANON-D702.
* Added public function documentation using roxygen2.
* Added anonymise() to the package namespace.
* Introduced no additional runtime dependencies.
* Strengthened warning duplication and integration tests.
* Added 190 passing test assertions.
* Cumulative test results: 879 PASS, 0 FAIL, 0 WARN, 0 SKIP.


## Stage 7 — Print and Summary Methods

* Implemented print.anonymiser().
* Implemented summary.anonymiser().
* Implemented print.summary.anonymiser().
* Implemented print.anonymiser_privacy_warning().
* Implemented print.anonymiser_privacy_assessment().
* Introduced the summary.anonymiser S3 class.
* Established a structured summary object with nine components.
* Implemented reusable console formatting utilities.
* Implemented dataset dimension formatting.
* Implemented logical, numerical and status formatting.
* Implemented concise anonymisation result output.
* Implemented detailed variable selection summaries.
* Implemented statistical type distribution summaries.
* Implemented statistical classification tables.
* Implemented generation configuration summaries.
* Implemented statistical generation status reporting.
* Implemented statistical utility status reporting.
* Implemented preliminary privacy assessment reporting.
* Implemented individual structured privacy warning output.
* Implemented privacy severity counts and diagnostic summaries.
* Implemented prominent export restriction reporting.
* Added compact and detailed summary display options.
* Added configurable privacy diagnostic display limits.
* Established a default display limit of 20 privacy warnings.
* Preserved complete diagnostic tables regardless of display limits.
* Prevented automatic printing of original data records.
* Excluded arbitrary method arguments from summary objects.
* Excluded random seed values from summary objects.
* Added explicit notices concerning incomplete privacy assessments.
* Added explicit notices concerning unavailable synthetic generation.
* Implemented summary object validation.
* Established general condition code ANON-G016.
* Ensured print methods return their original objects invisibly.
* Ensured printing and summarisation do not modify result objects.
* Ensured printing and summarisation do not alter the random-number generator state.
* Registered all five S3 methods in the package namespace.
* Generated documentation for all five S3 methods using roxygen2.
* Introduced no additional runtime dependencies.
* Added 64 passing print-method test assertions.
* Added 101 passing summary-method test assertions.
* Cumulative test results: 1044 PASS, 0 FAIL, 0 WARN, 0 SKIP.


## Stage 8 — Statistical Profiling

* Implemented a centralised statistical profiling engine.
* Established configurable statistical profiling parameters.
* Implemented quantile probability validation and normalisation.
* Established nine default empirical quantile probabilities.
* Established R type-seven quantile estimation.
* Implemented finite numerical observation extraction.
* Implemented separate NA, NaN and infinite-value diagnostics.
* Implemented numerical central tendency profiling.
* Implemented numerical dispersion profiling.
* Implemented bias-adjusted Fisher-Pearson sample skewness.
* Implemented bias-adjusted excess kurtosis.
* Implemented coefficient of variation estimation.
* Implemented variance-to-mean dispersion ratios.
* Implemented numerical support and boundary diagnostics.
* Implemented distinct-value and tie-rate diagnostics.
* Implemented constant and degenerate distribution handling.
* Implemented probability-vector validation.
* Implemented Shannon entropy.
* Implemented normalised Shannon entropy.
* Implemented the Herfindahl-Hirschman concentration index.
* Implemented effective category count estimation.
* Implemented categorical frequency and probability tables.
* Preserved declared factor levels and category ordering.
* Implemented unused category diagnostics.
* Implemented configurable rare-category diagnostics.
* Established default rare-category thresholds.
* Implemented continuous variable profiling.
* Implemented discrete variable profiling.
* Implemented configurable discrete frequency-table limits.
* Implemented count variable profiling.
* Implemented empirical and Poisson-reference zero probabilities.
* Implemented binary outcome profiling.
* Established binary outcome mapping conventions.
* Implemented nominal variable profiling.
* Implemented ordinal variable profiling and cumulative probabilities.
* Implemented proportion variable profiling.
* Implemented zero, one and interior proportion mass decomposition.
* Implemented date variable profiling.
* Implemented datetime variable profiling and timezone metadata.
* Implemented duration variable profiling and measurement-unit tracking.
* Implemented structural free-text profiling.
* Implemented identifier uniqueness and repetition profiling.
* Implemented unknown variable profiling.
* Implemented automatic statistical profile dispatch.
* Integrated manual statistical type overrides.
* Integrated existing statistical classification objects.
* Implemented protected profiling for potential identifiers.
* Prevented retention of raw identifier and free-text values in their respective profiles.
* Introduced the anonymiser_variable_profile S3 class.
* Introduced the anonymiser_profile S3 class.
* Implemented dataset-level statistical profiling.
* Implemented dataset-level profiling tables and summaries.
* Preserved original variable names and ordering.
* Established local-only statistical profiling metadata.
* Explicitly distinguished empirical profiling from differential privacy.
* Prevented automatic inclusion of detailed empirical profiles in public result objects.
* Integrated statistical profiling availability into public generation metadata.
* Established statistical condition codes ANON-M401 to ANON-M407.
* Ensured statistical profiling does not modify original data.
* Ensured statistical profiling does not alter the random-number generator state.
* Introduced no additional runtime dependencies.
* Added statistical profiling demonstrations to development script Section 6.
* Added 252 passing statistical profiling test assertions.
* Added seven passing public-interface integration assertions.
* Added 259 passing test assertions in total.
* Cumulative test results: 1303 PASS, 0 FAIL, 0 WARN, 0 SKIP.


## Stage 9 — Distributional Diagnostics and Distribution Registry

* Implemented a centralised statistical distribution registry.
* Registered 38 statistical distributions and specialised generation mechanisms.
* Established 14 distribution families.
* Established 16 distribution support categories.
* Established eight generation mechanism categories.
* Established four distribution compatibility statuses.
* Implemented standardised distribution definition construction.
* Registered continuous distribution families.
* Registered positive continuous distribution families.
* Registered bounded continuous distribution families.
* Registered discrete distribution families.
* Registered count distribution families.
* Registered zero-inflated and hurdle count models.
* Registered Bernoulli and Beta-Bernoulli models.
* Registered categorical and Dirichlet-categorical models.
* Registered ordered categorical and latent-variable models.
* Registered boundary-inflated beta mixture models.
* Registered temporal distribution mechanisms.
* Registered constant and all-missing generation mechanisms.
* Registered synthetic identifier and text placeholder mechanisms.
* Implemented distribution name validation.
* Implemented distribution definition retrieval.
* Implemented distribution parameter and support retrieval.
* Implemented distribution filtering by statistical type and family.
* Implemented comprehensive distribution registry tables.
* Implemented distribution estimation and generation availability tracking.
* Implemented differential privacy availability tracking.
* Established configurable distribution diagnostic parameters.
* Implemented individual statistical profile validation.
* Implemented distribution diagnostic context construction.
* Implemented preliminary count dispersion classification.
* Implemented preliminary excess-zero diagnostics.
* Implemented numerical support compatibility screening.
* Implemented categorical and ordinal compatibility screening.
* Implemented proportion boundary compatibility screening.
* Implemented binary outcome mapping requirements.
* Implemented Bayesian prior specification requirements.
* Implemented generation bounds and binomial trial-count requirements.
* Implemented mixture component identifiability requirements.
* Implemented latent threshold identification requirements.
* Implemented temporal precision and support requirements.
* Implemented minimum observation screening.
* Implemented small-sample diagnostic notices.
* Implemented infinite-value handling requirements.
* Implemented degenerate distribution compatibility diagnostics.
* Implemented protected identifier compatibility screening.
* Implemented safe text placeholder compatibility screening.
* Implemented empirical support privacy review requirements.
* Implemented constant-value privacy review requirements.
* Implemented structured distribution compatibility results.
* Implemented distribution compatibility tables.
* Implemented candidate distribution extraction.
* Implemented configurable inclusion of conditional candidates.
* Introduced the anonymiser_distribution_diagnostics S3 class.
* Introduced the anonymiser_distribution_assessment S3 class.
* Implemented dataset-level distribution compatibility assessment.
* Implemented dataset-level candidate distribution summaries.
* Preserved original variable names and ordering.
* Established local-only distribution diagnostic metadata.
* Explicitly separated compatibility screening from distribution fitting.
* Explicitly separated compatibility screening from statistical model selection.
* Explicitly separated compatibility screening from synthetic generation.
* Integrated distribution diagnostic availability into public generation metadata.
* Established statistical condition codes ANON-M408 to ANON-M412.
* Ensured distribution diagnostics do not modify statistical profiles.
* Ensured distribution diagnostics do not alter the random-number generator state.
* Prevented retention of original identifier values in distribution diagnostics.
* Prevented automatic retention of complete statistical profiles in distribution assessments.
* Introduced no additional runtime dependencies.
* Extended development script Section 6 with distribution diagnostic demonstrations.
* Added 429 passing distribution diagnostic test assertions.
* Added nine passing public-interface integration assertions.
* Added 438 passing test assertions in total.
* Cumulative test results: 1741 PASS, 0 FAIL, 0 WARN, 0 SKIP.


## Stage 10 — Missingness Profiling and Dependence Diagnostics

* Implemented a centralised missingness profiling engine.
* Established configurable missingness profiling parameters.
* Implemented separate NA, NaN and infinite-value identification.
* Implemented configurable treatment of infinite observations.
* Implemented individual missingness indicator construction.
* Implemented dataset-level missingness indicator matrices.
* Implemented missingness matrix validation.
* Implemented variable-level missingness profiling.
* Implemented observation-level missingness profiling.
* Implemented dataset-level completeness diagnostics.
* Implemented missing-cell frequency distributions.
* Implemented complete-case and incomplete-case diagnostics.
* Implemented entirely missing observation detection.
* Implemented entirely missing variable detection.
* Implemented joint missingness pattern encoding.
* Implemented missingness pattern decoding.
* Implemented joint missingness pattern frequencies.
* Implemented joint missingness pattern probabilities.
* Implemented configurable rare-pattern diagnostics.
* Implemented singleton-pattern detection.
* Implemented configurable pattern retention limits.
* Preserved complete aggregate pattern statistics under retention limits.
* Implemented missingness pattern entropy and concentration statistics.
* Implemented pairwise joint missingness counts.
* Implemented pairwise joint missingness probabilities.
* Implemented pairwise joint observation probabilities.
* Implemented directional conditional missingness probabilities.
* Implemented missingness probabilities conditional on observation.
* Implemented phi correlations between missingness indicators.
* Implemented independence-reference probabilities.
* Implemented excess joint missingness diagnostics.
* Implemented pairwise missingness contingency tables.
* Implemented configurable missingness dependence diagnostics.
* Implemented positive and negative missingness dependence detection.
* Implemented empirical structural missingness diagnostics.
* Implemented identical missingness detection.
* Implemented directional missingness implication detection.
* Implemented mutually exclusive missingness detection.
* Implemented mutually exclusive observation detection.
* Excluded trivial structural relationships involving constant indicators.
* Implemented conditional missingness profiling.
* Implemented quantile-based numerical conditioning groups.
* Implemented categorical conditioning groups.
* Implemented configurable categorical cardinality restrictions.
* Implemented conditional missingness rate differences.
* Implemented conditional missingness rate ranges.
* Implemented rare conditioning-group diagnostics.
* Excluded protected identifiers from conditional grouping.
* Excluded free-text variables from conditional grouping.
* Implemented handling of undefined missingness correlations.
* Implemented handling of undefined conditional probabilities.
* Implemented complete and entirely missing dataset handling.
* Implemented single-variable and single-observation dataset handling.
* Introduced the anonymiser_missingness_profile S3 class.
* Introduced the anonymiser_conditional_missingness S3 class.
* Established aggregate-only missingness profile retention.
* Prevented retention of observation-level indicator matrices in final profiles.
* Prevented retention of original observation indices in final profiles.
* Explicitly separated descriptive missingness diagnostics from mechanism identification.
* Explicitly separated missingness profiling from missingness generation.
* Integrated missingness profiling availability into public generation metadata.
* Established statistical condition codes ANON-M413 to ANON-M416.
* Preserved original variable names and ordering.
* Ensured missingness profiling does not modify original data.
* Ensured missingness profiling does not alter the random-number generator state.
* Established local-only missingness diagnostic metadata.
* Introduced no additional runtime dependencies.
* Extended development script Section 6 with missingness profiling demonstrations.
* Added 301 passing missingness profiling test assertions.
* Added ten passing public-interface integration assertions.
* Added 311 passing test assertions in total.
* Cumulative test results: 2052 PASS, 0 FAIL, 0 WARN, 0 SKIP.


## Stage 11: Multivariate Dependence Profiling

* Implemented automatic association measure selection based on numerical, binary, nominal and ordinal variable types.
* Added Pearson, Spearman and Kendall correlation coefficients.
* Added Phi and point-biserial correlation coefficients.
* Implemented Cramer's V and bias-corrected Cramer's V.
* Implemented the correlation ratio (eta and eta-squared) for categorical-numerical associations.
* Added covariance and numerical correlation matrices.
* Implemented pairwise sample-size matrices and complete-case dependence profiling.
* Added matrix diagnostics for positive semidefiniteness, positive definiteness, rank, singularity, eigenvalues and condition numbers.
* Implemented computational safeguards for categorical associations and Kendall correlations.
* Added privacy-aware exclusion of identifiers and potential identifiers from dependence profiling.
* Integrated dependence profiling availability into the public anonymisation generation metadata.
* Extended automated testing for multivariate statistical associations, matrix diagnostics, missingness and privacy safeguards.
* Added 235 passing test assertions.
* Successfully completed the full test suite with 2,287 passing assertions, zero failures, zero warnings and zero skipped tests.


## Stage 12: Distribution Fitting and Model Estimation

* Implemented closed-form and numerical maximum likelihood estimation.
* Added distribution fitting for normal, log-normal, exponential,
  gamma, Weibull, logistic and beta distributions.
* Added Poisson, negative binomial, geometric, binomial and
  Bernoulli distribution fitting.
* Implemented discretised normal distribution fitting for
  integer-valued observations.
* Added deterministic modelling of constant variables.
* Implemented distribution-specific support validation.
* Added log-likelihood, AIC and BIC calculations.
* Implemented automatic model comparison and selection using AIC or BIC.
* Added empirical and fitted cumulative distribution diagnostics.
* Implemented numerical optimisation, convergence checks and
  parameter validation safeguards.
* Prevented comparison of incompatible continuous and discrete
  likelihoods.
* Added support for explicitly supplied binomial trial counts.
* Implemented explicit handling of insufficient observations,
  incompatible distribution support and unsuccessful model fitting.
* Added privacy-aware exclusion of potential identifiers from
  distribution fitting.
* Implemented dataset-level model fitting summaries and local-only
  fitted model objects.
* Ensured deterministic model estimation without modifying original
  observations or consuming random numbers.
* Integrated model fitting availability into the public
  anonymisation generation metadata.
* Extended automated testing for parameter estimation, model
  selection, distribution support, numerical robustness and
  privacy safeguards.
* Added 220 passing test assertions.
* Successfully completed the full test suite with 2,507 passing assertions.


## Stage 13: Univariate Synthetic Data Generation

* Implemented independent synthetic observation generation from
  fitted statistical distribution models.
* Added generation methods for normal, log-normal, exponential,
  gamma, Weibull, logistic and beta distributions.
* Added Poisson, negative binomial, geometric, binomial, Bernoulli
  and discretised normal synthetic generation.
* Implemented configurable synthetic sample sizes.
* Added reproducible random generation and explicit seed management.
* Implemented distribution parameter and generated observation
  validation.
* Added selective variable generation while retaining original
  column ordering.
* Maintained consistent variable selection behaviour, including
  consolidation of duplicate selections.
* Implemented restoration of supported numerical, integer, logical,
  factor, character, date, datetime and duration variable classes.
* Added safeguards against silent rounding and invalid integer
  storage conversion.
* Implemented explicit protection against unauthorised reproduction
  of constant values.
* Added generation failure diagnostics and configurable failure
  handling.
* Implemented dataset-level synthetic generation summaries.
* Prevented automatic copying or empirical resampling of original
  sensitive observations.
* Maintained privacy-aware exclusion of potential identifiers.
* Integrated univariate generation availability into the public
  anonymisation generation metadata.
* Extended automated testing for distribution generation,
  statistical moment recovery, reproducibility, variable selection,
  class restoration and privacy safeguards.
* Added 265 passing test assertions.
* Successfully completed the full test suite with 2,772 passing
  assertions, zero failures, zero warnings and zero skipped tests.


## Stage 14: Bayesian Categorical and Compositional Data Generation

* Implemented Dirichlet prior specification and Bayesian posterior
  updating for categorical probability distributions.
* Added Dirichlet expected values, variances, covariance matrices
  and random generation utilities.
* Implemented Beta-Bernoulli generation for binary variables.
* Added Bayesian Dirichlet-Categorical generation for nominal
  and ordinal variables.
* Implemented Dirichlet-Multinomial synthetic category count generation.
* Added configurable prior concentration and posterior probability
  generation using posterior draws or posterior means.
* Implemented rare-category suppression and protection against
  unauthorised constant-category reproduction.
* Preserved supported categorical variable classes and declared
  ordinal factor ordering.
* Implemented numerical maximum likelihood estimation of Dirichlet
  concentration parameters for compositional observations.
* Added joint synthetic generation of compositional share variables.
* Implemented configurable composition totals, including sum-to-one
  and sum-to-100 constraints.
* Added explicit composition group specification and validation.
* Prevented overlapping composition groups and partially selected
  composition variables.
* Implemented detection of invalid, incomplete, constant and
  boundary-valued compositions.
* Added a unified generation engine combining numerical, Bayesian
  categorical and joint compositional generation.
* Integrated categorical and compositional generation capabilities
  into the public anonymisation generation metadata.
* Completed the outstanding univariate generation integration tests
  from Stage 13.
* Extended automated testing for Bayesian posterior estimation,
  Dirichlet parameter recovery, compositional constraints,
  reproducibility, categorical ordering and privacy safeguards.
* Added 228 Stage 14 passing test assertions and 9 outstanding
  Stage 13 integration assertions.
* Successfully completed the full test suite with 3,009 passing
  assertions, zero failures, zero warnings and zero skipped tests.


## Stage 15A: Gaussian Copula and Multivariate Synthetic Data Generation

* Implemented rank-based Gaussian copula estimation using
  normally transformed pseudo-observations.
* Added average-rank handling for tied discrete and ordinal
  observations.
* Added pairwise-complete and complete-case latent correlation
  estimation.
* Implemented positive-definite correlation matrix regularisation
  through controlled shrinkage towards the identity matrix.
* Added regularisation diagnostics and explicit handling of
  undefined dependence estimates.
* Implemented joint multivariate Gaussian and copula probability
  generation.
* Added inverse marginal transformations for supported continuous
  and discrete statistical distributions.
* Implemented Bayesian binary and ordinal marginal transformations
  using categorical probability thresholds.
* Integrated numerical, binary and ordinal marginal models with
  the Gaussian copula generation engine.
* Maintained privacy-aware exclusion of potential identifiers and
  rare-category safeguards.
* Added selective multivariate generation and reproducible
  joint random sampling.
* Prevented retention of original latent observations in fitted
  copula generation results.
* Integrated multivariate generation availability into the public
  anonymisation generation metadata.
* Extended automated testing for copula estimation, matrix
  regularisation, marginal transformations, numerical dependence,
  binary and ordinal associations, and privacy safeguards.
* Added 176 passing test assertions.
* Successfully completed the full test suite with 3,185 passing
  assertions, zero failures, zero warnings and zero skipped tests.


## Stage 15B: Conditional Generation and Dependence Preservation Diagnostics

* Implemented conditional Bayesian generation of nominal variables
  using Dirichlet posterior distributions.
* Added numerical and categorical conditioning variable preparation.
* Implemented quantile-based stratification of numerical predictors.
* Added automatic predictor selection using bias-corrected Cramer's V
  and supported conditional-group coverage.
* Implemented minimum conditional group sizes and minimum positive
  contingency cell frequency safeguards.
* Added explicit global posterior fallback for unsupported, sparse
  and unavailable conditional groups.
* Implemented sequential nominal generation using previously
  generated synthetic variables as conditioning predictors.
* Integrated Gaussian copula, conditional nominal and compositional
  generation within a complete multivariate generation engine.
* Maintained privacy-aware exclusion of potential identifiers.
* Implemented automatic comparison of original and synthetic
  statistical associations.
* Added dependence preservation bias, MAE, RMSE and maximum
  absolute discrepancy diagnostics.
* Implemented measure-specific and primary-association utility
  summaries.
* Added optional dependence utility assessment.
* Extended multivariate generation metadata and public integration tests.
* Extended automated testing for conditional posterior estimation,
  predictor selection, sparse-group handling, joint generation,
  compositional constraints and dependence preservation diagnostics.
* Added 135 passing test assertions.
* Successfully completed the full test suite with 3,320 passing
  assertions, zero failures, zero warnings and zero skipped tests.


## Stage 16 — Constraints and Structural Consistency

* Implemented variable-specific minimum, maximum, integer and allowed-value constraints.
* Added cross-variable relational constraints for compatible numerical and temporal variables.
* Implemented accounting identities and compositional total constraints.
* Added conditional constraints and structural-zero enforcement.
* Implemented dataset-specific constraint specification validation.
* Added constraint diagnostics, violation rates and missing-value handling.
* Implemented explicitly authorised deterministic constraint repairs.
* Added simultaneous constraint assessment following deterministic repairs.
* Implemented constraint-based rejection sampling and iterative synthetic batch regeneration.
* Added generated batch schema consistency checks.
* Implemented configurable regeneration limits and partial-generation handling.
* Integrated constraint enforcement with multivariate synthetic data generation.
* Added dependence utility assessment following constraint enforcement.
* Extended generation metadata with structural consistency diagnostics.
* Preserved privacy safeguards and explicit limitations concerning anonymity guarantees.
* Added 110 passing test assertions.
* Full test suite: 3,430 passed, 0 failures, 0 warnings, 0 skipped.


## Stage 17A — Independent and Joint Synthetic Missingness Generation

* Implemented independent synthetic missingness generation based on Bernoulli distributions.
* Added marginal missingness probability estimation.
* Implemented multivariate missingness pattern encoding and decoding.
* Added joint missingness generation using estimated pattern probabilities.
* Implemented minimum-frequency filtering of rare missingness patterns.
* Added configurable limits on missingness pattern complexity.
* Implemented automatic fallback from joint to independent missingness generation.
* Added selective missingness generation for user-specified variables.
* Added support for disabling synthetic missingness generation.
* Implemented class-preserving and storage-preserving missingness application.
* Added diagnostics distinguishing existing and newly generated missing observations.
* Implemented original and synthetic missingness probability comparisons.
* Added reproducible generation through explicit random seeds.
* Preserved both original and input synthetic datasets.
* Extended public generation metadata with synthetic missingness generation capabilities.
* Added explicit statistical and privacy limitations concerning missingness mechanism identification and anonymity.
* Added 188 passing test assertions.
* Full test suite: 3,618 passed, 0 failures, 0 warnings, 0 skipped.


## Stage 17B — Conditional Missingness Generation and Structural Compatibility

* Implemented logistic regression-based conditional missingness generation.
* Added numerical and categorical missingness predictors.
* Implemented user-specified candidate predictor selection using BIC improvement.
* Added predictor eligibility checks and identifier exclusion.
* Implemented safeguards for sparse categorical cells, separation, rank deficiency and non-convergent models.
* Added independent fallback for unavailable conditional models.
* Implemented observation-level fallback for missing or unsupported synthetic predictor values.
* Added synchronized group-level missingness for compositional variables.
* Implemented group-level missingness probability estimation.
* Added validation of overlapping and partially selected missingness groups.
* Integrated post-generation structural constraint reassessment.
* Distinguished evaluated constraint violations from constraints that cannot be assessed because of missing values.
* Added pairwise missingness dependency assessment using phi correlation.
* Implemented original and synthetic joint missingness probability comparisons.
* Added missingness dependency utility summaries.
* Implemented a complete missingness generation engine integrating independent, joint and conditional methods.
* Preserved existing Stage 17A functionality and interfaces.
* Extended public generation metadata with conditional missingness, compositional compatibility and structural reassessment capabilities.
* Added 113 passing test assertions.
* Full test suite: 3,731 passed, 0 failures, 0 warnings, 0 skipped.


## Stage 18A — Univariate Statistical Utility Assessment

* Implemented a dedicated statistical utility assessment engine.
* Added numerical and categorical statistical utility variable classification.
* Implemented identifier exclusion from statistical utility calculations.
* Added numerical comparisons of means, medians, variances, standard deviations, minima, maxima and interquartile ranges.
* Implemented configurable original and synthetic quantile comparisons.
* Added signed, absolute and relative statistical differences.
* Implemented pooled-standard-deviation standardised mean differences.
* Added explicit handling of constant distributions and undefined relative differences.
* Implemented categorical frequency and proportion comparisons.
* Added detection of new, absent and shared synthetic categories.
* Implemented ordinal factor level and ordering preservation diagnostics.
* Added missingness rate and non-finite observation comparisons.
* Implemented numerical, binary, nominal, ordinal and temporal utility assessment.
* Added support for unequal original and synthetic sample sizes.
* Implemented selective variable utility assessment.
* Added graceful handling of incompatible variables and insufficient observations.
* Implemented aggregated statistical utility diagnostics.
* Extended public generation metadata with univariate statistical utility capabilities.
* Preserved original and synthetic input datasets.
* Added local-only privacy safeguards for statistical utility outputs.
* Added 151 passing test assertions.
* Full test suite: 3,882 passed, 0 failures, 0 warnings, 0 skipped.


## Stage 18B — Distributional and Multivariate Statistical Utility

* Implemented empirical cumulative distribution comparisons.
* Added Kolmogorov-Smirnov distance for numerical distributions.
* Implemented exact empirical first Wasserstein distance with support for unequal sample sizes.
* Added range-normalised Wasserstein distance for cross-variable comparisons.
* Implemented total variation distance for categorical distributions.
* Added Kullback-Leibler and bounded Jensen-Shannon divergence calculations.
* Implemented probability distribution validation.
* Added Pearson correlation and Spearman rank correlation preservation diagnostics.
* Implemented bias-corrected Cramer's V for categorical association comparisons.
* Added correlation ratio comparisons for mixed numerical and categorical variables.
* Implemented pairwise complete observation handling.
* Added configurable minimum sample sizes, categorical cardinality limits and maximum variable-pair limits.
* Integrated missingness dependency utility assessment.
* Implemented configurable weighted statistical utility scores ranging from zero to one hundred.
* Added transparent utility component normalisation and weighting.
* Implemented utility score availability checks and explicitly authorised partial scoring.
* Added utility component coverage diagnostics.
* Integrated univariate, distributional, multivariate and missingness utility assessments.
* Extended public generation metadata with distributional and multivariate utility capabilities.
* Preserved local-only privacy safeguards and existing Stage 18A functionality.
* Added 125 passing test assertions.
* Full test suite: 4,007 passed, 0 failures, 0 warnings, 0 skipped.


## Stage 18C — Econometric and Analytical Utility

* Integrated EconR as an optional econometric estimation backend.
* Added analytical utility assessment for linear, logit and probit regression models.
* Implemented user-specified econometric model formulas.
* Added formula compatibility and analytical variable validation.
* Implemented binary response preparation and explicit categorical event selection.
* Added categorical predictor and reference-level harmonisation.
* Implemented complete-case analytical sample preparation.
* Added original and synthetic regression coefficient comparisons.
* Implemented coefficient difference and direction preservation diagnostics.
* Added covariance-based standard error comparisons.
* Implemented descriptive sample-size standard error normalisation.
* Added normal-approximation confidence interval comparisons.
* Implemented linear predictive utility using RMSE, MAE and R-squared.
* Added binary predictive utility using Brier scores, log-loss, classification accuracy and likelihood-based pseudo-R-squared.
* Implemented local cross-data predictive utility assessment.
* Added multiple analytical model assessment and independent model failure handling.
* Integrated analytical utility into the complete statistical utility engine.
* Preserved the existing overall statistical utility score and weighting scheme.
* Added runtime-dependent EconR capability metadata.
* Prevented fitted original-data econometric model objects from being included in analytical utility outputs.
* Added explicit limitations concerning inference on synthetic data.
* Added 68 passing test assertions.
* Full test suite: 4,075 passed, 0 failures, 0 warnings, 0 skipped.


## Stage 19A — Record-Level Disclosure-Risk Assessment

* Implemented a dedicated record-level disclosure-risk assessment engine.
* Added configurable disclosure-risk assessment thresholds.
* Implemented numerical, categorical, binary and temporal variable compatibility checks.
* Integrated potential identifier exclusion into record-level distance calculations.
* Implemented original-reference-range normalised Gower distances.
* Added mixed-type observation similarity comparisons.
* Added constant-variable and extreme numerical range handling.
* Implemented configurable minimum record comparison coverage.
* Distinguished complete and partial record comparisons.
* Implemented exact original-record matching diagnostics.
* Distinguished the number of matching synthetic observations from the total number of matching record pairs.
* Added unique original-record matching diagnostics.
* Implemented configurable rare original-record matching diagnostics.
* Added exact duplicate detection for original and synthetic datasets.
* Preserved numerical precision during duplicate detection.
* Implemented Distance to Closest Record (DCR) diagnostics.
* Implemented Nearest Neighbour Distance Ratio (NNDR) diagnostics.
* Added explicit handling of undefined nearest-neighbour distance ratios.
* Implemented aggregated distance distribution summaries and configurable quantiles.
* Added configurable low-distance threshold diagnostics.
* Implemented conservative nearest-neighbour comparison coverage diagnostics.
* Added computational candidate-pair limits without silent subsampling.
* Distinguished unavailable, partial and completed disclosure assessments.
* Prevented individual record distances, matching indices and original observations from being returned in disclosure assessment results.
* Preserved original and synthetic input datasets and the random number generator state.
* Extended public generation metadata with record-level disclosure assessment capabilities.
* Added explicit limitations concerning anonymity and differential privacy guarantees.
* Added 185 passing test assertions.
* Full test suite: 4,260 passed, 0 failures, 0 warnings, 0 skipped.


## Stage 19B — Identity and Attribute Disclosure Assessment

* Implemented a dedicated identity and attribute disclosure assessment engine.
* Added configurable k-anonymity, l-diversity, t-closeness and sensitive attribute concentration thresholds.
* Implemented explicit quasi-identifier, sensitive attribute and preserved variable selection.
* Added disclosure variable role validation and role compatibility checks.
* Implemented statistical quasi-identifier candidate eligibility diagnostics.
* Prevented automatic assignment of quasi-identifier roles without user specification.
* Implemented exact equivalence class construction for mixed-type variables.
* Added shared original and synthetic equivalence class identification.
* Preserved numerical precision during equivalence class construction.
* Implemented original and synthetic k-anonymity diagnostics.
* Added equivalence class size and unique observation diagnostics.
* Implemented reciprocal equivalence class size diagnostics.
* Added observation-weighted and class-weighted privacy threshold violation rates.
* Implemented original-reference quasi-identifier linkage diagnostics.
* Distinguished matched, unmatched and unavailable original-reference comparisons.
* Added unique original-reference match diagnostics.
* Implemented distinct l-diversity assessment for categorical sensitive attributes.
* Implemented entropy-based l-diversity and effective diversity diagnostics.
* Added sensitive attribute concentration diagnostics.
* Implemented categorical t-closeness using total variation distance.
* Implemented numerical t-closeness using range-normalised Wasserstein distance.
* Added configurable sensitive attribute coverage requirements.
* Implemented computational limits for numerical t-closeness assessment.
* Added linked original sensitive attribute concentration diagnostics.
* Implemented individual preserved-variable original-value overlap assessment.
* Implemented joint preserved-variable combination overlap assessment.
* Added dedicated preserved potential identifier diagnostics.
* Identified preserved quasi-identifiers and preserved sensitive attributes.
* Distinguished complete, partial and unavailable identity disclosure assessments.
* Prevented individual equivalence class identifiers and sensitive values from being returned in disclosure assessment results.
* Preserved original and synthetic input datasets and the random number generator state.
* Extended public generation metadata with identity and attribute disclosure assessment capabilities.
* Preserved existing Stage 19A record-level disclosure assessment functionality.
* Added explicit limitations concerning identity disclosure, anonymity and differential privacy guarantees.
* Added 202 passing test assertions.
* Full test suite: 4,462 passed, 0 failures, 0 warnings, 0 skipped.


## Stage 19C — Integrated Privacy Assessment and Release Recommendations

* Implemented a complete integrated privacy assessment engine.
* Integrated preliminary privacy warnings with post-generation disclosure diagnostics.
* Preserved the existing structured privacy warning registry and warning emission behaviour.
* Introduced structured disclosure finding codes ANON-D201 to ANON-D230.
* Implemented configurable integrated privacy assessment thresholds.
* Added structured machine-readable disclosure findings.
* Distinguished flagged, clear, unavailable and non-applicable findings.
* Implemented critical, high, moderate and undetermined privacy-risk classifications.
* Distinguished the absence of configured threshold exceedances from formal anonymity guarantees.
* Integrated exact record matching and rare record disclosure diagnostics.
* Integrated Distance to Closest Record and Nearest Neighbour Distance Ratio findings.
* Added record-level assessment coverage requirements.
* Integrated synthetic k-anonymity violation diagnostics.
* Integrated original-reference identity linkage diagnostics.
* Integrated categorical distinct and entropy-based l-diversity findings.
* Integrated categorical and numerical t-closeness findings.
* Added sensitive attribute concentration and linked original concentration findings.
* Implemented independent potential identifier overlap assessment.
* Assessed potential identifiers independently of declared preserved-variable roles.
* Integrated joint preserved-variable disclosure diagnostics.
* Added explicit sensitive attribute and preserved-variable role completeness requirements.
* Implemented synthetic variable assessment scope diagnostics.
* Distinguished incomplete assessment coverage from detected disclosure risk.
* Integrated statistical utility summaries into privacy assessment reports.
* Implemented descriptive privacy-utility trade-off classifications.
* Prevented high statistical utility from offsetting detected disclosure risks.
* Implemented prioritised privacy assessment recommendations.
* Implemented conservative external release recommendation classifications.
* Prevented incomplete assessments from receiving favourable release recommendations.
* Prevented automatic external release authorisation.
* Preserved aggregate-only and local-only privacy assessment safeguards.
* Prevented original warning objects, fitted models, individual records and matching indices from being retained in integrated assessment results.
* Added explicit methodological limitations concerning anonymity, differential privacy and legal compliance.
* Extended public generation metadata with integrated privacy assessment capabilities.
* Preserved existing Stage 19A and Stage 19B disclosure assessment functionality.
* Introduced no additional runtime dependencies.
* Added 173 passing test assertions.
* Full test suite: 4,635 passed, 0 failures, 0 warnings, 0 skipped.

## Stage 20A — Public Generation Engine and Statistical Method Orchestration

### Stage 20A.1 — Public Generation Architecture Review and Preparation

* Reviewed the existing public anonymise() architecture.
* Reviewed generation argument validation and metadata construction.
* Reviewed variable selection and automatic variable-type detection.
* Established the architectural foundation for public generation orchestration.
* Identified the integration requirements for existing statistical generation engines.
* Reviewed compatibility with existing generation-planning behaviour.
* Prepared the public interface for subsequent generation engine integration.
* Added 52 passing test assertions.
* Full test suite: 4,687 passed, 0 failures, 0 warnings, 0 skipped.


### Stage 20A.2 — Complete Generation Orchestration

* Extended the central public generation execution engine.
* Implemented comprehensive generated output integrity assessment.
* Added generated dataset structure validation.
* Added requested and actual synthetic sample-size reconciliation.
* Implemented requested and generated variable reconciliation.
* Added detection of unexpected and duplicated generated variables.
* Implemented generation variable coverage diagnostics.
* Distinguished requested, attempted and executed generation methods.
* Implemented consistent final generation execution statuses.
* Distinguished complete, partial, unavailable and failed generation.
* Prevented incomplete generation from being reported as successful.
* Implemented automatic rejection of structurally invalid generated datasets.
* Preserved requested variable ordering in generated datasets.
* Preserved existing generation metadata and public status semantics.
* Verified potential identifier omission and partial generation reporting.
* Preserved local-only processing and aggregate-only execution diagnostics.
* Preserved existing export restrictions.
* Introduced no additional runtime dependencies.
* Added 90 passing test assertions.
* Full test suite: 4,777 passed, 0 failures, 0 warnings, 0 skipped.


### Stage 20A.3 — Automatic Variable-Type Integration

* Integrated automatic statistical variable-type detection into public generation.
* Integrated manual statistical type overrides.
* Implemented selection-aware type override handling.
* Established unified statistical generation families.
* Integrated continuous, discrete, count and proportion variables.
* Integrated binary, nominal, ordinal and logical variables.
* Integrated Date, datetime and duration variables.
* Implemented deterministic constant variable generation.
* Implemented entirely missing variable generation.
* Preserved supported storage types, factor levels and temporal classes.
* Implemented explicit variable generation eligibility diagnostics.
* Distinguished unsupported variables from eligible statistical variables.
* Distinguished statistical type classifications from potential identifier classifications.
* Prevented manual statistical type overrides from bypassing identifier protection.
* Excluded identifiers and unsupported variables before statistical engine execution.
* Implemented explicit handling of datasets without eligible generation variables.
* Added safeguards against unexpected generation of protected variables.
* Integrated special-variable completion with public generation orchestration.
* Prevented deterministic special-variable generation from overriding statistical engine failures.
* Preserved compositional generation boundaries during special-variable completion.
* Implemented variable-level generation outcome diagnostics.
* Preserved existing generation integrity and privacy safeguards.
* Established a dedicated public generation test suite in test-public-generation.R.
* Reorganised internal helper tests and public integration tests without removing existing assertions.
* Introduced no additional runtime dependencies.
* Added 157 passing test assertions.
* Full test suite: 4,934 passed, 0 failures, 0 warnings, 0 skipped.


### Stage 20A.4 — Automatic Distribution Selection

* Integrated existing statistical distribution fitting into public generation diagnostics.
* Integrated automatic reference distribution selection.
* Implemented explicit variable-specific numerical distribution overrides.
* Added statistical type and distribution compatibility validation.
* Integrated continuous, discrete, count, proportion and numerical binary distribution methods.
* Integrated existing fitted distribution parameters with synthetic observation generation.
* Implemented validation of distribution-specific fitting arguments.
* Added generated observation and distribution support validation.
* Preserved compatible integer storage types.
* Implemented deterministic variable-specific seed derivation.
* Added unsuccessful model fitting and generation diagnostics.
* Implemented explicitly authorised automatic distribution fallbacks.
* Prevented silent substitution of unsuccessful explicit distribution methods.
* Distinguished requested, selected reference and actual explicitly executed distribution models.
* Prevented incompatible distribution overrides for compositional components.
* Restricted explicit distribution overrides to independent generation pending multivariate integration.
* Preserved identifier protection and existing generation integrity safeguards.
* Prevented fitted statistical models and original records from being retained in distribution diagnostics.
* Introduced no additional runtime dependencies.
* Added 61 passing test assertions.
* Full test suite: 4,995 passed, 0 failures, 0 warnings, 0 skipped.


### Stage 20A.5 — Bayesian Categorical Generation

* Integrated existing Bayesian categorical generation into the public anonymise() interface.
* Added explicit Dirichlet-Categorical and Beta-Bernoulli method specifications.
* Implemented automatic resolution of categorical method aliases.
* Integrated configurable symmetric Bayesian prior concentrations.
* Added alpha as an alternative to prior specification.
* Implemented validation of mutually exclusive prior arguments.
* Integrated posterior predictive generation using posterior draws or posterior means.
* Added statistical type and categorical method compatibility validation.
* Integrated nominal, ordinal, logical and binary variable generation.
* Preserved supported categorical classes and declared factor ordering.
* Preserved logical and binary variable semantics.
* Implemented generated categorical value validation.
* Preserved rare-category suppression safeguards.
* Prevented deterministic special-variable generation from bypassing constant-category protection.
* Implemented explicit authorisation of constant-category generation.
* Preserved identifier protection during Bayesian categorical model fitting.
* Integrated mixed numerical and Bayesian categorical method overrides.
* Added categorical generation and posterior estimation diagnostics.
* Distinguished automatic and explicitly requested categorical generation.
* Distinguished default and user-specified prior configurations.
* Prevented unauthorised categorical generation fallbacks.
* Prevented original category counts, fitted models and posterior parameters from being retained in public diagnostics.
* Preserved existing generation integrity and export restrictions.
* Introduced no additional runtime dependencies.
* Added 75 passing test assertions.
* Full test suite: 5,070 passed, 0 failures, 0 warnings, 0 skipped.


### Stage 20A.6 — Compositional Data Generation

* Integrated existing Dirichlet compositional generation into the public generation integrity framework.
* Implemented comprehensive public composition-group validation.
* Added validation of unique composition-group names and component variables.
* Implemented support for multiple independent composition groups.
* Integrated scalar composition totals and named group-specific totals.
* Added validation of positive and finite composition totals.
* Prevented overlapping composition-group specifications.
* Prevented protected identifiers and unsupported variables from entering compositional generation.
* Prevented individual distribution overrides for composition components.
* Implemented original composition eligibility diagnostics.
* Added complete and incomplete composition observation diagnostics.
* Implemented original composition total validation.
* Added non-negative and finite component validation.
* Implemented explicit boundary observation and zero-component diagnostics.
* Preserved existing ordinary Dirichlet boundary restrictions without introducing unvalidated zero replacement.
* Implemented generated composition integrity assessment.
* Added numerical composition total preservation diagnostics.
* Implemented atomic composition-group handling.
* Prevented incomplete or invalid composition groups from being returned as independently generated components.
* Excluded compositional components from independent marginal distribution fitting diagnostics.
* Distinguished Bayesian categorical Dirichlet generation from joint compositional Dirichlet generation.
* Added group-level and aggregate public compositional generation diagnostics.
* Preserved existing generation integrity and privacy safeguards.
* Introduced no additional runtime dependencies.
* Added 68 passing test assertions.
* Full test suite: 5,138 passed, 0 failures, 0 warnings, 0 skipped.


### Stage 20A.7 — Multivariate Dependency Preservation

* Integrated Gaussian copula and conditional multivariate generation into the public generation workflow.
* Preserved automatic, independent, copula and conditional generation strategies.
* Integrated numerical, ordinal and mixed-type dependency preservation.
* Implemented multivariate engine execution diagnostics.
* Added conditional generation fallback diagnostics.
* Implemented automatic identification of informative dependence variables.
* Integrated statistical association assessments using the final synthetic dataset.
* Distinguished dependence modelling from empirical dependence preservation assessment.
* Added diagnostics for unavailable, partial and failed dependence assessments.
* Preserved local execution and prevented retention of original records and fitted models.
* Added 61 passing test assertions.
* Full test suite: 5,199 passing assertions.


### Stage 20A.8 — Random Seed and Reproducibility

* Implemented scoped random number generation across the public generation workflow.
* Integrated consistent explicit seed handling across all generation strategies.
* Preserved the caller's R-visible random number generator state and configuration.
* Implemented random state restoration following generation errors.
* Preserved ambient random number generation when no explicit seed is specified.
* Improved derived seed allocation across generation components.
* Corrected seed derivation to support the complete non-negative integer seed range.
* Integrated public reproducibility diagnostics without retaining internal random generator states.
* Extended reproducibility testing for independent, Gaussian copula, conditional and automatic generation.
* Validated reproducibility of explicit distribution overrides and compositional generation.
* Added 93 passing test assertions.
* Full test suite: 5,292 passing assertions.


### Stage 20A.9 — Synthetic Dataset Assembly

* Implemented final synthetic dataset assembly across public generation strategies.
* Preserved requested variable names and column ordering.
* Preserved supported numerical, logical and categorical storage classes.
* Preserved categorical levels and ordinal level ordering.
* Preserved date classes, datetime time zones and duration units.
* Implemented lossless integer conversion and controlled double storage promotion.
* Added individual generated column validation.
* Implemented rejection of incompatible categorical values and unsupported column structures.
* Removed custom row names and unnecessary record-level attributes.
* Preserved valid partial generation outputs.
* Implemented rejection of invalid assembled datasets.
* Integrated dataset assembly and structural integrity diagnostics.
* Preserved identifier protection and local execution safeguards.
* Added 113 passing test assertions.
* Full test suite: 5,405 passing assertions.


### Stage 20A.10 — Generation Metadata

* Implemented final public generation metadata reconciliation.
* Integrated requested, attempted and executed generation method diagnostics.
* Distinguished reference distribution models from confirmed generation models.
* Added variable-level generation completion metadata.
* Recorded requested and returned dataset dimensions and variable coverage.
* Distinguished attempted generation from successfully returned observations.
* Integrated final categorical and compositional generation status.
* Added returned composition group diagnostics.
* Recorded available multivariate dependency modelling components.
* Reconciled generation metadata with the final synthetic dataset.
* Implemented robust handling of unavailable dependence metadata.
* Preserved planning-mode compatibility.
* Maintained separation between generation completion, utility assessment, privacy assessment and export eligibility.
* Prevented retention of fitted model objects in public generation metadata.
* Added 96 passing test assertions.
* Full test suite: 5,501 passing assertions.


### Stage 20A.11 — Comprehensive Integration Testing

* Implemented comprehensive end-to-end public generation integration tests.
* Validated combined numerical, categorical, ordinal, temporal and compositional generation.
* Validated simultaneous explicit distribution overrides and Bayesian categorical generation.
* Tested multiple compositional groups with different specified totals.
* Validated numerical, ordinal and nominal dependency preservation during automatic multivariate generation.
* Verified reproducibility across combined generation components.
* Validated authorised automatic fallbacks and strict distribution override failures.
* Tested simultaneous identifier protection and atomic composition group omission.
* Validated unavailable generation and simulated statistical engine failures.
* Verified consistency across execution, dataset assembly, completion and public metadata.
* Confirmed explicit rejection of unsupported generation combinations.
* Preserved selective anonymisation planning functionality.
* Verified generation privacy boundaries and export restrictions.
* Added 142 passing test assertions.
* Full test suite: 5,643 passing assertions.


## Stage 20B — Selective Anonymisation and Structural Integration

### Stage 20B.1 — Selective Variable Anonymisation

* Integrated selective variable anonymisation into the public generation workflow.
* Implemented explicit variable exclusion during synthetic generation.
* Implemented explicitly authorised original variable preservation for independent generation.
* Integrated synthetic and preserved variables into a common output dataset.
* Preserved requested output variable names and ordering.
* Prevented unauthorised implicit preservation during generation.
* Implemented initial preserved observation sampling without replacement.
* Introduced consistent row selection across preserved variables.
* Prevented preserved sample sizes from exceeding available original observations.
* Implemented identifier preservation protection.
* Distinguished fully synthetic and partially synthetic datasets.
* Added variable-level metadata for synthetic, preserved, excluded and omitted variables.
* Distinguished synthetic generation dimensions from complete returned dataset dimensions.
* Integrated selective generation reproducibility and RNG state preservation.
* Prevented preserved-only output when synthetic generation is unavailable.
* Introduced explicit retained-original-value and disclosure assessment metadata.
* Preserved planning-mode compatibility and export restrictions.
* Added 85 passing test assertions.
* Full test suite: 5,728 passing assertions.


### Stage 20B.2 — Preserved Variable Alignment

* Implemented dedicated random seed allocation for preserved observation sampling.
* Added original row index validation.
* Implemented reproducible sampling without replacement.
* Prevented duplicated and invalid original row selections.
* Established consistent row alignment across preserved variables.
* Implemented exact verification of preserved numerical and categorical values.
* Preserved categorical levels, ordinal ordering, temporal values and duration units.
* Verified preservation of original missingness patterns.
* Validated full-size and partial-size preserved observation sampling.
* Established preservation sampling independence from synthetic distribution method selection.
* Integrated preserved variable alignment diagnostics.
* Added sampling fractions and unique source observation counts.
* Prevented retention of original row indices and unnecessary row-matching information.
* Integrated preservation linkage risk and disclosure assessment metadata.
* Preserved caller random number generator state.
* Added 92 passing test assertions.
* Full test suite: 5,820 passing assertions.


### Stage 20B.3 — Conditional Generation with Preserved Variables

* Implemented conditional synthetic generation using explicitly preserved variables as predictors.
* Integrated preserved-variable conditioning into automatic and conditional generation strategies.
* Implemented Gaussian normal-score transformations for numerical predictors.
* Implemented categorical predictor indicator encoding with minimum category support requirements.
* Implemented joint latent Gaussian regression with correlated residual generation.
* Added conditional numerical and ordinal generation through synthetic empirical marginal inversion.
* Integrated existing conditional Dirichlet posterior generation for categorical variables.
* Preserved consistent original observation alignment throughout conditional generation.
* Prevented protected identifiers from being used as conditional predictors.
* Implemented transparent unconditional fallback for missing or unavailable predictors.
* Recorded unsupported conditional relationships and unsuccessful conditioning attempts.
* Preserved compositional group integrity during conditional generation.
* Integrated dependence assessment for returned partially synthetic datasets.
* Implemented variable-level conditional generation diagnostics.
* Extended public metadata to distinguish modelled cross-component dependencies.
* Preserved reproducibility and dedicated random seed allocation across conditional generation components.
* Prevented resampling of original target values during conditional generation.
* Preserved fitted-model retention restrictions and disclosure assessment requirements.
* Added 74 passing test assertions.
* Full test suite: 5,894 passing assertions.


### Stage 20B.4. Variable Transformations

* Implemented public variable transformation execution.
* Integrated numerical generalisation, rounding, clipping and categorical redaction.
* Added temporal generalisation for supported date, datetime and duration classes.
* Implemented transformation specification and argument validation.
* Added transformation method and variable type compatibility checks.
* Preserved supported variable classes, storage types and missingness patterns.
* Integrated shared row alignment between preserved and transformed variables.
* Ensured reproducible transformation execution.
* Prevented invalid transformations and incompatible output structures.
* Extended identifier protection to transformed original variables.
* Distinguished synthetic, preserved and transformed variables in public generation metadata.
* Recorded transformation-specific execution diagnostics and disclosure requirements.
* Prevented transformed original information from being classified as fully synthetic data.
* Prevented unavailable synthetic generation from releasing transformed original information.
* Updated public function documentation and development examples.
* Extended internal transformation and public integration tests.
* Full test suite: 5,972 passing tests and no failures, warnings or skipped tests.


### Stage 20B.5. Identifier and Text Protection

* Implemented public synthetic identifier generation.
* Implemented sensitive text replacement using standard placeholders.
* Added explicit `synthetic_id` and `text_placeholder` transformation methods.
* Guaranteed identifier uniqueness within each generated identifier column.
* Prevented exact collisions with original identifier values and factor levels.
* Prevented exact reproduction of original text values through replacement placeholders.
* Enabled replacement generation without sampling original observations.
* Supported expanded synthetic sample sizes for replacement variables.
* Integrated replacement methods with preserved and original-derived transformed variables.
* Distinguished replacement variables from statistically synthetic and original-derived variables.
* Extended public generation and selection metadata to record replacement outcomes.
* Added identifier and text-specific protection diagnostics.
* Recorded identifier uniqueness, collision checks and original value reproduction outcomes.
* Prevented replacement execution from being classified as verified disclosure protection.
* Prevented unavailable generation from reporting completed identifier and text replacement.
* Updated public function documentation and development examples.
* Extended internal identifier protection and public integration tests.
* Full test suite: 6,052 passing tests and no failures, warnings or skipped tests.


### Stage 20B.6. Missingness Generation

* Integrated the existing missingness generation engine into the public anonymise() execution pipeline.
* Integrated independent, joint and conditional missingness generation methods.
* Introduced the public `missing_method` argument.
* Introduced the public `missing_predictors` argument.
* Implemented missingness configuration and predictor selection validation.
* Established independent missingness generation as the default method.
* Enabled explicit disabling of additional missingness generation.
* Integrated synchronized compositional missingness generation.
* Preserved entirely missing variables.
* Protected preserved, transformed and replacement variables from additional missingness generation.
* Prevented conditional missingness predictors from referencing excluded or non-synthetic variables.
* Validated generated missingness structures, variable classes and categorical levels.
* Prevented missingness generation from modifying retained non-missing observations.
* Integrated missingness generation into the reproducible public execution pipeline.
* Recorded requested and executed missingness methods, execution status and fallbacks.
* Added variable-specific missingness diagnostics and generation coverage information.
* Prevented failed missingness generation from being reported as successful synthetic generation.
* Extended public generation and specification metadata.
* Updated public function documentation and development examples.
* Extended internal missingness and public integration tests.
* Full test suite: 6,090 passing tests and no failures, warnings or skipped tests.


### Stage 20B.7. Structural Constraint Integration

* Integrated the existing Stage 16 constraint engine into the public anonymise() execution pipeline.
* Integrated variable-specific minimum, maximum, integer and allowed-value constraints.
* Integrated cross-variable relational constraints.
* Integrated accounting identities and conditional structural rules.
* Integrated compositional total constraint validation.
* Introduced the public `constraint_rules` argument.
* Introduced the public `constraint_config` argument.
* Implemented dataset-specific public constraint validation.
* Integrated explicitly authorised deterministic constraint repair.
* Integrated rejection-based constrained generation and bounded regeneration.
* Preserved requested statistical generation methods during constrained regeneration.
* Restricted constraint repair targets to statistically synthetic variables.
* Protected preserved, transformed and replacement variables against unauthorised modification.
* Protected variable classes, storage types, categorical levels and existing missingness during constraint repair.
* Integrated configurable regeneration limits, numerical tolerances and missing-value policies.
* Implemented configurable constraint failure behaviour.
* Prevented invalid or insufficiently generated datasets from being returned as successful outputs.
* Integrated final structural constraint reassessment following missingness generation.
* Distinguished evaluated constraint violations from unavailable constraint checks.
* Distinguished complete constraint satisfaction from acceptance under an explicit missing-value policy.
* Extended public generation and specification metadata with constraint diagnostics.
* Preserved reproducibility throughout constrained generation.
* Updated public function documentation and development examples.
* Extended internal constraint and public integration tests.
* Full test suite: 6,136 passing tests and no failures, warnings or skipped tests.


### Stage 20B.8. Final Dataset Structure Validation

* Implemented automatic validation of the final assembled dataset.
* Validated synthetic sample sizes, column names and variable ordering.
* Verified variable types, storage compatibility and categorical levels.
* Validated preserved and transformed values against their prepared references.
* Verified synthetic identifier uniqueness and replacement collision protection.
* Validated compositional totals and component-level missingness consistency.
* Verified structural constraint acceptance and selection integrity.
* Integrated final structure validation into public generation execution.
* Added comprehensive final structure diagnostics and public metadata.
* Distinguished complete, partial, unavailable and invalid dataset structures.
* Prevented structurally invalid datasets from being returned as successful generation results.
* Expanded internal and public integration tests.
* Full test suite: 6,222 passing tests and no failures, warnings or skipped tests.


### Stage 20B.9. Comprehensive Testing

* Completed Stage 20B: Selective Anonymisation and Structural Integration.
* Added comprehensive end-to-end public generation integration tests.
* Verified complete and partial synthetic generation.
* Verified combined synthetic, preserved, excluded, transformed and replaced variables.
* Validated preserved-variable alignment and conditional generation.
* Tested independent, joint and conditional missingness integration.
* Verified compositional missingness and preservation of compositional totals.
* Tested structural constraint integration and failure behaviour.
* Verified rejection of incompatible generation specifications.
* Verified original dataset preservation.
* Confirmed reproducibility and random number generator state preservation.
* Successfully executed the complete package test suite.
* Full test suite: 6,334 passing tests.


## Stage 20C — Automatic Utility and Privacy Assessment and S3 Integration

### Stage 20C.1. Automatic Statistical Utility Assessment

* Integrated the existing statistical utility engines into the public anonymise() workflow.
* Introduced the dedicated utils_public_utility.R orchestration module.
* Implemented automatic univariate and distributional utility assessment.
* Integrated numerical and categorical statistical comparisons.
* Integrated multivariate dependence utility.
* Integrated missingness and missingness dependence utility.
* Integrated overall weighted statistical utility scores.
* Added configurable utility component weights.
* Added configurable utility assessment scope.
* Supported explicit inclusion of preserved variables in utility assessment.
* Prevented preserved and replacement variables from inflating default synthetic utility scores.
* Distinguished complete, partial, unavailable, disabled and failed utility assessments.
* Added utility variable coverage and unavailable component diagnostics.
* Supported explicit disabling of automatic utility assessment.
* Integrated utility assessment results into public generation and processing metadata.
* Extended public result integrity validation to cover utility assessment consistency.
* Maintained separation between statistical utility, privacy assessment and export eligibility.
* Verified reproducibility, RNG isolation and original dataset preservation.
* Updated public function documentation and development examples.
* Added dedicated public utility orchestration and integration tests.
* Full test suite: 6,447 passing tests.


### Stage 20C.2. Econometric Utility Integration

* Integrated the existing EconR analytical utility backend into the public anonymise() workflow.
* Introduced user-specified econometric model specifications and analytical utility configuration.
* Integrated linear regression, logit and probit model comparisons.
* Integrated original and synthetic coefficient comparisons.
* Integrated standard error, confidence interval and coefficient direction diagnostics.
* Integrated estimation sample size and predictive utility comparisons.
* Implemented independent econometric model execution and failure handling.
* Distinguished complete, partial, unavailable and failed analytical utility assessments.
* Added model-level coefficient coverage and overall model coverage diagnostics.
* Supported synthetic and explicitly preserved variables in econometric models.
* Maintained optional dependency behaviour when EconR is unavailable.
* Prevented retention of fitted original and synthetic econometric model objects.
* Protected against retention of sensitive formula environments.
* Maintained separation between statistical utility and econometric utility.
* Integrated analytical utility results into public generation and processing metadata.
* Extended public result integrity validation to cover analytical utility consistency.
* Documented limitations of statistical inference using synthetic data.
* Verified reproducibility, RNG isolation and original dataset preservation.
* Updated public documentation and development examples.
* Expanded public utility orchestration and integration tests.
* Full test suite: 6,544 passing tests.


### Stage 20C.3. Automatic Privacy Assessment

* Integrated the existing Stage 19A–19C disclosure-risk engines into the public anonymise() workflow.
* Introduced the dedicated utils_public_privacy.R orchestration module.
* Integrated preliminary privacy warnings with automatic integrated privacy assessment.
* Added public quasi-identifier and sensitive attribute specifications.
* Implemented automatic privacy assessment scope resolution.
* Integrated exact record matching, rare record matching and duplicate detection.
* Integrated distance to closest record (DCR) and nearest-neighbour distance ratio (NNDR) diagnostics.
* Integrated k-anonymity, l-diversity and t-closeness assessment.
* Integrated original-reference linkage and attribute concentration diagnostics.
* Integrated preserved-variable disclosure and independent identifier overlap assessment.
* Derived preserved-variable roles from the actual output dataset.
* Added configurable record-level, identity and integrated privacy thresholds.
* Implemented privacy variable coverage and role completeness diagnostics.
* Distinguished complete, partial, unavailable, disabled and failed privacy assessments.
* Prevented incomplete output coverage from being reported as complete privacy assessment.
* Supported explicit disabling of integrated privacy assessment while preserving preliminary warnings.
* Integrated privacy assessment results into public generation and processing metadata.
* Extended public result integrity validation to cover privacy assessment consistency.
* Maintained local diagnostic handling and prevented automatic export authorisation.
* Verified reproducibility, RNG isolation and original dataset preservation.
* Updated public documentation and development examples.
* Added dedicated public privacy orchestration and integration tests.
* Full test suite: 6,669 passing tests.


### Stage 20C.4. Privacy-Utility Trade-Off

* Integrated previously calculated statistical utility results into public privacy assessment.
* Reused the existing Stage 19C privacy-utility trade-off and release recommendation engines.
* Prevented redundant statistical utility calculations during integrated privacy assessment.
* Established independent statistical utility and privacy-risk classifications.
* Integrated configurable minimum statistical utility thresholds.
* Prevented partial and unavailable utility scores from satisfying utility thresholds.
* Prevented high statistical utility from compensating for disclosure risks.
* Explicitly avoided constructing combined privacy-utility scores.
* Integrated public privacy-risk classifications and assessment coverage safeguards.
* Prevented incomplete privacy assessments from being interpreted as favourable privacy outcomes.
* Integrated prioritised privacy recommendations and supplementary public assessment recommendations.
* Integrated release recommendations distinguishing unacceptable risk, incomplete assessment, additional review and mandatory manual review.
* Preserved preliminary privacy restrictions as independent release blockers.
* Maintained separation between assessment results and external release authorisation.
* Integrated privacy-utility and release diagnostics into public generation and processing metadata.
* Extended public result integrity validation to reject unauthorised release claims.
* Preserved support for independently disabled statistical utility and privacy assessments.
* Updated public documentation and development examples.
* Expanded public privacy orchestration and integration tests.
* Full test suite: 6,762 passing tests.


### Stage 20C.5. Final S3 Result Architecture

* Finalised the standard ten-component `anonymiser` S3 result architecture.
* Introduced versioned result architecture metadata and a structured component manifest.
* Integrated result architecture construction into the public `anonymise()` function.
* Distinguished returned datasets from local configuration and diagnostic information.
* Implemented recursive diagnostic retention inspection.
* Added protection against unnecessary retention of original datasets, fitted statistical models, individual distances, matching indices and environments.
* Preserved legitimate aggregate diagnostics and explicitly requested original-derived output values.
* Integrated generation, statistical utility, analytical utility, privacy and reproducibility information into the result architecture.
* Established explicit boundaries between dataset availability, export candidacy and disclosure authorisation.
* Preserved backward compatibility with the existing public interface and top-level S3 components.
* Validated result serialisation and restoration.
* Added dedicated internal and public-interface tests for result architecture and diagnostic retention.
* Full test suite: 6,867 passing tests.


### Stage 20C.6. Public Accessors, Printing and Summary Methods

* Introduced the public anonymised_data() dataset accessor.
* Introduced the public anonymiser_report() diagnostic reporting accessor.
* Integrated generation and variable handling reports.
* Integrated statistical and analytical utility reporting.
* Integrated structural constraint and final structural validation reporting.
* Integrated privacy-risk, disclosure warning and release-status reporting.
* Updated print.anonymiser() to include integrated assessment information.
* Updated summary.anonymiser() and print.summary.anonymiser().
* Preserved the existing nine-component S3 summary architecture.
* Maintained compatibility with compact summaries and configurable warning display limits.
* Distinguished unavailable, disabled, incomplete and completed assessments.
* Maintained explicit boundaries between local diagnostics and external disclosure authorisation.
* Ensured dataset access and reporting do not modify result objects.
* Ensured reporting does not alter the random-number generator state.
* Preserved invisible return behaviour for S3 print methods.
* Validated summary serialisation and restoration.
* Extended the existing public result test suite.
* Introduced no additional runtime dependencies.
* Full test suite: 6,947 passing tests.


### Stage 20C.7. Public Interface Finalisation

* Finalised the 36-argument public anonymise() interface.
* Preserved existing public argument names, ordering and default values.
* Established regression tests for public interface stability and backward compatibility.
* Updated public documentation to reflect the complete synthetic generation pipeline.
* Documented statistical generation, selective variable handling, missingness generation and structural constraint integration.
* Documented statistical and analytical utility assessment configuration.
* Documented disclosure-risk assessment and privacy-utility trade-off functionality.
* Clarified planning, generation and automatic assessment behaviour.
* Clarified the limitations of currently unsupported functionality, including formal differential privacy.
* Documented public dataset retrieval and diagnostic reporting functions.
* Updated public function examples to demonstrate planning, generation and result access.
* Validated public namespace exports and internal implementation boundaries.
* Preserved independent control of statistical utility and privacy assessments.
* Maintained explicit boundaries between synthetic generation and external disclosure authorisation.
* Introduced no additional public arguments or runtime dependencies.
* Full test suite: 6,986 passing tests.


### Stage 20C.8. End-to-End Integration Testing

* Completed Stage 20C and the complete Stage 20 public integration framework:
* Validated the complete public synthetic generation workflow.
* Validated fully and partially synthetic dataset generation.
* Validated mixed-type generation and variable storage class compatibility.
* Validated combined synthetic, preserved, transformed and excluded variable handling.
* Validated integrated joint missingness generation.
* Validated variable-specific and conditional structural constraint enforcement.
* Validated compositional generation and compositional total enforcement.
* Validated automatic statistical utility assessment.
* Validated optional EconR analytical and econometric utility assessment.
* Validated integrated disclosure-risk assessment.
* Validated incomplete generation and disabled assessment behaviour.
* Validated disclosure restrictions for preserved identifiers.
* Validated public dataset access and integrated diagnostic reporting.
* Validated S3 result and summary architecture compatibility.
* Validated integrated printing and summary methods.
* Validated original dataset preservation.
* Validated end-to-end random seed reproducibility.
* Validated external random-number generator state preservation.
* Validated complete result serialisation and restoration.
* Maintained explicit boundaries between synthetic generation and external disclosure authorisation.
* Introduced no additional public arguments or runtime dependencies.
* Full test suite: 7,145 passing tests.


## Stage 21 — Privacy-Aware Export and Data Sharing

### Stage 21A.1. Public Export Interface

* Introduced the public export_anonymised() function.
* Established public export arguments and configuration defaults.
* Separated public export functionality from internal export utilities.
* Introduced the anonymiser_export_plan S3 class.
* Implemented completed generation result validation.
* Prevented export preparation for planning and incomplete generation results.
* Implemented result architecture and dataset dimension consistency validation.
* Implemented automatic and explicit export format resolution.
* Established CSV and RDS as the supported export formats.
* Implemented export destination and filename validation.
* Prevented remote export destinations and symbolic-link destinations.
* Implemented existing file and overwrite protection.
* Prevented overwriting unverified existing files.
* Introduced explicit user acknowledgement configuration.
* Implemented side-effect-free dry-run export preparation.
* Prevented file creation before privacy-aware export safeguards are implemented.
* Maintained separation between local diagnostics and potentially shareable datasets.
* Ensured export preparation does not modify anonymiser result objects.
* Introduced no additional runtime dependencies.
* Full test suite: 7,208 passing tests.


### Stage 21A.2. Privacy-Aware Export Validation

* Integrated privacy-aware export validation into export_anonymised().
* Implemented SHA-256 dataset and assessment integrity fingerprints.
* Integrated automatic integrity recording into public result construction.
* Implemented detection of modified synthetic observations, dataset structure and assessment information.
* Required reassessment of modified or unverifiable results.
* Integrated automatic disclosure-risk assessment and release recommendations into export decisions.
* Implemented detection of disabled, unavailable and incomplete privacy assessments.
* Implemented blocking conditions for high and critical disclosure risks.
* Integrated blocking and severe privacy warning detection.
* Implemented preserved potential identifier assessment.
* Integrated final structural constraint validation into export decisions.
* Implemented incomplete privacy role and output scope detection.
* Introduced blocked, review_required and eligible export decision classifications.
* Required explicit user acknowledgement before establishing export eligibility.
* Prevented user acknowledgement from overriding blocking disclosure conditions.
* Distinguished local dataset retrieval, export eligibility and external disclosure authorisation.
* Preserved integrity validation across normal result serialisation and restoration.
* Introduced dedicated internal export validation tests in test-public-export.R.
* Added digest as a runtime dependency for SHA-256 integrity verification.
* Full test suite: 7,309 passing tests.


### Stage 21A.3. Export Decision Metadata

* Completed Stage 21A — Export Infrastructure and Privacy Safeguards:
* Introduced versioned structured export decision metadata.
* Recorded export configuration, destination and generation validation outcomes.
* Recorded privacy assessment status, disclosure-risk classifications and release recommendations.
* Integrated dataset and assessment integrity validation metadata.
* Recorded structural validation and reassessment requirements.
* Recorded export blocking conditions and explicit user acknowledgement.
* Distinguished export decision status from export execution and file creation status.
* Added UTC decision timestamps and package version metadata.
* Integrated structured export metadata into unsuccessful export attempts.
* Preserved existing structured AnonymiseR error conditions.
* Prevented unsuccessful validation from being represented as successful export.
* Excluded original observations, fitted statistical models, dataset fingerprints and individual disclosure diagnostics from export decision metadata.
* Maintained local-only export metadata without automatically creating persistent logs.
* Introduced no additional public arguments or runtime dependencies.
* Full test suite: 7,418 passing tests.


### Stage 21B.1. Synthetic Data Export Formats

* Implemented actual file export through export_anonymised().
* Introduced the anonymiser_export_result S3 class for completed exports.
* Integrated file writing with privacy validation, integrity verification and explicit user acknowledgement.
* Implemented CSV export with UTF-8 encoding.
* Implemented numerical formatting using up to 17 significant digits.
* Implemented explicit CSV missing-value representation and collision detection.
* Implemented selective CSV field quoting and embedded quotation mark escaping.
* Implemented batched CSV row writing.
* Implemented RDS export with supported statistical classes and attributes.
* Implemented Stata DTA export through the optional haven package.
* Preserved variable names and column ordering across supported formats, subject to format-specific restrictions.
* Excluded arbitrary dataset attributes, original row names and unnecessary local diagnostic information.
* Implemented staged file preparation and exported file integrity verification.
* Introduced a local, session-specific export receipt registry.
* Implemented verified overwrite protection for previously exported files.
* Prevented overwriting modified and unverified existing files.
* Integrated file creation outcomes into structured export decision metadata.
* Preserved privacy restrictions during actual export execution.
* Validated numerical precision, missing-value handling and statistical class compatibility.
* Documented format-specific limitations and export receipt behaviour.
* Added haven as an optional dependency.
* Full test suite: 7,471 passing tests.