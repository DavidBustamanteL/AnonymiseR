# AnonymiseR

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25531656.svg)](https://doi.org/10.5281/zenodo.25531656)

**Privacy-Preserving Synthetic Data for AI-Assisted Workflows**

![Development Status](https://img.shields.io/badge/status-under_development-orange)
![Version](https://img.shields.io/badge/version-0.0.0.9000-blue)
![Language](https://img.shields.io/badge/language-R-blue)
![License](https://img.shields.io/badge/license-MIT-green)

## Overview

AnonymiseR is an R package under development for generating fully and
partially synthetic datasets from sensitive original data.

The package is designed to enable researchers, economists, data scientists
and organisations to develop, test and debug analytical workflows without
directly exposing sensitive original records to external artificial
intelligence systems or third-party services.

AnonymiseR aims to preserve relevant statistical and structural properties
of the original dataset while reducing potential disclosure risks through
configurable statistical generation and privacy assessment mechanisms.

## Motivation

The increasing use of artificial intelligence in research and data science
creates new challenges concerning data protection, confidentiality and
responsible data sharing.

Sensitive datasets cannot always be shared with external AI systems,
particularly when they contain personal, financial, medical, administrative
or confidential institutional information.

AnonymiseR aims to address this challenge by generating synthetic
representations of original datasets locally.

These synthetic datasets can subsequently be used to develop analytical
workflows, statistical models, visualisations and data-processing code
that can later be executed on the protected original data.

## Intended Workflow

```text
Original Sensitive Data
          |
          v
Local Statistical Profiling
          |
          v
Selective Variable Handling
          |
          v
Synthetic Data Generation
          |
          v
Statistical Utility Assessment
          |
          v
Privacy and Disclosure-Risk Assessment
          |
          v
Controlled Synthetic Data Export
          |
          v
AI-Assisted Code Development
          |
          v
Local Execution on Original Data
```

## Planned Features

### Variable Handling

- Automatic variable-type detection.
- Selective variable anonymisation.
- Preservation of approved original variables.
- Variable exclusion.
- Variable-specific transformations.
- Synthetic identifier generation.
- Configurable synthetic sample sizes.

### Statistical Generation

- Continuous distribution modelling.
- Discrete numerical distribution modelling.
- Bayesian categorical generation.
- Dirichlet-multinomial generation.
- Beta-Bernoulli generation.
- Ordinal variable modelling.
- Automatic distribution selection.
- Conditional synthetic generation.
- Gaussian copulas.
- Sequential conditional generation.
- Multivariate dependency preservation.

### Data Structures

- Cross-sectional data.
- Grouped data.
- Hierarchical data.
- Clustered data.
- Panel data.
- Longitudinal data.
- Missing-data patterns.
- Logical and structural constraints.

### Statistical Utility

- Distributional comparisons.
- Descriptive statistics comparisons.
- Dependence structure comparisons.
- Regression-based comparisons.
- Missing-data comparisons.
- Structural validation.
- Statistical utility diagnostics.

### Privacy and Disclosure Risk

- Direct identifier detection.
- Potential quasi-identifier detection.
- Rare category detection.
- Uniqueness assessment.
- Exact record matching.
- Nearest-neighbour similarity assessment.
- Linkability assessment.
- Membership inference risk assessment.
- Attribute disclosure-risk assessment.
- Structured privacy warnings.
- Differential privacy mechanisms.
- Privacy budget accounting.
- Controlled external exports.

## Design Principles

AnonymiseR is developed according to the following principles:

- Local execution.
- No external API calls.
- No telemetry.
- User-controlled variable handling.
- Statistical interpretability.
- Privacy by design.
- Configurable statistical fidelity.
- Computational efficiency.
- Reproducibility.
- Comprehensive statistical validation.
- Cross-language methodological consistency.

The original dataset must not be stored in returned AnonymiseR objects.

## Intended Applications

AnonymiseR is intended to support:

- Academic research.
- Econometric analysis.
- Statistical programming.
- Data science.
- Machine learning development.
- Artificial intelligence assisted programming.
- Data-cleaning workflows.
- Statistical teaching.
- Software testing.
- Confidential institutional research.

Synthetic datasets generated for code development should not automatically
be treated as suitable for substantive statistical inference.

## Installation

AnonymiseR is currently under development and is not yet available on CRAN.

The development version will eventually be installable from GitHub using:

```r
remotes::install_github("DavidBustamanteL/AnonymiseR")
```

## Development Status

AnonymiseR is currently in its initial development stage.

The package architecture, statistical methodologies and privacy framework
are being established before implementing the statistical generation engines.

The planned functionality described in this document is not yet fully
implemented or validated.

## Future Development

The initial implementation will be developed in R.

A subsequent Python implementation is planned, following the same
statistical methodologies, privacy principles and validation standards.

## Privacy Disclaimer

Synthetic data are not automatically anonymous.

The generation of synthetic observations does not necessarily eliminate
disclosure risks, particularly when original statistical properties,
rare categories, outliers or individual-level dependencies are preserved.

AnonymiseR aims to provide statistical mechanisms and diagnostic tools
that support privacy-preserving synthetic data generation.

The use of AnonymiseR does not automatically guarantee anonymity,
confidentiality or compliance with applicable data protection regulations.

Users remain responsible for evaluating whether generated datasets
are appropriate for their intended use and external disclosure.

## Citation

Citation information can be obtained from the installed R package using:

```r
citation("AnonymiseR")
```

Citation metadata are also available through the GitHub repository.

## Licence

AnonymiseR is distributed under the MIT License.

See [LICENSE.md](LICENSE.md) for further information.

## Author

David Bustamante

Copyright (c) 2026 David Bustamante.