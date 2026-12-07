# Publication workflow checkpoint - 7 December 2026

## Status

The complete R analysis and comparison with the retained publication references
passed on the maintainer's Mac. This checkpoint is based on the terminal output
reported on 7 December 2026; the detailed machine-readable records remain in the
local run directory below.

The working branch is `publication-reorganisation`. The R runner was committed
as `5ce41c3` (`Add publication analysis runner`). This document accompanies the
numerical verifier in the next checkpoint commit.

## Completed local run

```text
outputs/publication_runs/20261207T203900Z-analysis-1436b3bb5be54/
```

The analysis command completed with `Run status: analysis_completed`, including
the country-clustered models. It generated 46 analysis output files and passed
the runner's output, input and code integrity checks.

| Validated input product | Rows |
| --- | ---: |
| Master | 2,691 |
| Country definitions | 39 |
| Comparators | 2,622 |
| Nordic duration prevalence | 1,380 |
| External comparisons | 108 |
| Source coverage | 39 |

The primary panel contains 39 countries. The comparator panel contains the
specified common set of 38 countries, excluding Romania.

## Numerical verification

The verifier reported:

| Check | Result |
| --- | --- |
| Analysis output integrity | 46/46 files passed |
| Retained-reference comparisons | 35/35 files passed |
| Finite numerical values compared | 27,784 |
| Files without direct retained numerical references | 11 |
| Explanatory annotation differences recorded separately | 10 |
| Overall verification status | `passed` |

The detailed report is at:

```text
outputs/publication_runs/20261207T203900Z-analysis-1436b3bb5be54/verification-20261207T205804Z-7cfk5r9l/verification_report.json
```

The verifier checks row identifiers, numerical values, missingness, scientific
labels and eligibility flags. Floating-point comparisons retain the original
rule `abs(actual - reference) <= 1e-8 + 1e-7 * abs(reference)`. Discrete country
counts, year fields, duration categories and group codes are checked exactly.
Nordic source-version labels are checked as exact metadata.

The 35 retained reference CSVs were copied unchanged from the saved publication
package and authenticated against its original SHA-256 records. The reference
manifest's SHA-256 is pinned in the verifier:

```text
1163b7288f87cee0d9768e0060a4fe78e0aa0d645fefeabc182e0d5926714a9f
```

The explanatory columns `notes` in Table S1, `scope` in the expenditure-component
association table, and `comparison_note` in the cross-source comparison table
are identified separately in the frozen contract. Their wording differs in the
saved reconstruction; the verifier records those differences explicitly.

## Scope of the completed checks

The result establishes reproduction of the 35 retained-reference tables under
the declared checks. It does not establish independent numerical validation of
all 46 outputs or validation of the upstream source estimation models.

The following 11 files have file-integrity checks but no direct retained
numerical-reference comparison:

- `analysis_run_metadata.csv` - stable execution flags are checked separately.
- `annual_burden_summary.csv`
- `annual_comparator_summary.csv`
- `annual_dispersion.csv`
- `country_clustered_residual_year_patterns.csv`
- `country_clustered_series_diagnostics.csv`
- `country_deletion_endpoint_changes.csv`
- `expenditure_component_per_doubling.csv`
- `expenditure_ratio_prediction.csv`
- `external_comparison_pairs.csv`
- `external_comparison_prediction.csv`

## Current entry points and local references

| Purpose | Path |
| --- | --- |
| Input configuration | `config/publication_inputs.R` |
| Input validation and assembly | `R/publication_input_builder.R` |
| Statistical analysis | `R/publication_analysis.R` |
| Full analysis runner | `scripts/24_run_publication.R` |
| Retained-reference verifier | `scripts/25_verify_publication.py` |
| Frozen local reference package | `data_reference/publication_reference_2026-12-06/` |

Run-specific records and source/reference data remain local. The analysis record
and the subsequent verification report are separate records; verification does
not rewrite the original `run_status.csv` or `run_manifest.rds`.

## Work to resume later

1. Integrate the publication renderer with the explicit verified run directory.
2. Check generated figure/table values, labels, numbering, captions and layouts.
3. Add separately labelled checks for numerical outputs without direct retained
   references, particularly plotting operands, fitted curves and diagnostics.
4. Complete workflow documentation and software-environment capture for the
   final public release.

Submission readiness of the current manuscript, supplement and final figure
files is a separate editorial check. This checkpoint does not certify that
those files have been compared with the verified run. Existing submission files
can be used once their consistency with the verified results has been checked.
