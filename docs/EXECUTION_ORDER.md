# Execution order

`run_main.sh` runs stages 01–31 and `run_si.sh` runs stages 01–48, each with the required arguments and working directories.
For upstream reconstruction, follow the separate numbered acquisition commands
in the [OOH guide](OOH_ARCHIVE.md) and the [data guide](DATA_SOURCES.md#rebuild-from-public-source-files).

| Stage | Script |
|---:|---|
| 01 | [python/01_prepare_inputs.py](../python/01_prepare_inputs.py) |
| 02 | [python/02_canonical_ooh.py](../python/02_canonical_ooh.py) |
| 03 | [R/03_ooh_risk_sets.R](../R/03_ooh_risk_sets.R) |
| 04 | [R/04_ooh_status.R](../R/04_ooh_status.R) |
| 05 | [R/05_onet_update_audit.R](../R/05_onet_update_audit.R) |
| 06 | [R/06_onet_annual_rca.R](../R/06_onet_annual_rca.R) |
| 07 | [R/07_onet_endpoints.R](../R/07_onet_endpoints.R) |
| 08 | [R/08_onet_adoption.R](../R/08_onet_adoption.R) |
| 09 | [R/09_onet_abandonment.R](../R/09_onet_abandonment.R) |
| 10 | [R/10_onet_wages.R](../R/10_onet_wages.R) |
| 11 | [R/11_onet_status.R](../R/11_onet_status.R) |
| 12 | [R/12_risk_set_accounting.R](../R/12_risk_set_accounting.R) |
| 13 | [python/13_verify_data.py](../python/13_verify_data.py) |
| 14 | [R/14_fit_ooh_models.R](../R/14_fit_ooh_models.R) |
| 15 | [R/15_fit_onet_models.R](../R/15_fit_onet_models.R) |
| 16 | [R/16_status_descriptives.R](../R/16_status_descriptives.R) |
| 17 | [R/17_fit_scaled_models.R](../R/17_fit_scaled_models.R) |
| 18 | [R/18_onet_model_support.R](../R/18_onet_model_support.R) |
| 19 | [R/19_ooh_model_support.R](../R/19_ooh_model_support.R) |
| 20 | [R/20_endpoint_accounting.R](../R/20_endpoint_accounting.R) |
| 21 | [R/21_fitted_endpoints.R](../R/21_fitted_endpoints.R) |
| 22 | [R/22_compress_dyads.R](../R/22_compress_dyads.R) |
| 23 | [python/23_fit_loess.py](../python/23_fit_loess.py) |
| 24 | [python/24_figure_1.py](../python/24_figure_1.py) |
| 25 | [python/25_figure_2.py](../python/25_figure_2.py) |
| 26 | [R/26_calibrate_sii_allocations.R](../R/26_calibrate_sii_allocations.R) |
| 27 | [python/27_bootstrap_sii.py](../python/27_bootstrap_sii.py) |
| 28 | [python/28_profile_renewal.py](../python/28_profile_renewal.py) |
| 29 | [python/29_figure_3.py](../python/29_figure_3.py) |
| 30 | [R/30_main_table.R](../R/30_main_table.R) |
| 31 | [python/31_main_results.py](../python/31_main_results.py) |
| 32 | [R/32_consecutive_measurements.R](../R/32_consecutive_measurements.R) |
| 33 | [R/33_frozen_denominator.R](../R/33_frozen_denominator.R) |
| 34 | [R/34_transition_weights.R](../R/34_transition_weights.R) |
| 35 | [R/35_network_relatedness.R](../R/35_network_relatedness.R) |
| 36 | [R/36_measurement_restrictions.R](../R/36_measurement_restrictions.R) |
| 37 | [R/37_rca_thresholds.R](../R/37_rca_thresholds.R) |
| 38 | [R/38_alternative_status.R](../R/38_alternative_status.R) |
| 39 | [R/39_measurement_cohorts.R](../R/39_measurement_cohorts.R) |
| 40 | [R/40_ooh_coding.R](../R/40_ooh_coding.R) |
| 41 | [R/41_temporal_partitions.R](../R/41_temporal_partitions.R) |
| 42 | [python/42_domain_accounting.py](../python/42_domain_accounting.py) |
| 43 | [R/43_temporal_label_models.R](../R/43_temporal_label_models.R) |
| 44 | [R/44_covariance_repair.R](../R/44_covariance_repair.R) |
| 45 | [R/45_alternative_covariance.R](../R/45_alternative_covariance.R) |
| 46 | [python/46_figure_S1.py](../python/46_figure_S1.py) |
| 47 | [python/47_figure_S2.py](../python/47_figure_S2.py) |
| 48 | [python/48_supplement_results.py](../python/48_supplement_results.py) |

## Output map

| Display | Stages |
|---|---|
| Figure 1 | 16 and 22–24 |
| Figure 2 | 14–19 and 25 |
| Figure 3 and Tables S5–S7 | 21 and 26–31 |
| Table 1 and Tables S1–S4 | 12, 14–17, 30, 31 and 48 |
| Figures S1–S3 | 27, 31, 32, 46 and 47 |
| Tables S8–S15 | 33–40 and 48 |
| Tables S16–S17 and variance checks | 41–45 and 48 |

Slopes in publication units use the fixed within-dataset 0–100 status scale. The standalone wage, education, and prestige sensitivities retain their standardized units.
The SII bootstrap uses seeds 20261207 for O*NET and 20261307 for OOH. Each draw uses the same entities across scenarios. The temporal domain maps use the first Louvain run with seed 20261013.
