# Verification record

The package was tested on Linux with R 4.5.2, data.table 1.18.4,
fixest 0.14.1, igraph 2.3.3, Python 3.13, NumPy, pandas and Matplotlib.
The Conda environment passed the script and dependency checks.

| Numbered stages | Test |
|---|---|
| 01–13 | Fresh run through the root launcher. All four risk-set counts matched the manuscript. An incomplete set of input files was rejected before staging. |
| 14, 16, 18–25 | The OOH fits were reestimated on the full sample. The primary O*NET estimates used for full-sample downstream tests came from the archived run. The fitted curves, endpoint allocations, compressed dyads and figures were regenerated. All 5,760 plotted grid coordinates and fitted values matched their reference. |
| 15 and 17 | Fresh O*NET native and 0–100 fits on a reduced empirical risk set with 821,720 adoption and 718,592 abandonment rows. Stage 17 was also run with the full OOH risk sets. |
| 26–32, 37, 40–42, 46–48 | Tested on the full measurement and endpoint samples, or with the full archived upstream model and sensitivity outputs for export. |
| 33–36, 38–39, 43–45 | Exercised with a reduced O*NET sample and, where applicable, full OOH inputs. |

In these tests, regenerated coefficients and standard errors matched the
reported values within an absolute or relative tolerance of 0.00001, and the
SII, paired intervals and Shapley results within 0.0001 percentage points.
The repository no longer stores those reference values. The runner now checks
only that outputs are complete: non-empty risk sets, converged models, finite
estimates and intervals, valid figures and every SI table.

All 48 numbered stages completed across the tests described above. A single uninterrupted
execution that freshly reestimates every specification on the full O*NET
sample remains to be verified.

## Source acquisition

| Optional scripts | Test |
|---|---|
| OOH 01–03 | Verified the SHA-256 hashes of 563 locally available original captures from the 4,931-entry manifest. The R scraper reparsed all 563. Its 4,503 tab records and 43,017 table cells matched the corresponding deposited content. All 563 Python page-status rows and 2,917 extracted label–description pairs matched their deposited counterparts. The five original parser tests also passed. |
| O*NET 04–05 | Verified and unpacked all 51 locally cached source ZIPs. Rebuilt 544,775 dated Importance ratings and the 161-element vocabulary. Both matched the deposited data exactly. |

Live checks downloaded an O*NET release and a recorded OOH capture with
matching SHA-256 checksums. A separate one-profile OOH trial rediscovered the
2015 A–Z inventory, selected an archived page, and parsed it.
