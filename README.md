# openmalariapexa

Runs **OpenMalaria**, an individual-based simulator of *Plasmodium
falciparum* malaria epidemiology and control, on UBC ModelsCloud. It is a
policy model: it simulates a human population, mosquito transmission, case
management and interventions such as bed nets, indoor residual spraying,
mass drug administration and vaccines. It reports survey outputs such as
infections, clinical and severe episodes, deaths and EIR.

- Engine: OpenMalaria schema-49.0 (commit `2d76fff`), the project's own
  Ubuntu 24.04 x86-64 release build, run unchanged.
  <https://github.com/OpenMalaria-Org/openmalaria>
- Models: Smith T, et al. Mathematical modeling of the impact of malaria
  vaccines on the clinical epidemiology and natural history of
  *Plasmodium falciparum* malaria: overview. *Am J Trop Med Hyg.*
  2006;75(2 Suppl):1–10.
  [doi:10.4269/ajtmh.2006.75.2_suppl.0750001](https://doi.org/10.4269/ajtmh.2006.75.2_suppl.0750001)
- Base model calibration and model variants: Smith T, et al. Ensemble
  modeling of the likely public health impact of a pre-erythrocytic malaria
  vaccine. *PLoS Med.* 2012;9(1):e1001157.
  [doi:10.1371/journal.pmed.1001157](https://doi.org/10.1371/journal.pmed.1001157)

## The engine

This package does not reimplement OpenMalaria. On first use it downloads
the files below into `/tmp/openmalariapexa/schema-49.0` and checks each one
against a pinned SHA-256. Later calls reuse that folder.

| File | Source | SHA-256 checked against |
|---|---|---|
| `openMalaria-ubuntu-24.04.tar.gz` (binary, schema, `densities.csv`, `autoRegressionParameters.csv`) | GitHub release schema-49.0 | GitHub's asset digest |
| `libgsl27_2.7.1+dfsg-6ubuntu2_amd64.deb` | Ubuntu 24.04 (noble) | Launchpad's published record |
| `libgslcblas0_2.7.1+dfsg-6ubuntu2_amd64.deb` | Ubuntu 24.04 (noble) | Launchpad's published record |
| `libxerces-c3.2t64_3.2.4+debian-1.2ubuntu2_amd64.deb` | Ubuntu 24.04 (noble) | Launchpad's published record |

The release build needs GSL and Xerces-C, which the ModelsCloud executor
lacks, and the executor has no root access. So the two libraries are
unpacked from the Ubuntu packages in R and loaded with `LD_LIBRARY_PATH`.
The executor also refuses a second level of child processes (fork fails
with EAGAIN), so the engine runs as one child process and `dpkg-deb` is not
used.

## Scenarios

| `scenario` | Source | Description |
|---|---|---|
| `example` (default) | release `example_scenario.xml` | Built-in calibrated `base` model. Ifakara demography with 2,000 people; Namawala entomology scaled to an annual EIR of 20; a generic vector intervention (GVI) at 70% coverage from 2005-01-01; surveys every 5 days from 2000 to 2020 |
| `no_interventions` | `test/scenarioNoInterv.xml` | Baseline with no interventions; Ifakara demography with 100 people; quarterly surveys over 20 years |
| `irs` | `test/scenarioIRS30.xml` | Rachuonyo demography with 979 people. IRS rises in steps from 5.8% to 69.3% coverage; nets for infants; MDA to a sub-population |
| `itns` | `test/scenario2ITNs.xml` | As `irs`, with a second ITN type at 50% coverage |
| `base_model_gvi` | `test/scenarioModelNameNoOverrides.xml` | The example scenario with 10 people |

The four test scenarios are OpenMalaria's own regression tests. They check
the engine; they are not calibrated to a real setting. They use the base
model's parameter values, except parameter 16 (0.05 instead of 1.0).

You can also send your own schema-49 scenario as `scenario_xml`. Every file's
source and SHA-256 is in `inst/extdata/upstream_files.csv`. The script that
fetched them is `data-raw/fetch_upstream.R`.

## Inputs

| Field | Meaning |
|---|---|
| `action` | `run` (default), `validate`, `scenarios`, or `measures` |
| `scenario` | A bundled scenario; default `example` |
| `scenario_xml` | A complete schema-49 scenario as one string (at most 2 MB); it replaces `scenario` |
| `seed` | Sets `computationParameters/@iseed` |
| `pop_size` | Sets `demography/@popSize` (at most 100,000) |
| `annual_eir` | Sets `entomology/@scaledAnnualEIR` |
| `remove_interventions` | `true` replaces `<interventions>` with an empty block, to give a counterfactual. Case management is kept |
| `output` | `totals` (default): the sum over groups and surveys, and the mean per survey. `by_survey`: one row per survey. `full`: every engine row, at most 50,000 |
| `measures` | Survey measure names or codes to keep (e.g. `nUncomp`, `nSevere`, `nPatent`) |
| `surveys` | The first and last survey number to keep |
| `timeout_seconds` | Engine time limit, default 1,800 |

Each override edits one attribute and leaves the rest of the scenario
unchanged. Scenarios with a DOCTYPE or ENTITY declaration are refused.

## Validation

`action = "validate"` (`openmalaria_validate()`) does two things:
- It runs the four test scenarios unchanged, with their fixed seeds. It
  compares `output.txt` and `ctsout.txt` with the expected outputs in the
  repository at the same tag (`test/expected/`), using the repository's own
  rule: values agree when the relative or absolute difference is below 1e-6
  (`util/compareOutput.py`, `util/compareCtsout.py`).
- It reruns the baseline with seed 2 to show that the seed changes the
  result.

The comparison logic has local tests: a file against itself, a 5e-7
relative change (passes), a 1e-3 change (fails), and missing rows (fail).

### Results on ModelsCloud

Service `/resplab/openmalariapexa`, 3 Dec 2026 (commit 45f97ab):

- `action = "validate"`: no_interventions, irs, itns and base_model_gvi each
  gave an output file (and ctsout file, where the repository has one)
  byte-identical to `test/expected/`. With seed 2, 5,418 of 18,225 baseline
  rows changed.
- The release example (seed 1), surveys 367–1460 (from the 2005 GVI
  deployment), with and without its interventions:

  | Measure | With | Without |
  |---|---|---|
  | nUncomp | 34,949 | 34,418 |
  | nSevere | 337 | 378 |
  | nIndDeaths | 43 | 54 |
  | nDirDeaths | 24 | 35 |
  | simulatedEIR | 228.6 | 302.1 |

Each run starts the engine as one extra process. The executor limits its job
user to 500 processes shared across all service containers, so when the host
is busy a run can fail with "The engine could not be started"; trying again
later may work.

## Running

```r
openmalaria_run("example", seed = 1)                 # totals per measure
openmalaria_run("example", remove_interventions = TRUE)
openmalaria_run(scenario_xml = my_xml, output = "by_survey", measures = c("nUncomp", "nSevere"))
openmalaria_validate()
```

The engine runs only on Linux x86-64; elsewhere `openmalaria_engine()`
stops with a message. Local tests cover scenario editing, output parsing and
the comparison logic. Set `OPENMALARIAPEXA_ENGINE_TESTS=true` on Linux to
also run the engine test.

## Licence

GPL (>= 2). OpenMalaria is GPL-2.0-or-later (© Swiss Tropical and Public
Health Institute, Liverpool School of Tropical Medicine, University of Basel,
The Kids Research Institute Australia). The bundled scenarios and expected
outputs come from the OpenMalaria repository and release under the same
licence. GSL is GPL-3.0-or-later and Xerces-C is Apache-2.0; both are
downloaded when the package is installed (or, failing that, at run time)
and are not in this repository.
