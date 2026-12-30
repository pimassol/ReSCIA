# FL525: ReSCIA versus CONCORD/SCIA, frozen input of 30 December 2026

This is the six-partition experiment used by the updated ReSCIA manuscript.
The comparator is the completed native CONCORD/SCIA run of 29 December 2026;
its executables are not rerun by this driver. These are the same frozen inputs
used for the SSPICE comparisons. This experiment is maintained in **ReSCIA**.

| Measure | ReSCIA 0.7.3 | CONCORD/SCIA |
| --- | ---: | ---: |
| Input records | 30,000 | 30,000 |
| Initially valid | 19,500 | 19,500 |
| Initially invalid | 10,500 | 10,500 |
| Restored | 10,500 | 10,500 |
| Unresolved / regressions | 0 / 0 | 0 / 0 |
| Original response cells changed | 41,409 | 41,891 |
| Response variables compared | 71 | 71 |
| Auxiliary cells changed | 9,480 | 9,333 |

The synthetic reference is fully valid. Controlled blanking changes 44,176
response cells in 10,500 records. The reference is used only for validation,
never as a correction target or donor pool. MD5 identity checks are in
`INPUT_HASHES.csv` and `data/input_manifest.csv`.

- [Original valid reference](data/FL525_30000_riferimento_SSPICE.csv)
- [Common corrupted input](data/FL525_30000.csv)
- [Native fixed-width input and metadata](input_SCIA)
- [Frozen SCIA output and timings](baseline_SCIA)
- [Complete Windows ReSCIA output](runs/RESTART_20261230_111253_82528)
- [Independent audit](runs/RESTART_20261230_111253_82528/INDEPENDENT_VALIDATION.json)
- [Original received Windows archive](archive/RISULTATI_RESCIA_CONCORD_20261230_111540.zip)
- [Updated manuscript](../../paper/ReSCIA_paper.tex)

## Reproduce

From this directory in R:

```r
source("AVVIA_RESCIA_CONFRONTO.R")
```

The launcher starts a separate R process, installs the pinned ReSCIA 0.7.3
source into a project library, checks the frozen inputs and creates a new run.
Windows needs Rtools matching the R version. Localization uses six PSOCK
workers registered with doParallel. Each partition has one ordered imputation
call with shared donor state. New run directories do not overwrite the archived
Windows run. Final results and diagnostics are automatically zipped.

The six partitions and fixed contexts are identical to the native comparison.
P02 derives its complete FH set on the guarded union of all five contexts
admitted by P01 metadata, with exact mutual inclusion checked before editing.
Local optimality is conditional on incoming fixed fields; it does not certify
the sum as the global minimum over 71 original responses.

To audit the archived outputs without R or ReSCIA:

```sh
python VERIFICA_INDIPENDENTE.py --root . --run runs/RESTART_20261230_111253_82528
```

The independent verifier reconstructs all 75 domains and 657 edits from the
physical SCIA files, validates the reference and both final outputs, checks
identifiers, 71-response costs and recalculated auxiliaries, and compares
record-level diagnostics. All data are synthetic.

## Timing scopes

The paper uses the Windows run, R 4.4.3 and ReSCIA 0.7.3. ReSCIA records
2.86 s for derivation, 1.65 s for P02 equivalence, 19.66 s for localization
and 55.72 s for imputation. Its pipeline including preflight is 127.00 s;
final verification/export/comparison adds 23.69 s. Native SCIA records
3.43 s for DERIVAZ, 12.20 s for GENIMP including localization and 47.11 s
for its native processing phases. Measurement boundaries differ; these rows
are not an aligned speed benchmark. Complete timings are retained per phase.

## Italiano

Lanciare `source("AVVIA_RESCIA_CONFRONTO.R")` da questa cartella. I risultati
usati nel paper sono esclusivamente quelli del run Windows identificato sopra.
Il riferimento corretto e il dataset con violazioni sono gli stessi degli
esperimenti SSPICE. Nessun aggiornamento del repository SSPICE-comparisons
e' richiesto per questo confronto.
