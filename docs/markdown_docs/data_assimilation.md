# Data assimilation

```{warning}
The data assimilation is experimental. It has been tested on Atos with CY50t2 AROME only, and it uses its own binaries and static data, which are set in the experiment configuration.
```

## Suite
With `suite_control.do_assimilation = true`, an `Assimilation` family runs in each cycle before the `Forecast`:

```
Assimilation              skipped on da.bgcycle
├── Surface               da.surface.active
│   ├── Observations      ObsPrep → <obs type>/ObsIngestion → OdbMerge
│   ├── Canari            surface OI
│   └── BlendSur
└── UpperAir              da.upper_air.active
    ├── Observations      ObsPrep → <obs type>/ObsIngestion → OdbMerge
    └── OopsVar           3D-Var, after BlendSur
```

- `ObsPrep` collects the observation files of the cycle from `platform.obs_dir`, `ObsIngestion` converts them to ODB per observation type and `OdbMerge` merges them.
- `da.bgcycle` is the cold-start cycle, e.g. `"2025-02-09T00:00:00Z"`. The `Assimilation` family is skipped for it, so the forecast starts from the first guess, and `OopsVar` may run without VarBC.
- With `da.use_analysis = false`, the forecast starts from the first guess even when the assimilation runs.

The observations alone can be processed with the `ObsprocSuiteDefinition` suite, see `modifications/obsproc.toml`.

## Configuration
The defaults are in `include/da.toml`:

| Setting | Description |
|---|---|
| `da.obs_provider` | Observation provider: `LACE`, `UWC`, `RMI`, `MF` or `MARS`. Its file names and formats are under `da.providers.<provider>.obstypes`. |
| `da.surface.obs_types`, `da.upper_air.obs_types` | Observation types of each chain |
| `da.<stream>.bator_*`, `nbpool` | Observation window and ODB settings |
| `da.surface.canari_halo` | Keep `false`: with `true`, observations outside the domain abort CANARI (`IWRONG1 NE 0` in `MKGLOBSTAB_MODEL`). |

The data are set in `[platform]`:

| Setting | Description |
|---|---|
| `obs_dir` | Observation files |
| `da_const_dir` | Constants for Canari and OopsVar: `POLYNOMES_ISBA`, error statistics, `<domain>/stabal96.*` B-matrix, `ir_atlas/` |
| `varbc_init_dir` | `VARBC.cycle_<HH>` files used by OopsVar when the previous day has no VarBC |
| `rttov_coefdir` | RTTOV coefficients |

The DA work files are written to `system.dadir`.

## Running
`modifications/da_oi_3dvar_test.toml` runs a cold start and one cycle with surface OI and 3D-Var:

```bash
tactus case ?tactus/data/config_files/configurations/cy50t2_arome \
            ?tactus/data/config_files/modifications/da_oi_3dvar_test.toml \
            --case-name da_test --start-suite
```

For the surface OI only, add `da.upper_air.active = false`. To use your own data, set the `[platform]` paths above in your configuration.
