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
The defaults are in `include/da.toml` and `config.toml`. The parameters added for the assimilation are:

| Parameter | Default | Description |
|---|---|---|
| `suite_control.do_assimilation` | `false` | Adds the `Assimilation` family to each cycle |
| `da.surface.active`, `da.upper_air.active` | `true`, `false` | Run the surface OI (Canari, BlendSur) and the 3D-Var (OopsVar) |
| `da.bgcycle` | | Cold-start cycle, e.g. `"2025-02-09T00:00:00Z"`: the `Assimilation` family is skipped, and OopsVar may run without VarBC |
| `da.use_analysis` | `true` | The forecast starts from the analysis of the cycle; with `false`, from the first guess |
| `da.surface.canari_halo` | `false` | Lets BATOR also select observations outside the domain for CANARI (`LVAR=.F.`). Keep `false`: CANARI aborts on them (`IWRONG1 NE 0` in `MKGLOBSTAB_MODEL`) |
| `da.surface.bator_canzone` | `1500` | Distance (km) outside the domain up to which BATOR selects observations for CANARI (`Z_CANZONE`), only with `canari_halo = true` |
| `da.upper_air.bator_redzone` | `50` | BATOR `REDZONE` (km), the zone along the domain boundary where observations are rejected, for both chains |
| `system.dadir` | `@CASEDIR@/da/@DOMAIN@/@ARCHIVE_TIMESTAMP@/@MEMBER_STR@` | DA work and output directory, replaces `da.scratch`: `<dadir>/<surface or upper_air>/{odbmerge,canari,oopsvar}` |
| `platform.obs_dir` | | Observation files |
| `platform.da_const_dir` | | Constants for Canari and OopsVar: `POLYNOMES_ISBA`, error statistics, `<domain>/stabal96.*` B-matrix, `ir_atlas/` |
| `platform.varbc_init_dir` | | `VARBC.cycle_<HH>` files used by OopsVar when the previous day has no VarBC (`<dadir>/upper_air/oopsvar`) |
| `platform.bator_dir` | `@STATIC_DATA@/BATOR` | BATOR static data, previously `platform.da_const_dir` |
| `platform.rttov_coefdir` | | RTTOV coefficients for OopsVar |

The observations are set by the provider:

| Parameter | Description |
|---|---|
| `da.obs_provider` | `LACE`, `UWC`, `RMI`, `MF` or `MARS` |
| `da.providers.<provider>.obstypes.<obs type>` | File names (`candidates`) and `format` of each observation type |
| `da.surface.obs_types`, `da.upper_air.obs_types` | Observation types of each chain |
| `da.<chain>.bator_window_len`, `bator_window_shift`, `bator_slot_len`, `bator_nbslot`, `nbpool` | Observation window and ODB settings |

## Running
`modifications/da_oi_3dvar_test.toml` runs a cold start and one cycle with surface OI and 3D-Var:

```bash
tactus case ?tactus/data/config_files/configurations/cy50t2_arome \
            ?tactus/data/config_files/modifications/da_oi_3dvar_test.toml \
            --case-name da_test --start-suite
```

For the surface OI only, add `da.upper_air.active = false`. To use your own data, set the `[platform]` paths above in your configuration.
