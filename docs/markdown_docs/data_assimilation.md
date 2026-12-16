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
| `platform.da_const_dir` | | DA constants not yet in IAL-data: the screening `errgrib.*` files and the `<domain>/stabal96.*` B-matrix |
| `platform.ial_config_dir` | | Checkout of [IAL-config](https://github.com/ACCORD-NWP/IAL-config): `analyse.isba` (Canari) and `namelist/arpege/4dvarfr/namelistiasi314` (OopsVar `iasichannels`) |
| `platform.varbc_init_dir` | | `VARBC.cycle_<HH>` files used by OopsVar when the previous day has no VarBC (`<dadir>/upper_air/oopsvar`) |
| `platform.bator_dir` | `@STATIC_DATA@/BATOR` | BATOR static data, previously `platform.da_const_dir` |
| `platform.rttov_coefdir` | `@STATIC_DATA@/rtcoef/rttov/` on ATOS | RTTOV coefficients for OopsVar |

The other static inputs of Canari and OopsVar (RRTM files, AMV and scatterometer constants, IASI and CrIS error correlations, the monthly AMSU and the SEVIRI emissivity atlases, the infrared emissivity atlas) are read from IAL-data under `@STATIC_DATA@` (`rrtm/bin`, `observations/...`), see `tactus/data/input/CY50t2/{canari,oopsvar}.json`.

The observations are set by the provider:

| Parameter | Description |
|---|---|
| `da.obs_provider` | `LACE`, `UWC`, `RMI`, `MF` or `MARS` |
| `da.providers.<provider>.obstypes.<obs type>` | File names (`candidates`) and `format` of each observation type |

Each chain, `da.surface` and `da.upper_air`, has its own observation settings:

| Parameter | Default (surface, upper air) | Description |
|---|---|---|
| `odbconverter` | `"Obsconvert"` | Binary used by ObsIngestion to convert the observations to ODB: `Obsconvert` or `Bator` (`<name>.x`) |
| `obs_types` | `["synop"]`, all upper-air types | Observation types of the chain, one ObsIngestion task each |
| `bator_window_len` | `"PT3H"` | Length of the observation window |
| `bator_window_shift` | `"-PT90M"` | Start of the window relative to the basetime: the window is `[basetime + shift, basetime + shift + len]`, used by ObsPrep to select the files and by OdbMerge (`ficdate`) |
| `bator_slot_len` | `"PT0H"` | Length of the time slots in the window (`BATOR_SLOT_LEN`), `PT0H` for a single slot |
| `bator_nbslot` | `1` | Number of time slots in the window (`BATOR_NBSLOT`) |
| `nbpool` | `16`, `128` | Number of ODB pools written by OdbMerge (`shuffle`), and the default `ODB_IO_GRPSIZE` |

The ODB I/O can also be set with `da.odb_io_method` (default `4`), `da.odb_io_filesize` (MB, default `128`) and `da.odb_io_grpsize` (default `nbpool`).

## Running
`modifications/da_oi_3dvar_test.toml` runs a cold start and one cycle with surface OI and 3D-Var:

```bash
tactus case ?tactus/data/config_files/configurations/cy50t2_arome \
            ?tactus/data/config_files/modifications/da_oi_3dvar_test.toml \
            --case-name da_test --start-suite
```

For the surface OI only, add `da.upper_air.active = false`. To use your own data, set the `[platform]` paths above in your configuration.
