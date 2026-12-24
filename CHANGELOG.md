# Changelog

We constantly update and upgrade ELMFIRE based on user feedback and new cases / requirements.

We want to expand the list of errors that can be caught early in the simulation.

Please create issues with your errors, requests or observations so they can be worked on for the next release.

## ELMFIRE 1.2

### Added
- **`DUMP_MIDFLAME_WINDSPEED` (`&OUTPUTS`)**: Added an option to output the midflame windspeed at each cell (in ft/min, without any limits applied).
- Added an acreage measure in the output line of the level set mode.
- **`CASE_SCHEDULING` (`&SIMULATOR`)**: chooses how ensemble members are shared out across MPI ranks. `'WINDOWED'` (default) runs lockstep rounds of one case per rank that share a sliding weather window, minimizing the RAM requirements of a run (ideal for large landscapes or large multiband weather rasters). `'DYNAMIC'` has rank 0 hand the next case to whichever rank finishes first, so ranks never wait for each other (ideal for running large numbers of monte carlo cases). `'AUTO'` uses `'DYNAMIC'` when possible. `'DYNAMIC'` needs all weather bands in memory (see `WX_BANDS_KEPT_IN_MEM`) and is not available with CSV ignitions and `ONLY_READ_NEEDED_WX_BANDS`; in those cases ELMFIRE warns and falls back to `'WINDOWED'`.

### Changed
- **Reproducible ensemble members**: each case now reseeds the random number generator from the seed base and its case number, so a case gives the same fire whatever the number of ranks, the scheduling mode, or the case that ran before it on the same rank. The seed base is printed at startup; to replay a run made with `RANDOMIZE_RANDOM_SEED = .TRUE.`, set `SEED` to that value and `RANDOMIZE_RANDOM_SEED = .FALSE.`. Results for a given `SEED` differ from earlier builds.
- **Stalled-fire stop**: a case now stops early only if the fire front (PHI) changes by less than 0.001 over at least 6 hours of simulated time with no embers in flight. The old check compared consecutive timesteps and stopped fires that were slow but still spreading, so some fires now run longer. A case is also no longer stopped for having too few tagged nodes while ignitions are still pending.
- `DEAD_MC_IN_PERCENT` (`&INPUTS`) is now honoured in CFFDRS runs; it was previously forced to `.FALSE.`. CFFDRS input files with dead fuel moisture stored as fractions must now set `DEAD_MC_IN_PERCENT = .FALSE.` (the bundled FBP verification cases already do).
- `SPATIAL_PERTURBATION` and `TEMPORAL_PERTURBATION` (`&MONTE_CARLO`) now default to `'GLOBAL'` and `'STATIC'`, the only options that are implemented, so they no longer have to be set for each perturbed raster. `'PIXEL'` and `'DYNAMIC'` were accepted before but never implemented, and they scrambled the Monte Carlo coefficients; they now stop the run with an error.
- `CALCULATE_TIMES_BURNED` no longer requires `DUMP_BINARY_OUTPUTS`, and `USE_EMBER_COUNT_BINS` no longer requires `CALCULATE_TIMES_BURNED`.
- CFFDRS runs no longer read or store 10-h and 100-h moisture. `M10_FILENAME` and `M100_FILENAME` are ignored, as before, but ELMFIRE no longer reads the M1 file three times to fill them, and the weather in memory takes two fewer full rasters. Results are unchanged. Because the smoke model needs 10-h moisture, `ENABLE_SMOKE_OUTPUTS` now stops a CFFDRS run at start-up with an error.

### Removed
- Removed `NEMBERS_MIN_LO` and `NEMBERS_MIN_HI` (`&SPOTTING`), as they were never used in the code.

### Fixed
- Fixed an omission with the input geotiff file parsing. If `USE_BSQ_XML_HEADER` was set to `FALSE`, ELMFIRE would never actually convert the .tif files to .bsq (plus sidecars). The conversion is now added. 
- Fixed a bug with using barriers with multiple cores (thanks tsaltiel).
- Fixed a bug with extended attack when the wildfire spread rate was too slow (thanks tsaltiel).
- Fixed a bug with the suppression model where old parts of the code were ported over without pointer conversion (thanks tsaltiel).
- Fixed a bug with the area growth suppression model which caused slow-burning fires to produce underpredicted containment progress. 
- Added a print statement to catch when fuel exists in the landscape that is not present in the fuel model csv file. We should add a more robust check earlier in the code in the future.
- Fixed a bug in the firebrand submodule where sometimes an out-of-bounds value was parsed in an inverse error function causing an error. The value is now hard-bounded (thanks jasonmamy)
- Fixed a bug with initialising a simulation with a pre-burnt phi field instead of ignition points. 
- Fixed an issue with the suppression validation case. 
- Fixed a bug in makeBarrierFile.py which would use OSM river data instead of GRWL.
- Fixed a bug where the weather lagged by up to one hour and was then extrapolated past the input values. For example, with wind rising from 10 to 20 mph between hours 2 and 3, ELMFIRE used 10 mph at 2.5 h and 25 mph at 3.5 h. This affects wind, fuel moisture, and the CFFDRS BUI and curing bands, so results change for any run with time-varying weather.
- Fixed a bug where the threshold interface model (`INTERFACE_MODEL_TYPE = 2`) never ran. Its switch was accidentally replaced during the `DEBUG_LEVEL` to `FEEDBACK_LEVEL` change, so in ELMFIRE 1.1 the setting was read but ignored. The WU-E threshold verification case (CASE46_WUT) now passes all seven variants.
- Fixed a bug where a fire's result depended on the number of MPI ranks or on the fire run before it on the same rank. Random ignition points differed between 1–2 ranks and 3 or more, flux-limiter face values carried over between cells and fires, and embers landing on the domain edge left cells burned for the next fire. Results shift slightly (tutorial 1 burns 9,820.7 acres instead of 9,822.9).
- Fixed a random startup crash, or a silently corrupted input raster, when two inputs point at the same file (for example `IGNITION_MASK_FILENAME` set to the same file as `ADJ_FILENAME`). Several ranks converted the same GeoTIFF at once and could read each other's partly written copy. All inputs that share a file are now read on one rank.
- Fixed the times burned, flame length and ember count statistics: the fires run by rank 0 were not counted, ignition cells and starting perimeters were left out (they are now also stored in `toa_*.bin`), and hourly burn counts could be written outside their array for fixed and CSV ignitions.
- Fixed initial attack containment recording the stop time relative to the starting weather band. For fires starting after the first band, `fire_size_stats.csv` reported a stop time before ignition and the final outputs were labelled with that time.
- Final outputs are now labelled with the time the case actually stopped (maximum runtime, stalled fire, containment) instead of the time the simulation loop ended.
- Fixed the ignition checks: the northern bounds check for point and line ignitions, `ALLOW_NONBURNABLE_PIXEL_IGNITION` being ignored by the input check, and PHI > 0 instead of PHI < 0 being treated as an ignition source.
- Fixed `DUMP_CFFDRS_DEBUG` writing empty headers and all-zero rasters in Rothermel runs; the CFFDRS debug rasters are now written only in CFFDRS runs.
- Fixed ember burnout (`EMBER_CONSUMPTION`) reading the wind from the wrong hour; it now uses the wind already selected for the current step.
- Fixed `elmfire_post` crashing when a percentile pick landed on a case with no binary output file; such cases are now treated as unburned.
- Fixed the `examples/monte_carlo` input file, which no longer ran because it set `FEEDBACK_LEVEL` to a word instead of a number.
- A run whose in-memory weather stack holds more than 2³¹−1 values (weather columns × rows × bands kept in memory) now stops at start-up with an error that gives the largest number of bands that fits. Before, it aborted with an unexplained `MPI_ERR_SIZE`. Lowering `WX_BANDS_KEPT_IN_MEM` to that number lets the run read its weather in windows.

### Developer / Internal
These changes are implementation details with no direct user-facing input or behavior change; they are listed for developers working on the source.

- Moved subroutines out of `elmfire.f90` into their modules.
- Both case-scheduling modes now run each case through `RUN_CASE` and collect results with `SEND_CASE_RESULTS` / `RECEIVE_CASE_RESULTS`. A rank with no case in the last `'WINDOWED'` round makes a "virtual run" so it still joins the collective weather reloads.
- Removed an unmatched MPI message (tag 1234) from the `'WINDOWED'` scheduler.
- `SHARE_IO_RANK_FOR_SAME_FILE` (`elmfire_io.f90`) gives every input slot that names the same file one I/O rank. When adding a new raster input to `SETUP_PARALLEL_IO`, add its filename there too.


## ELMFIRE 1.1

> Starting with this release, ELMFIRE uses semantic version numbers. Earlier builds were identified only by their compile date, which made it hard to reference or reproduce a specific version. This changelog covers all changes between ELMFIRE 1.1 and the original code this repository was forked from.

### Added
- **`POINT_WIND_TO_CENTER` (`&MONTE_CARLO`)**: When using random ignitions, always change the wind direction to drive the fire from the ignition point towards the center of the domain. 
- **`DUMP_EVERY_STEP` (`&OUTPUTS`)**: writes transient outputs at every computation timestep.
- **Transient dump manifest**: dump-index filenames for transient rasters, plus a `dump_times_<case>.csv` manifest recording each dump index, its exact output time, and whether the dump is final.
- **`FEEDBACK_LEVEL` (`&SIMULATOR`)**: controls the verbosity of runtime feedback, with the options 0 to 3. This replaces the previous numeric `DEBUG_LEVEL` (see Removed).
- **Modular spotting model**: spotting is now broken into independent components through new switches — `GENERATION_MODEL` (`'RANDOM'`, `'PER-AREA'`, `'PER-MW'`), `SPOTTING_DISTANCE_MODEL` (`'UNIFORM'`, `'LOGNORMAL'`, `'EMPIRICAL'`), `ACCUMULATION_MODEL` (`'LAGRANGIAN'`, `'EULERIAN'`), and `IGNITION_MODEL` (`'DIRECT'`, `'SIMPLE'`, `'PHYSICAL'`). These replace the older boolean switches (see Removed and Superseded). The guide details which combinations are valid or invalid.
- **Line ignitions**: specify a line ignition through its start/end coordinates and a time using `X_LINE_IGN_START(:)`, `Y_LINE_IGN_START(:)`, `X_LINE_IGN_END(:)`, `Y_LINE_IGN_END(:)`, and `T_LINE_IGN(:)`. For example, `T_LINE_IGN(1)` applies to the line between (`X_LINE_IGN_START(1)`, `Y_LINE_IGN_START(1)`) and (`X_LINE_IGN_END(1)`, `Y_LINE_IGN_END(1)`). `NUM_IGNITIONS` does not need to be set when line ignitions are used.
- **WU-E transient output switches (`&OUTPUTS`)**: `DUMP_TRANSIENT_DFC` (direct flame contact heat flux), `DUMP_TRANSIENT_RAD` (radiant heat flux), and `DUMP_FUEL_CONSUMPTION` (remaining fuel-load diagnostics). (`DUMP_HRR_TRANSIENT` already existed and was corrected — see Fixed.)
- **`BANDTHICKNESS_WUI` (`&WUI`)**: limits the neighborhood used for WU-E tagging and heat-flux updates. Default is 5 cells. This should be revised in the future with a resolution-independent criterion (e.g. 100 m).
- **`CRITICL_HF_WUI` (`&WUI`)**: critical heat-flux threshold for sustaining structure burning. Default is 0.
- **`DUMP_EMBER_FLUX_TRANSIENT` (`&OUTPUTS`)**: transient ember-flux output in the Lagrangian accumulation path, consistent with the Eulerian path.
- **`HRR_ELLIPSE_ADJ` (`&WUI`)**: tunable parameter that scales the effective semi-major and semi-minor axes of the fire ellipse used in building fire spread, accounting for non-uniform heat distribution within the ellipse. Default is 0.5; it can be calibrated for improved accuracy.
- **More examples**: additional examples have been added to the new `examples/` folder.
- **Verification scripts**: in addition to the existing verification scripts, a new set of verification cases has been added (described in detail in the guide). Cases can be run automatically by copying the `TEMPLATE` folder, renaming it, and running each case within.
- **Automated validation**: a new pipeline, [WildfireAV](https://github.com/nick-cloudfire/WildfireAV), generates historic validation cases automatically and validates fire spread models at large scale. It is designed to work with any wildfire spread model. The Validation section of the guide outlines the results of the study; a forthcoming paper compares ELMFIRE and FARSITE validation statistics, which were shown to have near-matching overall similarity coefficients.
- **Rolling memory buffer**: large simulations (big domains, long run times) previously required large amounts of RAM. ELMFIRE now keeps only part of the data in memory at a time, reducing RAM usage by up to 80% with a runtime penalty of 5–20%. See `WX_BANDS_KEPT_IN_MEM` in the `&SIMULATOR` namelist.
- **Barrier breaching**: ELMFIRE can now model the effect of fire spread barriers such as fuel breaks, roads, and rivers. Set `USE_BARRIERS = .TRUE.` in `&INPUTS` and point `BARRIER_FILENAME` at a barrier GeoTIFF, where each barrier cell holds the barrier's width value. See the examples folder for details.
- **CFFDRS implementation**: to extend ELMFIRE into Canada, the CFFDRS (FBP) model has been added — head ROS for the FBP fuels, the build-up effect, and the CFFDRS crown involvement algorithm. Set `SURFACE_SPREAD_MODEL = "CFFDRS"`, `START_DC` (starting Drought Code), and `START_DMC` (starting Duff Moisture Code) in `&INPUTS`. Twenty verification cases from the 2009 FBP model updates are included, with automated scripts to run them and compare against the reference solutions. The Dogrib fire is included under Validation to compare the ELMFIRE CFFDRS implementation against the Prometheus/WISE reference case (the standard CFFDRS fire spread model).
- **Additional `&OUTPUTS` options**: `DUMP_CRITICAL_FLIN` (critical fireline intensity for canopy fire ignition), `DUMP_EMITIMES` (creates the `emitimes.txt` file required for a HYSPLIT smoke simulation), `DUMP_SPREAD_DIRECTION` (primary fire spread direction in degrees), `SPREAD_RATE_IN_M` (converts ROS output from feet per minute to meters per minute), and `DUMP_CFFDRS_DEBUG` (CFFDRS diagnostics).
- **Raster perturbation distributions (`&MONTE_CARLO`)**: each perturbed raster can now draw its Monte Carlo offset from a `PDF_TYPE` of `'UNIFORM'`, `'GAUSSIAN'`, or `'LOGNORMAL'`. `'UNIFORM'` uses `PDF_LOWER_LIMIT`/`PDF_UPPER_LIMIT` as before; `'GAUSSIAN'` and `'LOGNORMAL'` use the new `PDF_MEAN`/`PDF_SIGMA` parameters.
- **Input file checking**: input validation now runs at the start of a simulation. The run stops if too few files are specified, if required input parameters are unset, or if input rasters have mismatching size / extent / band count or a non-meter CRS, among other checks.
- **`LANDSCAPE_FILENAME` (`&INPUTS`)**: a single multiband "landscape" GeoTIFF can now supply all topography/fuel layers in place of the individual rasters. Bands are read in order: 1 = elevation (DEM), 2 = slope, 3 = aspect, 4 = fuel model, 5 = canopy cover, 6 = canopy height, 7 = canopy base height, 8 = canopy bulk density. When set, the per-layer `*_FILENAME` keys are ignored and the computational domain is taken from the landscape file. Weather, adjustment-factor, phi and barrier rasters remain separate.
- **Single version source (`VERSION` file)**: a repo-root `VERSION` file is now the single source of truth for the ELMFIRE version. The build scripts (`make_gnu.sh`, `make_intel.sh`), the `Dockerfile`, and the compiled-in banner (`VERSIONSTRING`) all derive from it, and the bundled tutorial/example/verification run scripts default `ELMFIRE_VER` to it (still overridable by exporting `ELMFIRE_VER`).
- **New extended attack suppression model**: A new suppresison model has been developed in addition to the existing area growth based model. The new model use spatially explicit criteria to model direct and indirect attack vectors and success probabilities. It is activated by toggling `EXTENDED_ATTACK_MODEL` to 1. The standard value is 0, where the old extended attack model is used. 


### Changed
- **Verbose namelist input**: ELMFIRE now outputs error messages regarding the input namelists, so wrong or outdated inputs are highlighted. 
- **Transient output scheduling**: fixed-`DTDUMP` output is no longer limited by the previous fixed-size dump-time array.
- **Final-output handling**: now uses an explicit final-dump flag, preserving final-only outputs (time of arrival, fireline intensity, spread rate, ember ignition) while allowing transient fields to dump repeatedly.
- **Smoke submodel**: reworked for smoother HYSPLIT integration. A simplified emission model based on bulk flaming and smoldering wood emission values is now used. The new parameters are `PM_EMISSION_FACTOR_FLAMING`, `PM_EMISSION_FACTOR_SMOLDERING`, `DRY_WOOD_CALORIFIC_VALUE`, `FLAMING_TIME`, and `SMOLDERING_TIME` (all have standard defaults that can be modified if needed). `DUMP_EMITIMES` (`&OUTPUTS`) creates the `emitimes.txt` file required by HYSPLIT.
- **`HRR_ELLIPSE_ADJ` moved** from `&SIMULATOR` to `&WUI`; WU-E heat-flux normalization now uses it when scaling the effective flame ellipse area.
- **Vegetative WU-E source preparation simplified**: head-fire `FLIN_DMS_SURFACE` is used to estimate source HRRPUA, avoiding unnecessary normal-vector and ellipse-velocity updates for diagnostic/source-only vegetative cells. This replaces the constant 250 kW/m² used for vegetative cells in earlier versions. (An alternative would be a dedicated WUI vegetation class in the building fuel models.)
- **WU-E heat-flux coefficients**: direct flame contact and radiation now use the receiving cell's building fuel model properties.
- **WU-E transient and accumulated output rasters** are now limited to building spread model type 2.
- **`NUM_METEOROLOGY_TIMES` default changed to -1**: leaving it unset makes it equal the number of bands in the wind speed file.
- **Diurnal-adjustment defaults changed to -1** for `CURRENT_YEAR`, `HOUR_OF_YEAR`, `SUNRISE_HOUR`, and `SUNSET_HOUR`, so an error is raised if these are needed for diurnal adjustment but are not set. `SUNRISE_HOUR` and `SUNSET_HOUR` are computed automatically; setting them in the input file overrides the automatic calculation.
- **Bundled examples, tutorials and verification cases migrated to landscape-file inputs**: the topography/fuel layers are now stacked into a single multiband `landscape.tif` (via a new `create_landscape` helper in `tutorials/functions/functions.sh`) instead of eight separate rasters. The same cases were also brought in line with the 1.1 namelists — `FEEDBACK_LEVEL` instead of `DEBUG_LEVEL`, the modular spotting switches, and no `COMPUTATIONAL_DOMAIN` group — and their run scripts now resolve `ELMFIRE_VER` from the `VERSION` file instead of stale hard-coded defaults. (FBP/CFFDRS verification cases keep separate rasters, as they have no canopy bands.)

### Removed
- Removed `DEBUG_LEVEL`, which has been replaced by `FEEDBACK_LEVEL` (see Added).
- Removed `NUM_NODES_OMP_THRESHOLD`, as it was never used in the code. 
- Removed various spotting input switches, which were replaced with new, clearer input settings (see Added and Superseded): `USE_EULERIAN_SPOTTING`, `USE_PHYSICAL_EMBER_NUMBER`, `USE_EMBER_IGNITION_MODEL`, `USE_SIMPLE_IGNITION_MODEL`, and the active use of `USE_UMD_SPOTTING_MODEL`.
- Removed the 7×7 burned-cell exclusion from the new Lagrangian direct-ignition spotting path. The legacy spotting path preserves its original neighborhood exclusion.
- Removed the `COMPUTATIONAL_DOMAIN` input namelist. The domain `XLLCORNER`, `YLLCORNER`, `CELLSIZE`, and `A_SRS` values are now set by ELMFIRE via GDAL commands.
- Removed the `LATITUDE` and `LONGITUDE` inputs required for diurnal fire adjustments. ELMFIRE now calculates them automatically from the domain center dimensions.

### Fixed
- Updated the dockerfile to compile with Ubuntu 24.04 and resolve some python related issues.
- Fixed `DUMP_EMBER_FLUX` output that would crash when called. 
- Fixed `HRR_TRANSIENT` outputs so `DUMP_HRR_TRANSIENT = .TRUE.` writes HRRPUA for all actively burning fuels within residence time, not only WUI cells.
- Fixed simulation stop handling so runs are clipped to `SIMULATION_TSTOP` and exit after final cleanup instead of continuing to the end of the meteorology bands.
- Fixed WU-E accumulated heat-flux outputs so `DUMP_TOTAL_DFC_RECEIVED` and `DUMP_TOTAL_RAD_RECEIVED` write gridded totals for all receiving cells, rather than only values stored on tagged nodes.
- Fixed WU-E heat-flux time integration to use the active level-set timestep `DT` instead of the user-specified `SIMULATION_DT`, so accumulated heat remains consistent with CFL-limited timesteps.
- Added safer WU-E building fuel model assignment for newly appended linked-list nodes, including fallback handling for missing building fuel model values.
- Fixed WU-E ignition initialization for random and scheduled ignitions so `PHIP`, `TIME_OF_ARRIVAL`, and `SURFACE_FIRE` are set before WUI tagging and structure HRR evaluation.
- Fixed WU-E transient HRR diagnostic output to be controlled by `DUMP_HRR_TRANSIENT`.
- Guarded threshold interface-model state reads so `INTERFACE_MODEL_TYPE = 2` does not access WU-E arrays unless building spread model type 2 is active.
- Restored the threshold interface model (`INTERFACE_MODEL_TYPE = 2`) so vegetation-to-interface effects are applied before node velocity and RK2 updates.
- Preserved isolated tagged pixels when the building spread model is enabled, so isolated burning structures are not prematurely removed from the tagged list.
- Prevented WU-E structure nodes from being removed by the stale-node timeout before their design HRR curve has ended.
- Added single-node handling to linked-list deletion to keep list head/tail pointers valid after deleting the final node.
- Fixed a bug where a positive `NODATA_VALUE` in rasters was handled incorrectly.
- Reworked the BSQ metadata parser to find its target values more flexibly instead of relying on fixed character ranges (which caused issues depending on how the input TIFs were converted to BSQ).
- Fixed input rasters stored as 8-bit byte, 32-bit integer, unsigned 16-/32-bit integer, or 64-bit float being silently skipped at read time. Only 16-bit signed integer and 32-bit float were decoded, so a raster of any other type loaded as empty — most visibly, a byte ignition mask aborted the run with "No ignitable pixels found in the ignition mask" even though it contained valid cells. These types are now decoded into ELMFIRE's internal 32-bit float representation, and a genuinely unsupported on-disk type (e.g. complex or 64-bit integer) now stops with a clear error instead of reading no data.
- Fixed a bug where the final ROS value in Fire Potential mode (`MODE = 2`) was incorrectly calculated.
- Fixed a bug where user-specified firebrand inputs were overwritten back to their defaults.
- Fixed flame-ellipse building fire spread to fall back to default values when nonuniform building rasters contain `NODATA_VALUE` in the building-size or structure-separation-distance layers.
- Fixed handling of the structure-separation-distance input raster so values above 50 m fall back to the 50 m default (the coarsest input resolution is currently 30 m).

### Superseded
- Legacy spotting remains available with `USE_SUPERSEDED_SPOTTING = .TRUE.` and uses the legacy `SPOTTING_DISTRIBUTION_TYPE` setting.

### Developer / Internal
These changes are implementation details with no direct user-facing input or behavior change; they are listed for developers working on the source.

- Added a quick compile option (./make_gnu.sh -f) that only compiles the basic elmfire executable.
- Build scripts now read the version from the repo-root `VERSION` file and keep the source `VERSIONSTRING` literal in sync with it at compile time, so the version lives in one place. A self-locating `set_elmfire_version` helper in `tutorials/functions/functions.sh` resolves it for the bundled run scripts.
- Added WU-E gridded state arrays for transient and accumulated fields: `HRR_TRANSIENT_MAP`, `TOTAL_DFC_WUI`, `TOTAL_RADIATION_WUI`, `TRANSIENT_DFC_WUI`, `TRANSIENT_RADIATION_WUI`, `FUEL_LOAD_REMAIN`, and `ELLIPSE_PROPERTY_MAP`.
- Added gridded interface-model state arrays `TEST_INTERFACE_WUI` and `WTU_SPREAD_WUI` to carry threshold interface effects from the WU-E heat-flux calculation back into linked-list node updates.
- Added `LIST_WUI_BURNING`, `TAG_WUI`, and `UNTAG_CELLS_WUI` to track WUI cells that need transient HRR and heat-flux updates.
- Replaced the previous WU-E dynamic node-pointer array with linked-list based WUI tracking and gridded state arrays.
- Refactored the WU-E model so transient heat-flux calculation is handled by `CALC_WUI_HEATFLUX`, separate from `UMD_UCB_BLDG_SPREAD`.
- Moved WU-E heat-flux field updates out of `UX_AND_UY_ELLIPTICAL`; ROS calculation now reads the gridded transient heat-flux fields.
- Mapped vegetation-to-interface effects onto gridded WUI flags before node velocity and RK2 updates (the implementation behind the restored `INTERFACE_MODEL_TYPE = 2` pathway).
- Updated WU-E transient HRR handling so structure and nearby vegetative WUI cells can update `HRR_TRANSIENT_MAP`.
- Removed the active-model dependency on `USE_UMD_SPOTTING_MODEL` for allocating and updating `SPOTTING_STATS`.
- Renamed functions `SARDOY_PDF_PARAMETERS` → `EMPIRICAL_PDF_PARAMETERS`, `SARDOY_PDFINV` → `LOGNORM_CDF`, and `SARDOY_CDF` → `LOGNORM_CDF_DEFINITE` to clarify their roles.
- Renamed the variable `EMBER_TIGN` → `EMBER_TOA` (the time of arrival of the first ember).
- Unified the ENVI `data type` → internal pixel-type mapping into a single `CLASSIFY_ENVI_DATA_TYPE` shared by all three header parsers (replacing three inconsistent inline mappings), and added a `READ_BSQ_BAND_R4` helper that decodes byte, 16-/32-bit signed and unsigned integers, and 32-/64-bit floats into the 32-bit float raster buffer. The three BSQ readers now route these types through it and stop on an unhandled pixel type instead of silently returning no data.
- De-duplicated wind-direction interpolation: `INTERP_WD_RASTER` now walks the linked list and delegates the per-node math to `INTERP_WD_RASTER_SINGLE`, so the interpolation logic lives in one place. The single-node routine's node argument intent was corrected from `OUT` to `IN` so the pointer association is preserved across the call.
