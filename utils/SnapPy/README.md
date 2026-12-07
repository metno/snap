# Status codes of snapRemoteRunner / snapJob.py

Files are stored on production machine and then copied to the remote machine.

- status-filename: IDENT_MODEL_status
- containing a single line like:
  ```status_number:timestamp:text```

with status_number/text combinations like:
|code| message|type|note|
|--- | --- | --- | --- |
|100 | Getting ARGOS data from server | Processing |
|101 | queued {model} for processing | Processing  | queued |
|102 | Starting run for {model} (timeout: 2h) | Processing | running |
|202 | Finished extracting {model} data for ARGOS | Success | only code ARGOS reacts upon, all others are send to user |
|409 | {model} output data do not exist | Input Error | customer responsibility |
|409 | {model} output data does not exist, snap4rimsterm failed |  Input Error | customers responsibility |
|409 | unknown input model {model} | Input Error | customer responsibility |
|410 | {model} internal error copying data to destination | Internal Error |
|410 | {model} internal error, zip failed | Internal Error |
|410 | {model} internal error, ncatted failed | Internal Error |
|500 | internal error, cannot start job in queue in dir '{rundir}'| Internal Error |
|500 | internal error in status tag | Internal Error |

status codes from status_exporter (alert-manager):
|code| explanation |
|--- | --- |
|501 | input directory missing |
|502 | upload directory missing |
|503 | files hanging in upload (>10 min) |
|504 | strange files in upload |
|505 | uploaded (100), but not queued/started after 10 min |
|506 | queued (101), but not started after 10 min |
|507 | started (102), but no change after 2 hours |
|508 | `*_status` file not readable or malformatted or with unknown status_code |




# snapCombine

Combine several snap.nc output files (e.g. releases from different sites) into one file:

```
snapCombine -o combined_snap.nc snap1.nc snap2.nc snap3.nc ... [--recalc-toa] [--grib TAGNAME]
```

## Combining Runs by Run ID

Alternatively, combine runs by their run identifiers instead of providing full file paths:

```
snapCombine --runids -o combined_snap.nc run_id_1 run_id_2 run_id_3 ... [--recalc-toa] [--grib TAGNAME]
```

This feature scans `${LF_PROD_DIR}/atom/dsa_exchange/runs/` for directories matching the pattern
`{datestamp:%Y%m%dT%H%M%S}_{run_id}`, resolves the run_ids to their `snap.nc` files, and displays
the mapping before combining:

```
Run ID → File mapping:
  run_id_1 → /lustre/metproductionB/atom/dsa_exchange/runs/20261207T143000_run_id_1/snap.nc
  run_id_2 → /lustre/metproductionB/atom/dsa_exchange/runs/20261207T150000_run_id_2/snap.nc
  run_id_3 → /lustre/metproductionB/atom/dsa_exchange/runs/20261207T160000_run_id_3/snap.nc
[combining files...]
```

### Environment Variable
The `--runids` option requires the `LF_PROD_DIR` environment variable to be set:
```bash
export LF_PROD_DIR=/lustre/metproductionB/
```

### Error Handling
- If multiple runs have the same run_id, an error is displayed with all matching files
- If a run_id is not found, an error is displayed with the missing run_ids
- If `LF_PROD_DIR` is not set or the runs directory does not exist, a clear error message is shown

- All files are put on a common time axis. Time-steps may be extrapolated (0,3,6 + 3,6,9 -> 0,3,6,9),
  but interpolation is an error (0,3,6 + 1,4,7).
- Variables with `_concentration` or `_deposition` are summed. Outside a file's time range they are 0,
  except accumulated (`_acc_`) fields after the end of a file, which keep their last value;
  accumulated depositions (`_acc_deposition`) are decayed using the decay rate from `isotope_list.txt`,
  accumulated concentrations which are used for inhalation-dose calculation are not decayed. This is
  the same behaviour as within the snap-model.
- Other time-dependent variables are taken from any file with that time step;
  `time_of_arrival` and `_acc_total_deposition` are dropped; use `--recalc-toa` to recalculate
  them (as `snapAddToa`).
- `-grib TAGNAME` converts the result to grib files `TAGNAME_*` in the output directory.

## Caveats

- the tool might write some warnings about lustre-dirs and mapp-services.sh, ignore
- only for EC-files / lat-lon for now, MEPS not tested
- grids need to be identical, i.e. different global runs won't work if they are further than 5° apart
- timesteps need to be aligned, in particular on 3 hourly timesteps, the run-starts must be a multiple
  of 3 hours apart. (for hourly output, this will always work)
- incident-files are not included, i.e. ARGOS can't show the NPPs on the map
- time of arrival are calculated from earliest start.


