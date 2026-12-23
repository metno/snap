import datetime
import math
import os
import requests
import shutil
import sys
from pathlib import Path

import netCDF4

from Snappy.AddToa import add_toa_to_nc
from Snappy.EEMEP.SixHourMax import SixHourMax
from Snappy.Isotopes import Isotopes


class StderrLogger:
    def _write_log(self, msg):
        print(msg, file=sys.stderr)


def notify_victoriamagellan(model: str,finalfile: str, timestamp: str) -> str:
    """Post request to victoria given final file path and timestamp"""
    # example of a post request 
    # curl -X 'POST' \
    # 'https://victoria.magellan-staging.k8s.met.no/admin/volcano/eemep?volcano=65.05N_-16.783333333333335E&date=20261222T100002&model_type=ondemand&expire-after=1&block=false' \
    # -H 'accept: */*' \
    # -d ''
    dir_name = os.path.basename(os.path.dirname(finalfile))
    if "ondemand" in dir_name:
        volcanoname = dir_name.split("_ondemand")[0]
        model_type = "ondemand"
    else:
        volcanoname = dir_name
        model_type = "daily"
    if volcanoname:
        if model == "eemep":
            url_string= f"https://victoria.magellan.k8s.met.no/admin/volcano/{model}?volcano={volcanoname}&date={timestamp}&model_type={model_type}&expire-after=1&block=false"
        else:
            url_string= f"https://victoria.magellan.k8s.met.no/admin/volcano/{model}?volcano={volcanoname}&date={timestamp}&expire-after=1&block=false"  
        headers = {"accept": "*/*"}
        try:
            r = requests.post(url_string, data="", headers=headers, timeout=300)
            r.raise_for_status()
        except requests.exceptions.RequestException as e:
            raise e
        return url_string
    return ""

def _get_isotope_setup(isotope, type):
    """
    retrieve an object describing the isotope of the type=WDEP,DDEP,CONC giving
    need_decay # True: decay needed between accumulation steps
    acc_only   # True: only accumulated file in output
    decayrate  # decay-rate factor
    eemep_name # name in eemep
    snap_name  # name in snap without accumulation
    snap_acc_name  # name in snap with accumulation
    units # units without accumulation
    units_acc # units with accumulation
    """
    retval = {
        "need_decay": False,
        "acc_only": True,
        "decayrate": 0,
        "eemep_name": None,
        "snap_name": None,
        "units_acc": None,
        "units": None,
    }
    if type == "CONC":
        retval["eemep_name"] = f"SURF_uBq_NPP_{isotope}"
        retval["snap_acc_name"] = f"{isotope}_acc_concentration"
        retval["acc_only"] = True
        retval["decay_needed"] = False
        retval["units_acc"] = "uBq*hr/m3"
    elif type == "WDEP":
        retval["eemep_name"] = f"WDEP_NPP_{isotope}"
        retval["snap_acc_name"] = f"{isotope}_acc_wet_deposition"
        retval["snap_name"] = f"{isotope}_wet_deposition"
        retval["acc_only"] = False
        retval["decay_needed"] = True
        retval["decayrate"] = 1  # TBD
        retval["units"] = "mBq/m2"
        retval["units_acc"] = "mBq/m2"  # no *hr, since this is what is on ground
    elif type == "DDEP":
        retval["eemep_name"] = f"DDEP_NPP_{isotope}_m2Grid"
        retval["snap_acc_name"] = f"{isotope}_acc_dry_deposition"
        retval["snap_name"] = f"{isotope}_dry_deposition"
        retval["acc_only"] = False
        retval["decay_needed"] = True
        retval["decayrate"] = 1  # TBD
        retval["units"] = "mBq/m2"
        retval["units_acc"] = "mBq/m2"
    else:
        raise Exception(f"wrong type: {type}")
    return retval


class PostProcess:
    """Run the postprocessing, usage:
    pp = PostProcess('.', datetime.now())
    pp.convert_files('eemep_hourInst.nc', 'eemep_hour.nc')
    """

    def __init__(
        self,
        path: str,
        timestamp: datetime.datetime,
        is_npp: bool = False,
        logger=StderrLogger(),
    ):
        """Initialize the Postprocess, but run nothing.

        logger is a class with a _write_log(msg) method.

        :param path: working directory where the files are located
        :param timestamp: timestamp of the run, used for naming the output files
        :param is_npp: boolean tag if run is npp or ash, defaults to False
        :param logger: logger is a class with a _write_log(msg) method, defaults to None
        """
        """
        """
        self.timestamp = timestamp
        self.is_npp = is_npp
        self.path = path
        self.logger = logger

    def run(self, instantFilename: str, averageFilename: str):
        """Run the postprocessing, processes depending on run_type,
        e.g. for nuclear runs, accumulate and add toa to the output files and for ash runs,
        add 6h_vmax to the output files.

        The input-files will, after running this method, be removed to the final output names, i.e.
        eemep_hourInst_YYYYMMDDTHHMMSS.nc and eemep_hour_YYYYMMDDTHHMMSS.nc for ash and
        eemep_nuc_YYYYMMDDTHHMMSS.nc for nuclear runs.

        :param instantFilename: model-output, instantaneous values
        :param averageFilename: model-output, average values
        """
        if self.is_npp:
            self.accumulate_and_toa_nuc_files(instantFilename, averageFilename)
        else:
            self.convert_files(instantFilename, averageFilename)


    def convert_files(self, instantFilename, averageFilename):
        """Run the postprocessing on the instant- and averageFilename files"""
        # rename files, make them available to further processes
        timestamp = self.timestamp.strftime("%Y%m%dT%H%M%S")
        simulationstart = self.timestamp.strftime("%Y-%m-%d_%H:%M:%S")

        self.logger._write_log("postprocessing {}".format(instantFilename))
        with netCDF4.Dataset(os.path.join(self.path, instantFilename), "a") as nc:
            nc.setncattr("SIMULATION_START_DATE", simulationstart)

        self.logger._write_log(
            "postprocessing (adding 6h_vmax) {}".format(averageFilename)
        )
        with netCDF4.Dataset(os.path.join(self.path, averageFilename), "a") as nc:
            nc.setncattr("SIMULATION_START_DATE", simulationstart)
            nc["time"][:] += 0.5 / 24.0  # add half an hour as 'days since'
            SixHourMax(nc)

        newInstFile = os.path.join(self.path, "eemep_hourInst_{}.nc".format(timestamp))
        newAvgFile = os.path.join(self.path, "eemep_hour_{}.nc".format(timestamp))
        self.logger._write_log(
            "making files available as {} and {}".format(newInstFile, newAvgFile)
        )
        os.rename(instantFilename, newInstFile)
        os.rename(averageFilename, newAvgFile)

        try:
            posted_url = notify_victoriamagellan(model="eemep",finalfile=newAvgFile,timestamp=timestamp)
            self.logger._write_log(f"sent POST request to {posted_url}")
        except Exception as e:
            self.logger._write_log(f"could not notify victoria.magellan: {e}")

    def accumulate_and_toa_nuc_files(self, instantFilename, averageFilename) -> None:
        self.logger._write_log(f"Accumulating nuclear outputs found in {self.path}")
        # rename files, make them available to further processes
        timestamp = self.timestamp.strftime("%Y%m%dT%H%M%S")
        simulationstart = self.timestamp.strftime("%Y-%m-%d_%H:%M:%S")

        dir = Path(self.path)

        new_filename = dir / "eemep_nuc_{}.nc".format(timestamp)
        nc_path = dir / instantFilename
        shutil.copy(nc_path, new_filename)

        isotopes = set()
        with netCDF4.Dataset(new_filename, "a") as nc:
            nc.setncattr("SIMULATION_START_DATE", simulationstart)
            for varname, var in nc.variables.items():
                if varname.startswith("SURF_uBq_NPP_"):
                    isotopes.add(var.name[13:])
            # rename variables in copied instantFile
            for isotope in isotopes:
                varname = f"SURF_uBq_NPP_{isotope}"
                newvar = f"{isotope}_concentration"
                if varname in nc.variables:
                    self.logger._write_log(f"renaming {varname} to {newvar}")
                    # nc.renameVariabe(varname, newvar) # bug in renameVariable -> just create a copy for now
                    var = nc[varname]
                    nvar = nc.createVariable(
                        newvar,
                        var.datatype,
                        dimensions=var.dimensions,
                        zlib=True,
                        complevel=1,
                    )
                    nvar.setncatts(var.__dict__)
                    for t in range(0, nc["time"].shape[0]):
                        nvar[t, :] = var[t, :]

            # copy data from averageFile
            with netCDF4.Dataset(dir / averageFilename, "r") as ncAvg:
                for isotope in isotopes:
                    for type in ("CONC", "WDEP", "DDEP"):
                        isosetup = _get_isotope_setup(isotope, type)
                        self.logger._write_log(
                            f"fix output for {isotope}, {type}, {isosetup}"
                        )
                        varname = isosetup["eemep_name"]
                        newaccvar = isosetup["snap_acc_name"]
                        newvar = isosetup["snap_name"]
                        if varname in ncAvg.variables:
                            var = ncAvg[varname]
                            naccvar = nc.createVariable(
                                newaccvar,
                                var.datatype,
                                dimensions=var.dimensions,
                                zlib=True,
                                complevel=1,
                            )
                            # copy variable attributes all at once via dictionary
                            naccvar.setncatts(var.__dict__)
                            naccvar.units = isosetup["units_acc"]
                            if not isosetup["acc_only"]:
                                nvar = nc.createVariable(
                                    newvar,
                                    var.datatype,
                                    dimensions=var.dimensions,
                                    zlib=True,
                                    complevel=1,
                                )
                                # copy variable attributes all at once via dictionary
                                nvar.setncatts(var.__dict__)
                                nvar.units = isosetup["units"]

                            times = ncAvg["time"][:]
                            dates = netCDF4.num2date(times, nc["time"].units)
                            data = var[0, :]
                            naccvar[0, :] = data
                            if not isosetup["acc_only"]:
                                nvar[0, :] = data
                            for t in range(1, nc["time"].shape[0]):
                                data = var[t, :]
                                if not isosetup["acc_only"]:
                                    nvar[t, :] = data
                                if isosetup["decay_needed"]:
                                    decayrate = Isotopes().byName(isotope)["decay"]
                                    secs = (dates[t] - dates[t - 1]).total_seconds()
                                    decayfactor = math.exp(-1 * decayrate * secs)
                                else:
                                    decayfactor = 1
                                naccvar[t, :] = naccvar[t - 1, :] * decayfactor + data
                            # sync after each variable
                            nc.sync()
            # file is now very like snap-output, so possible to add toa
            self.logger._write_log("adding toa and totals to output")
            add_toa_to_nc(nc)
            # cleanup no longer used files
            os.remove(instantFilename)
            os.remove(averageFilename)


if __name__ == "__main__":
    pp = PostProcess(".", datetime.datetime.now())
    # pp.convert_files('eemep_hourInst.nc', 'eemep_hour.nc')
    pp.accumulate_and_toa_nuc_files("eemep_hourInst.nc", "eemep_hour.nc")
