"""unit tests for extractsqlite."""

import datetime
import json
import os
import sqlite3
from pathlib import Path

import grib2sqlite as sqlite
import pandas as pd
import pytest

from tactus.config_parser import GeneralConstants
from tactus.tasks.sqlite import ObsSQLite, obs_parameter_list


class MockObject(object):
    pass


@pytest.fixture(scope="session")
def tmp_sqlite_path(tmp_path_factory):
    return tmp_path_factory.getbasetemp().as_posix()


class TestExtractSQLite:
    """Test extractsqlite in parts."""

    sqlite_template = "FCTABLE_{PP}_{YYYY}{MM}_{HH}.sqlite"
    fcdate = datetime.datetime.strptime("20230915T00", "%Y%m%dT%H")

    model_name = "tactus"
    weights = None
    basetime = datetime.datetime.strptime("20230915T00", "%Y%m%dT%H")
    infile_template = "mock_gribfile"
    forecast_range = "PT1H"
    infile_dt = "PT1H"

    param1 = {
        "harp_param": "T",
        "method": "bilin",
        "grib_id": {
            "shortName": "t",
            "productDefinitionTemplateNumber": "8",
            "typeOfLevel": "isobaricInhPa",
            "level": 50,
        },
        "level_name": "p",
    }
    parameter_list = [
        {
            "harp_param": "T",
            "method": "bilin",
            "grib_id": {
                "shortName": "t",
                "productDefinitionTemplateNumber": "8",
                "typeOfLevel": "isobaricInhPa",
                "level": [0, 50],
            },
            "level_name": "p",
        },
        {
            "harp_param": "S",
            "method": "bilin",
            "grib_id": [{"shortName": "u"}, {"shortName": "v"}],
            "common": {
                "productDefinitionTemplateNumber": "8",
                "typeOfLevel": "isobaricInhPa",
                "level": 0,
            },
        },
    ]
    station_list = pd.DataFrame({"lat": [0], "lon": [0], "SID": ["OK"]})

    mockgrib = {
        "shortName": "t",
        "productDefinitionTemplateNumber": 8,
        "indicatorOfUnitOfTimeRange": 13,
        "indicatorOfUnitForTimeRange": 13,
        "Nx": 2,
        "Ny": 2,
        "level": 0,
        "typeOfLevel": "isobaricInhPa",
        "dataDate": "20230915",
        "dataTime": "000000",
        "forecastTime": 7200,
        "lengthOfTimeRange": 0,
        "gridType": "lambert",
        "Latin1InDegrees": 50.0,
        "Latin2InDegrees": 50.0,
        "LoVInDegrees": 0.0,
        "DxInMetres": 1,
        "DyInMetres": 1,
    }
    p4 = {"R": 6371229, "proj": "lcc", "lon_0": 0, "lat_1": 50, "lat_2": 50}

    def test_date(self):
        fcdate, leadtime = sqlite.get_date_info(self.mockgrib)
        assert leadtime == 7200

    def test_restrict(self):
        x = sqlite.points_restrict(self.mockgrib, self.station_list)
        assert x is not None

    def test_interp(self):
        test_weights = {"nearest": [[[[0, 0], 0.0] * 4]], "bilin": [[[[0, 0], 0.0] * 4]]}
        x = sqlite.interp_from_weights(self.mockgrib, test_weights, "bilin")
        assert x[0] == 0

    def test_train(self):
        x = sqlite.train_weights(self.station_list, self.mockgrib, lsm=False)
        assert x["bilin"][0][0][0][0] == 0.0

    def test_parse(self, tmp_sqlite_path):
        # we pass "pre-trained" weights to avoid errors
        test_weights = {"nearest": [[[[0, 0], 0.0] * 4]], "bilin": [[[[0, 0], 0.0] * 4]]}
        # create a mockgrib file with 2 bytes
        infile = tmp_sqlite_path + "/mock_gribfile"
        with open(infile, "w") as inf:
            inf.write("12")

        nt, ni = sqlite.parse_grib_file(
            infile=infile,
            param_list=self.parameter_list,
            station_list=self.station_list,
            sqlite_template=tmp_sqlite_path + "/" + self.sqlite_template,
            model_name="TEST",
            weights=test_weights,
        )
        assert nt == 2
        assert ni == 2
        # check that sqlite file was created
        assert os.path.isfile(tmp_sqlite_path + "/FCTABLE_T_202309_00.sqlite")


OBSOUL_REPORT = (
    "  57  1  10000014  47.71472   16.66583   '12805   ' 20250209 000000"
    "  2.39000E+02     3    1111  100000"
    "    1 -1.03100E+05  1.70000E+38  0.00000E+00        2064"
    "   39  1.01580E+05  1.70000E+38  2.72950E+02        2048"
    "   80  1.01580E+05  2.16000E+04  1.50000E+00        2060\n"
)


class TestObsSQLite:
    """Test the OBSTABLE part of the sqlite tasks."""

    param_list = [
        {"harp_param": "T2m", "units": "K", "obsoul_id": {"varno": 39}},
        {"harp_param": "Gmax", "grib_id": {"shortName": "max_10efg"}},
        {
            "harp_param": "Pcp",
            "obs_params": [
                {
                    "harp_param": "AccPcp6h",
                    "units": "kg/m^2",
                    "accum_hours": 6,
                    "obsoul_id": {"varno": 80, "obs_2": 21600},
                }
            ],
        },
    ]

    def test_obs_parameter_list(self):
        names = [p["harp_param"] for p in obs_parameter_list(self.param_list)]
        assert names == ["T2m", "Gmax", "AccPcp6h"]

    def test_default_param_lists_have_obs_ids(self):
        sqlite_dir = Path(GeneralConstants.PACKAGE_DIRECTORY) / "data" / "sqlite"
        for param_file in sqlite_dir.glob("param_list_sfc_*.json"):
            with open(param_file, encoding="utf-8") as pf:
                param_list = json.load(pf)
            assert all("grib_id" in p for p in param_list)
            obs_list = obs_parameter_list(param_list)
            assert any("obsoul_id" in p for p in obs_list)
            assert any("bufr_id" in p for p in obs_list)

    def _task(self, tmp_path, obstype, report):
        """Return an ObsSQLite task for an OBSOUL file with one report."""
        obsprep = tmp_path / "da" / "surface" / "obsprep"
        obsprep.mkdir(parents=True, exist_ok=True)
        with open(obsprep / f"OBSOUL.{obstype}", "w") as fh:
            fh.write("    20250209\t000000\n" + report)
        param_file = tmp_path / "params.json"
        param_file.write_text(json.dumps(self.param_list))
        station_file = tmp_path / "stations.csv"
        station_file.write_text(
            '"SID","lat","lon","elev","name"\n'
            '12805,47.7,16.7,239,"X"\n12806,47.8,16.8,240,"Y"\n'
        )

        task = ObsSQLite.__new__(ObsSQLite)
        task.config = {}
        task.platform = MockObject()
        task.platform.substitute = lambda x: x
        task.da_dir = str(tmp_path / "da")
        task.obs = MockObject()
        task.obs.family = "surface"
        task.obstype = obstype
        task.local_name = f"OBSOUL.{obstype}"
        task.obs_format = "obsoul"
        task.obstable_path = str(tmp_path / "OBSTABLE")
        task.table = "SYNOP"
        task.snap_minutes = None
        task.param_file = [str(param_file)]
        task.station_file = [str(station_file)]
        return task

    def test_execute(self, tmp_path):
        self._task(tmp_path, "synop", OBSOUL_REPORT).execute()

        sqlite_file = tmp_path / "OBSTABLE" / "OBSTABLE_2025.sqlite"
        with sqlite3.connect(sqlite_file) as con:
            obs = pd.read_sql("SELECT * FROM SYNOP", con)
            units = pd.read_sql("SELECT * FROM SYNOP_params", con)
        assert obs["SID"].tolist() == [12805]
        assert obs["T2m"].tolist() == [272.95]
        assert obs["AccPcp6h"].tolist() == [1.5]
        assert sorted(units["parameter"]) == ["AccPcp6h", "T2m"]

    def test_obs_types_share_obstable(self, tmp_path):
        """Two obs types, run one after the other, end up in one OBSTABLE."""
        self._task(tmp_path, "synop", OBSOUL_REPORT).execute()
        other = OBSOUL_REPORT.replace("'12805   '", "'12806   '")
        self._task(tmp_path, "synop_1", other).execute()

        assert os.listdir(tmp_path / "OBSTABLE") == ["OBSTABLE_2025.sqlite"]
        with sqlite3.connect(tmp_path / "OBSTABLE" / "OBSTABLE_2025.sqlite") as con:
            obs = pd.read_sql("SELECT SID, T2m FROM SYNOP ORDER BY SID", con)
        assert obs["SID"].tolist() == [12805, 12806]
        assert obs["T2m"].tolist() == [272.95, 272.95]
