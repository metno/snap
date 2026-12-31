# includefile contains Compiler definitions etc.
include ../current.mk

F77FLAGS += -DACCIDENT

all:

include ../common/snap.mk

# export FIMEXLIB
.EXPORT_ALL_VARIABLES:

# Some of the Meteo-files are also used in utils/SnapPy/tests/
# be careful when changing
METEOFILES = snap_testdata/meteo20200415_00_ringhals.nc \
	snap_testdata/meteo20200415_01_ringhals.nc \
	snap_testdata/meteo20260113_00_sellafield.nc \
	snap_testdata/meps_det_2_5km_20251125T06Z_ringhals.nc \
	snap_testdata/meteo_ecglobal_20260408T060000_06_ringhals.nc

SNAPFILES =	snap_testdata/snap_ecemep_expected5.nc \
	snap_testdata/snap_meps_interpolated_expected_20261210.nc \
	snap_testdata/snap_ecemep_emerson_expected_20261210.nc \
	snap_testdata/wetdeptest-small_20260503.nc

TESTFILES = $(METEOFILES) $(SNAPFILES)

install:

download_testmeteo: $(METEOFILES)

snap_testdata/%.nc :
	mkdir -p snap_testdata
	curl --fail https://thredds.met.no/thredds/fileServer/metusers/heikok/$@ -o $@

test: testdatetime testDateCalc test_array_utils test_release testGeoLatLonToGrid testHresLresPos find_parameters_fi_test testGravSettling testDryDep  testWetDep testGaussianSmoothing testSplitParticles bsnap_naccident $(TESTFILES)
	./testdatetime && \
	./testDateCalc && \
	./test_array_utils && \
	./test_release && \
	./testGeoLatLonToGrid && \
	./testHresLresPos && \
	./find_parameters_fi_test snap_testdata/meteo20200415_00_ringhals.nc u_wind && \
	./find_parameters_fi_test snap_testdata/meps_det_2_5km_20251125T06Z_ringhals.nc x_wind_ml && \
	./testGravSettling && \
	./testDryDep && \
	./testGaussianSmoothing && \
	./testWetDep && \
	./testSplitParticles && \
	python3 -m unittest -b -v snap_forward_test.py snap_datetime_test.py


bsnap_naccident: $(BOBJ) $(MODELOBJ)
	${F77} $(F77FLAGS) $(BOBJ) $(MODELOBJ) $(BLIBS) -o bsnap_naccident


find_parameters_fi_test: find_parameters_fi_test.o $(MODELOBJ)
	${F77} $(F77FLAGS) $(MODELOBJ) $< $(BLIBS) -o find_parameters_fi_test

testdatetime: testdatetime.o datetime.o
	${F77} $(F77FLAGS) $^ -o $@

testDateCalc: testDateCalc.o datetime.o
	${F77} $(F77FLAGS) $^ -o $@

test_array_utils: test_array_utils.o $(MODELOBJ)
	${F77} $(F77FLAGS) $(MODELOBJ) $< $(BLIBS) -o $@

testGeoLatLonToGrid: testGeoLatLonToGrid.o $(MODELOBJ)
	${F77} $(F77FLAGS) $(MODELOBJ) $< $(BLIBS) -o $@

testHresLresPos: testHresLresPos.o $(MODELOBJ)
	${F77} $(F77FLAGS) $(MODELOBJ) $< $(BLIBS) -o $@

testGravSettling: testGravSettling.o $(MODELOBJ)
	${F77} $(F77FLAGS) $(MODELOBJ) $< $(BLIBS) -o $@

testDryDep: testDryDep.o $(MODELOBJ)
	${F77} $(F77FLAGS) $(MODELOBJ) $< $(BLIBS) -o $@

testWetDep: testWetDep.o $(MODELOBJ)
	${F77} $(F77FLAGS) $(MODELOBJ) $< $(BLIBS) -o $@

testGaussianSmoothing: testGaussianSmoothing.o $(MODELOBJ)
	${F77} $(F77FLAGS) $(MODELOBJ) $< $(BLIBS) -o $@

testSplitParticles: testSplitParticles.o $(MODELOBJ)
	${F77} $(F77FLAGS) $(MODELOBJ) $< $(BLIBS) -o $@

test_release: test_release.o $(MODELOBJ)
	${F77} $(F77FLAGS) $(MODELOBJ) $< $(BLIBS) -o $@

clean: clean_links
	rm -f testdatetime
	rm -f *.o *~ snap_batch_copy.F90 find_parameters_fi_test bsnap_naccident testSplitParticles test_release data/snap.nc data/snap_ecemep.nc data/snap.log testDateCalc test_array_utils testGeoLatLonToGrid testHresLresPos testWetDep
	rm -rf __pycache__

distclean: clean
	rm -f $(TESTFILES)

find_parameters_fi_test.o: find_parameters_fi_test.f90 $(MODELOBJ)
	${F77} -c ${F77FLAGS} $(INCLUDES) $<

testdatetime.o: testdatetime.f90 datetime.o
	${F77} -c ${F77FLAGS} $<

testDateCalc.o: testDateCalc.f90 datetime.o
	${F77} -c ${F77FLAGS} $(INCLUDES) $<

test_array_utils.o: test_array_utils.f90 $(MODELOBJ)
	${F77} -c ${F77FLAGS} $(INCLUDES) $<

testGeoLatLonToGrid.o: testGeoLatLonToGrid.f90 $(MODELOBJ)
	${F77} -c ${F77FLAGS} $(INCLUDES) $<

testHresLresPos.o: testHresLresPos.f90 $(MODELOBJ)
	${F77} -c ${F77FLAGS} $(INCLUDES) $<

testGravSettling.o: testGravSettling.f90 $(MODELOBJ)
	${F77} -c ${F77FLAGS} $(INCLUDES) $<

testDryDep.o: testDryDep.f90 $(MODELOBJ)
	${F77} -c ${F77FLAGS} $(INCLUDES) $<

testWetDep.o: testWetDep.f90 $(MODELOBJ)
	${F77} -c ${F77FLAGS} $(INCLUDES) $<

testGaussianSmoothing.o: testGaussianSmoothing.f90 $(MODELOBJ)
	${F77} -c ${F77FLAGS} $(INCLUDES) $<

testSplitParticles.o: testSplitParticles.f90 $(MODELOBJ)
	${F77} -c ${F77FLAGS} $(INCLUDES) $<

test_release.o: test_release.f90 $(MODELOBJ)
	${F77} -c ${F77FLAGS} $(INCLUDES) $<

.PHONY: clean distclean test install
