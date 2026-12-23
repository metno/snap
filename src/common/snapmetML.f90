! SNAP: Servere Nuclear Accident Programme
! Copyright (C) 1992-2026   Norwegian Meteorological Institute

! License: GNU General Public License Version 3 (GNU GPL-3.0)

!> meteorology parameter definitions
!>
!> these settings can be changed by specifying 'grid.nctype'
!> in the input file, which calls ::init_meteo_params
module snapmetML
  use iso_fortran_env, only: error_unit
  implicit none
  private

  ! netcdf names for the various fields
  type, public :: met_params_t
    character(len=80) :: xwindv = ''
    character(len=80) :: ywindv = ''
    character(len=80) :: xwind10mv = ''
    character(len=80) :: ywind10mv = ''
    character(len=80) :: pottempv = ''
    character(len=80) :: ptopv = ''
    character(len=80) :: sigmadotv = ''
    character(len=80) :: apv = ''
    character(len=80) :: bv = ''
    character(len=80) :: sigmav = ''
    character(len=80) :: psv = ''
    character(len=80) :: mslpv = ''
    character(len=80) :: precaccumv = ''
    character(len=80) :: precstratiaccumv = ''
    character(len=80) :: precconaccumv = ''
    character(len=80) :: precstrativrt = ''
    character(len=80) :: precconvrt = ''
    character(len=80) :: total_column_rain = ''
    character(len=80) :: hbl = ''

    character(len=80) :: t2m = ''
    character(len=80) :: yflux = ''
    character(len=80) :: xflux = ''
    character(len=80) :: surface_stress = ''
    character(len=80) :: hflux = ''
    character(len=80) :: z0 = ''

    ! flags when reading the data
    logical :: xflux_is_accumulated = .false.
    logical :: yflux_is_accumulated = .false.
    logical :: hflux_is_accumulated = .false.
    ! sign of xflux and yflux not relevant since we only use the magnitude
    logical :: hflux_is_downward = .true.
    logical :: temp_is_abs = .false.
    logical :: has_dummy_dim = .false.
    logical :: manual_level_selection = .false.
    logical :: sigmadot_is_omega = .false.
    logical :: need_precipitation = .true.
    ! flag for reading in ABL height
    logical :: read_hbl = .false.
    !> Use lowest level in #xwindv/#ywindv in place of
    !> #xwind10mv/#ywind10mv
    logical :: use_model_wind_for_10m = .false.
    !> Wet deposition: Use 3D precip
    logical :: use_3d_precip = .false.
    !> Wet deposition: Use cloud cover fraction
    logical :: use_ccf = .false.

    !> Precip (3D)
    character(len=80) :: mass_fraction_rain_in_air = ''
    character(len=80) :: mass_fraction_graupel_in_air = ''
    character(len=80) :: mass_fraction_snow_in_air = ''
    !> Cloud water (3D)
    character(len=80) :: mass_fraction_cloud_condensed_water_in_air = ''
    character(len=80) :: mass_fraction_cloud_ice_in_air = ''
    !> Cloud fraction (3D)
    character(len=80) :: cloud_fraction = ''
  end type

  type(met_params_t), save, public :: met_params = met_params_t()
  ! units as used in SNAP for the different variables
 ! these should not be changed! Needed when reading fimex.
  character(len=*), parameter, public :: xy_wind_units = 'm/s'
  character(len=*), parameter, public :: pressure_units= 'hPa'
  character(len=*), parameter, public :: omega_units = 'hPa/s'
  character(len=*), parameter, public :: sigmadot_units = '1/s'
  character(len=*), parameter, public :: precip_rate_units = 'mm/hr' ! kg/m2/s
  character(len=*), parameter, public :: precip_units = 'kg/m2'
  !> Equivalency to `precip_units`, and scaling between the two =>
  !> precip_units / density of water = (kg / m^2) / (1000 kg/m^3) = 1 / 1000 m = mm
  character(len=*), parameter, public :: precip_units_fallback = 'mm'
  character(len=*), parameter, public :: temp_units = 'K'
  character(len=*), parameter, public :: hbl_units = 'm'

  character(len=*), parameter, public :: downward_momentum_flux_units = 'N/m^2'
  character(len=*), parameter, public :: accum_downward_momentum_flux_units = 'N s/m^2'
  character(len=*), parameter, public :: surface_roughness_length_units = 'm'
  character(len=*), parameter, public :: surface_heat_flux_units = 'W/m^2'
  character(len=*), parameter, public :: accum_surface_heat_flux_units = 'W s/m^2'

  character(len=*), parameter, public :: cloud_fraction_units = '%'
  character(len=*), parameter, public :: mass_fraction_units = 'kg/kg'

  public :: init_meteo_params, requires_precip_deaccumulation

  contains

  subroutine init_meteo_params(nctype, ierr)
    character(len=*), intent(in) :: nctype
    integer, intent(out) :: ierr

    ierr = 0
    select case (nctype)
    case('h12')
      met_params%xwindv = 'x_wind_ml'
      met_params%ywindv = 'y_wind_ml'
      met_params%xwind10mv = 'x_wind_10m'
      met_params%ywind10mv = 'y_wind_10m'
      met_params%pottempv = 'air_potential_temperature_ml'
      met_params%sigmav = ''
      met_params%ptopv = ''
      met_params%apv = 'ap'
      met_params%bv = 'b'
      met_params%sigmadotv = 'omega_ml'
      met_params%sigmadot_is_omega = .true.
      met_params%psv = 'surface_air_pressure'
      met_params%mslpv = 'air_pressure_at_sea_level'
      met_params%precaccumv = 'precipitation_amount_acc'
      met_params%precstrativrt = ''
      met_params%precconvrt = ''
!..get grid parameters from field identification
    case('h12_grib')
!..h12 results converted directly from grib-files via fimex
      met_params%manual_level_selection = .true.
      met_params%has_dummy_dim = .true.
      met_params%xwindv = 'x_wind_ml'
      met_params%ywindv = 'y_wind_ml'
      met_params%xwind10mv = 'x_wind_10m'
      met_params%ywind10mv = 'y_wind_10m'
!       !! real temperature, convert to pot-temp later
! semipalatinsk uses air_temp
      met_params%pottempv = 'air_temperature_ml'
      met_params%temp_is_abs = .true.
! chernobyl uses pot-temp
!        pottempv = 'air_potential_temperature_ml'
      met_params%sigmav = ''
      met_params%ptopv = ''
      met_params%apv = 'ap'
      met_params%bv = 'b'
! upward_air_velocity_ml, not used yet?
! semipalatinsk
      met_params%sigmadotv = ''
! chernobyl
!        sigmadotv = 'omega_ml'
      met_params%psv = 'surface_air_pressure'
      met_params%mslpv = ''
      met_params%precaccumv = ''
      met_params%precstrativrt = ''
      met_params%precconvrt = ''
      met_params%precstratiaccumv = 'lwe_thickness_of_stratiform_precipitation_amount'
      met_params%precconaccumv = 'lwe_thickness_of_convective_precipitation_amount'
!..get grid parameters from field identification

    case('ec_det')
      met_params%manual_level_selection = .true.
      met_params%has_dummy_dim = .true.
      met_params%xwindv = 'x_wind_ml'
      met_params%ywindv = 'y_wind_ml'
      met_params%xwind10mv = 'x_wind_10m'
      met_params%ywind10mv = 'y_wind_10m'
!       !! real temperature, convert to pot-temp later
      met_params%pottempv = 'air_temperature_ml'
      met_params%temp_is_abs = .true.
      met_params%sigmav = ''
      met_params%ptopv = ''
      met_params%apv = 'ap'
      met_params%bv = 'b'
! upward_air_velocity_ml, not used yet?
      met_params%sigmadotv = ''
      met_params%psv = 'surface_air_pressure'
      met_params%mslpv = ''
      met_params%precaccumv = ''
      met_params%precstrativrt = ''
      met_params%precconvrt = ''
      met_params%precstratiaccumv = 'lwe_thickness_of_stratiform_precipitation_amount_acc'
      met_params%precconaccumv = 'lwe_thickness_of_convective_precipitation_amount_acc'

      met_params%t2m = 'air_temperature_2m'
      met_params%xflux = 'eastward_surface_stress'
      met_params%xflux_is_accumulated = .true.
      met_params%yflux = 'northward_surface_stress'
      met_params%yflux_is_accumulated = .true.
      met_params%z0 = ""
      met_params%hflux = 'surface_upward_sensible_heat_flux_acc'
      met_params%hflux_is_accumulated = .true.
      met_params%hflux_is_downward = .true.  ! netcdf name in ecmwf database is upward, but data follows database convention and is downward... See codes.ecmwf.int/grib/param-db/146
!..get grid parameters from field identification
      met_params%mass_fraction_cloud_condensed_water_in_air = "cloudwater"
      met_params%mass_fraction_cloud_ice_in_air = ""

      met_params%cloud_fraction = "3D_cloudcover"
    case('era5')
      met_params%manual_level_selection = .true.
      met_params%has_dummy_dim = .false.
      met_params%xwindv = 'x_wind_ml'
      met_params%ywindv = 'y_wind_ml'
      met_params%xwind10mv = 'x_wind_10m'
      met_params%ywind10mv = 'y_wind_10m'
!       !! real temperature, convert to pot-temp later
      met_params%pottempv = 'air_temperature_ml'
      met_params%temp_is_abs = .true.
      met_params%sigmav = ''
      met_params%ptopv = ''  ! need ptopv to multiply ap=a*ptopv
      met_params%apv = 'ap'
      met_params%bv = 'b'
      met_params%sigmadotv = 'omega_ml' !'lagrangian_tendency_of_atmosphere_sigma_coordinate_ml'
      met_params%sigmadot_is_omega = .true.
      met_params%psv = 'surface_air_pressure'
      met_params%mslpv = 'air_pressure_at_sea_level'
      met_params%precaccumv = ''
      met_params%precstrativrt = 'precipitation_rate'
      met_params%precconvrt = ''
      met_params%precstratiaccumv = ''
      met_params%precconaccumv = ''
      met_params%hbl = 'boundary_layer_height'

      !! ddep parameters
      met_params%t2m = 'air_temperature_2m'
      met_params%xflux = 'surface_downward_eastward_stress'
      met_params%xflux_is_accumulated = .true.
      met_params%yflux = 'surface_downward_northward_stress'
      met_params%yflux_is_accumulated = .true.
      met_params%z0 = ""
      met_params%hflux = 'surface_downward_sensible_heat_flux_acc'
      met_params%hflux_is_accumulated = .true.
      met_params%hflux_is_downward = .true.
!..get grid parameters from field identification

      ! 3D precip parameters
      met_params%mass_fraction_rain_in_air = "mass_fraction_of_liquid_precipitation_in_air_ml"
      met_params%mass_fraction_snow_in_air = "mass_fraction_of_snow_in_air_ml"

      met_params%mass_fraction_cloud_condensed_water_in_air = "mass_fraction_of_cloud_liquid_water_in_air_ml"
      met_params%mass_fraction_cloud_ice_in_air = ""

      met_params%cloud_fraction = "cloud_area_fraction_in_atmosphere_layer_ml"
!..get grid parameters from field identification
    case('arome')
      met_params%manual_level_selection = .true.
      met_params%has_dummy_dim = .true.
      met_params%xwindv = 'x_wind_ml'
      met_params%ywindv = 'y_wind_ml'
      met_params%xwind10mv = 'x_wind_10m'
      met_params%ywind10mv = 'y_wind_10m'
!       !! real temperature, convert to pot-temp later
      met_params%pottempv = 'air_temperature_ml'
      met_params%temp_is_abs = .true.
      met_params%sigmav = ''
      met_params%ptopv = ''
      met_params%apv = 'ap'
      met_params%bv = 'b'
! upward_air_velocity_ml, not used yet?
      met_params%sigmadotv = ''
      met_params%psv = 'surface_air_pressure'
      met_params%mslpv = 'air_pressure_at_sea_level'
      met_params%precaccumv = 'precipitation_amount_acc'
      met_params%precstrativrt = ''
      met_params%precconvrt = ''

      met_params%t2m = 'air_temperature_2m'
      met_params%xflux = 'downward_eastward_momentum_flux_in_air'
      met_params%xflux_is_accumulated = .true.
      met_params%yflux = 'downward_northward_momentum_flux_in_air'
      met_params%yflux_is_accumulated = .true.

      ! met_params%z0 = 'surface_roughness_length'
      met_params%z0 = "SFX_Z0"
      met_params%hflux = 'integral_of_surface_downward_sensible_heat_flux_wrt_time'
      met_params%hflux_is_accumulated = .true.
      met_params%hflux_is_downward = .true.
      met_params%hbl = 'atmosphere_boundary_layer_thickness'

      met_params%mass_fraction_rain_in_air = "mass_fraction_of_rain_in_air_ml"
      met_params%mass_fraction_graupel_in_air = "mass_fraction_of_graupel_in_air_ml"
      met_params%mass_fraction_snow_in_air = "mass_fraction_of_snow_in_air_ml"

      met_params%mass_fraction_cloud_condensed_water_in_air = "mass_fraction_of_cloud_condensed_water_in_air_ml"
      met_params%mass_fraction_cloud_ice_in_air = '' ! Negligible cloud ice in AROME data.
                                                     ! Originally: "mass_fraction_of_cloud_ice_in_air_ml"

      met_params%cloud_fraction = "cloud_area_fraction_ml"
!..get grid parameters from field identification
    case('dmi_eps')
      met_params%has_dummy_dim = .true.
      met_params%xwindv = 'x_wind_ml'
      met_params%ywindv = 'y_wind_ml'
      met_params%xwind10mv = 'x_wind_10m'
      met_params%ywind10mv = 'y_wind_10m'
!       !! real temperature, convert to pot-temp later
      met_params%pottempv = 'air_temperature_ml'
      met_params%temp_is_abs = .true.
      met_params%sigmav = ''
      met_params%ptopv = ''
      met_params%apv = 'ap'
      met_params%bv = 'b'
! upward_air_velocity_ml, not used yet?
      met_params%sigmadotv = ''
      met_params%psv = 'surface_air_pressure'
!        mslpv = 'air_pressure_at_sea_level'
      met_params%precaccumv = ''
      met_params%precstratiaccumv = 'stratiform_precipitation_amount_acc'
      met_params%precconaccumv = 'convective_precipitation_amount_acc'
      met_params%precstrativrt = ''
      met_params%precconvrt = ''

    case('emep')
      met_params%manual_level_selection = .true.
      met_params%xwindv = 'u_wind'
      met_params%ywindv = 'v_wind'
      met_params%xwind10mv = 'u10'
      met_params%ywind10mv = 'v10'
      met_params%pottempv = 'potential_temperature'
      met_params%sigmav = 'k'
      met_params%ptopv = ''
      met_params%apv = ''
      met_params%bv = ''
      met_params%sigmadotv = ''
      met_params%psv = 'surface_pressure'
      met_params%mslpv = 'air_pressure_at_sea_level'
      met_params%precaccumv = ''
      met_params%precstratiaccumv = ''
!.. non accumulated precipitation rates in m/s
      met_params%precstrativrt = 'large_scale_precipitations'
      met_params%precconvrt = 'convective_precipitations'
    case('ecemep')
      met_params%manual_level_selection = .true.
      met_params%xwindv = 'u_wind'
      met_params%ywindv = 'v_wind'
      met_params%xwind10mv = 'u10'
      met_params%ywind10mv = 'v10'
      met_params%pottempv = 'potential_temperature'
      met_params%sigmav = ''
      met_params%ptopv = 'P0'
      met_params%apv = 'hyam'
      met_params%bv = 'hybm'
      met_params%sigmadotv = ''
      met_params%psv = 'surface_pressure'
!        mslpv = 'air_pressure_at_sea_level'
      met_params%precaccumv = ''
      met_params%precstratiaccumv = ''
!.. non accumulated precipitation rates in m/s
      met_params%precstrativrt = 'large_scale_precipitations'
      met_params%precconvrt = 'convective_precipitations'
      met_params%hbl = 'pblh'

      met_params%t2m = 'temperature_2m'
      met_params%surface_stress = 'surface_stress'
      ! z0/surface_roughness not available, estimating from land use data
      met_params%z0 = ''

      met_params%hflux = 'surface_flux_sensible_heat'
      met_params%hflux_is_accumulated = .false.
      met_params%hflux_is_downward = .true.

      met_params%mass_fraction_rain_in_air = ""
      met_params%mass_fraction_graupel_in_air = ""
      met_params%mass_fraction_snow_in_air = ""

      met_params%mass_fraction_cloud_condensed_water_in_air = "cloudwater"
      met_params%mass_fraction_cloud_ice_in_air = ""

      met_params%cloud_fraction = "3D_cloudcover"
!..get grid parameters from field identification
! set as long as sortfield still is called
    case('gfs_grib_filter_fimex')
      met_params%manual_level_selection = .true.
      met_params%xwindv = 'x_wind_pl'
      met_params%ywindv = 'y_wind_pl'
      met_params%xwind10mv = 'x_wind_10m'
      met_params%ywind10mv = 'y_wind_10m'
      met_params%pottempv = 'air_temperature_pl'
      met_params%temp_is_abs = .true.
      met_params%sigmav = ''
      met_params%ptopv = ''
      met_params%apv = 'ap'
      met_params%bv = 'b'
      met_params%sigmadotv = ''
      met_params%psv = 'surface_air_pressure'
!        mslpv = 'air_pressure_at_sea_level'
      met_params%precaccumv = ''
      met_params%precstratiaccumv = ''
!.. non accumulated precipitation rates in m/s
      met_params%precstrativrt = 'precipitation_flux'
      met_params%precconvrt = ''
      met_params%xflux = 'downward_eastward_momentum_flux_in_air'
      met_params%xflux_is_accumulated = .true.
      met_params%yflux = 'downward_northward_momentum_flux_in_air'
      met_params%yflux_is_accumulated = .true.

      met_params%t2m = 'air_temperature_2m'
      met_params%z0 = 'surface_roughness_length'
      met_params%hflux = 'surface_upward_sensible_heat_flux'
      met_params%hflux_is_accumulated = .false.
      met_params%hflux_is_downward = .false.
      met_params%hbl = 'atmosphere_boundary_layer_thickness'


!..get grid parameters from field identification
! set as long as sortfield still is called
!..get grid parameters from field identification
    case('SLIM')
      met_params%manual_level_selection = .true.
      met_params%has_dummy_dim = .true.
      met_params%xwindv = 'x_wind_ml'
      met_params%ywindv = 'y_wind_ml'
      met_params%xwind10mv = 'x_wind_10m'
      met_params%ywind10mv = 'y_wind_10m'
      met_params%pottempv = 'air_temperature_ml'
      met_params%temp_is_abs = .true.
      met_params%sigmadotv = 'ga_etadot_105'
      met_params%psv = 'surface_air_pressure'
      met_params%apv = 'ap'
      met_params%bv = 'b'
      met_params%need_precipitation = .false.
    case default
      write(error_unit,*) "undefined grid.nctype: ", nctype
      ierr = 1
    end select
  end subroutine init_meteo_params

  pure logical function requires_precip_deaccumulation() result(req)
    req = (met_params%precaccumv /= '') .or. (met_params%precstratiaccumv /= '')
  end function

end module snapmetML
