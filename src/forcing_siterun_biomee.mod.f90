module md_forcing_biomee
  !////////////////////////////////////////////////////////////////
  ! Module containing treatment of forcing for BiomeE, linking
  ! what's obtained from R through SR biomee_f and what's needed by BiomeE.
  !----------------------------------------------------------------
  use, intrinsic :: iso_fortran_env, dp=>real64
  use md_params_core, only: ndayyear, nmonth, ndaymonth, kTkelvin, kfFEC
  implicit none

  private
  public climate_type, bioclim_type, bioclim

  public getclimate

  ! Number of years of the running means of the bioclimatic variables
  integer, public, parameter :: nyears_bioclim = 20

  ! Number of parameters
  integer, public, parameter :: nvars_forcing = 8

  type :: climate_type
    real    :: ppfd          ! mol m-2 s-1
    real    :: radiation     ! W m-2 (SW downwelling, computed from ppfd)
    real    :: TairK         ! air temperature,  K
    real    :: TairC         ! air temperature,  C
    real    :: vpd           ! vapor pressure deficit (Pa)
    real    :: rain          ! kgH2O m-2 s-1
    real    :: windU         ! wind velocity (m s-1)
    real    :: P_air         ! pa
    real    :: CO2           ! mol CO2/mol dry air
    real    :: RH            ! relative humidity (fraction < 1, computed from vpd and Tair)
    real    :: d13c_atm      ! atmospheric delta-13C isotopic signature, permil
  end type climate_type

  type :: bioclim_type
    ! Bioclimatic variables of the gridcell for the bioclimatic limits of the species (LPJ, Sitch et al., 2003):
    ! running means over the last nyears_bioclim years (the plain mean while fewer years have been added)
    real    :: tk_cold = 0.0   ! mean temperature of the coldest month, K
    real    :: gdd5    = 0.0   ! growing degree days above 5 deg C, K d
    integer :: nyears  = 0     ! number of years in the running means (at most nyears_bioclim)
  contains
    procedure :: reset    => bioclim_reset
    procedure :: add_year => bioclim_add_year
  end type bioclim_type

  ! Bioclimatic variables of the simulated gridcell (common to all its tiles), updated once a year by biomee_f
  type(bioclim_type), save :: bioclim

contains

  function getclimate( nt, ntstepsyear, forcing, climateyear_idx ) result ( out_climate )
    !////////////////////////////////////////////////////////////////
    ! This function invokes file format specific "sub-functions/routines"
    ! to read from NetCDF. This nesting is necessary because this 
    ! cannot be done file-specific in SR sofun, but can be done here
    ! as this module is compilation-specific (only for global simulations)
    !----------------------------------------------------------------
    ! arguments
    integer, intent(in) :: nt ! number of time steps
    integer, intent(in) :: ntstepsyear   ! number of time steps per year of model
    real(kind=dp),  dimension(nt,nvars_forcing), intent(in)  :: forcing  ! array containing all temporally varying forcing data
    integer, intent(in) :: climateyear_idx

    ! local variables
    integer :: idx_start, idx_end, it, forcing_years, idx

    ! function return variable
    type(climate_type), dimension(ntstepsyear) :: out_climate

    forcing_years = size(forcing(:, 1)) / ntstepsyear
    ! If we are simulating more years than the forcing array contains,
    ! We repeat the last year of the forcing.
    idx = MIN(climateyear_idx, forcing_years)

    idx_start = (idx - 1) * ntstepsyear + 1
    idx_end   = idx_start + ntstepsyear - 1

    ! This is to read from ORNL file
    out_climate%ppfd      = real(forcing(idx_start:idx_end, 1))
    out_climate%TairC     = real(forcing(idx_start:idx_end, 2))
    out_climate%TairK     = real(forcing(idx_start:idx_end, 2)) + kTkelvin
    out_climate%vpd       = real(forcing(idx_start:idx_end, 3))
    out_climate%rain      = real(forcing(idx_start:idx_end, 4))
    out_climate%windU     = real(forcing(idx_start:idx_end, 5))
    out_climate%P_air     = real(forcing(idx_start:idx_end, 6))
    out_climate%CO2       = real(forcing(idx_start:idx_end, 7)) * 1.0e-6

    out_climate%radiation = out_climate%ppfd / (kfFEC * 1.0e-6)

    do it=1,ntstepsyear
      out_climate(it)%RH  = calc_rh_vpd( out_climate(it)%vpd, (out_climate(it)%TairC) )
    end do

    out_climate%d13c_atm = real(forcing(idx_start:idx_end, 8))

  end function getclimate

  subroutine bioclim_reset(self)
    !////////////////////////////////////////////////////////////////
    ! Empties the running means of the bioclimatic variables
    !----------------------------------------------------------------
    class(bioclim_type), intent(inout) :: self

    self%tk_cold = 0.0
    self%gdd5    = 0.0
    self%nyears  = 0

  end subroutine bioclim_reset

  subroutine bioclim_add_year(self, climate, steps_per_day)
    !////////////////////////////////////////////////////////////////
    ! Adds the climate of one year to the running means of the
    ! bioclimatic variables
    !----------------------------------------------------------------
    class(bioclim_type), intent(inout) :: self
    type(climate_type), dimension(:), intent(in) :: climate ! one year (ndayyear * steps_per_day)
    integer, intent(in) :: steps_per_day

    ! local variables
    real, dimension(ndayyear) :: tk_day  ! daily mean temperature (K)
    real    :: tk_cold                   ! mean temperature of the coldest month of this year (K)
    real    :: gdd5                      ! growing degree days above 5 deg C of this year (K d)
    integer :: day, month, day0

    do day = 1, ndayyear
      tk_day(day) = sum(climate((day - 1) * steps_per_day + 1 : day * steps_per_day)%TairK) / steps_per_day
    end do

    tk_cold = huge(tk_cold)
    day0 = 0
    do month = 1, nmonth
      tk_cold = min(tk_cold, sum(tk_day(day0 + 1 : day0 + ndaymonth(month))) / ndaymonth(month))
      day0 = day0 + ndaymonth(month)
    end do

    gdd5 = sum(max(tk_day - (kTkelvin + 5.0), 0.0))

    self%nyears  = min(self%nyears + 1, nyears_bioclim)
    self%tk_cold = self%tk_cold + (tk_cold - self%tk_cold) / self%nyears
    self%gdd5    = self%gdd5    + (gdd5    - self%gdd5   ) / self%nyears

  end subroutine bioclim_add_year

  function calc_rh_vpd( vpd, tc ) result( rh )
    !////////////////////////////////////////////////////////////////////////
    ! Calculates vapor pressure deficit
    !-----------------------------------------------------------------------
    ! arguments
    real, intent(in)    :: vpd     ! vapor pressure deficit (Pa)
    real, intent(in)    :: tc      ! daily mean air temperature (deg C)

    ! function return variable
    real :: rh         ! relative humidity (fraction <1)

    ! local variables
    real :: esat       ! saturation water vapor pressure (Pa) at given air temperature

    esat = 611.0 * exp( (17.27 * tc)/(tc + 237.3) )

    rh = 1.0 - (vpd / esat)

  end function calc_rh_vpd


end module md_forcing_biomee

