module md_vegetation_tile_biomee
  !////////////////////////////////////////////////////////////////
  ! Definition of 'vegn_tile_type', the highest level type containing tile level variables and cohort list.
  ! Code adopted from BiomeE https://doi.org/10.5281/zenodo.7125963.
  !----------------------------------------------------------------
  use md_interface_in_biomee
  use md_interface_out_biomee
  use md_params_core
  use md_orgpool
  use md_common_fluxes
  use md_cohort
  use md_cohort_linked_list
  use md_forcing_biomee, only: bioclim
  use, intrinsic :: iso_c_binding, only: c_double
  use, intrinsic :: ieee_arithmetic, only: ieee_is_nan

  ! define data types and constants
  implicit none
  !=============== Public types ===========================================================
  public :: params_species_biomee, cohort_type, vegn_tile_type, dampended_forcing_type

  !=============== Parameters ======================================================
  ! Maximum number of cohorts in the annual cohort output and the restart state (there could be more but they
  ! would not be reported). Must equal BIOMEE_NCOHORTMAX in src/wrappersc.c.
  ! (50 until rsofun 5.1.0.9002: missed up to 99% of the stems (seedling cohorts) of D-BEN gridcells, which had up to 58 cohorts.)
  ! This is also maximum number of cohorts that can reproduce in a year.
  integer, public, parameter :: NCohortMax = 300

  !===== Model
  integer, public, parameter :: NLAYERS_MAX = 9     ! maximum number of canopy layers to be considered


  type :: dampended_forcing_type
    logical :: initialized = .true.
    real :: co2  = 0.0
    real :: vpd  = 0.0
    real :: temp = 0.0
    real :: patm = 0.0
    real :: par  = 0.0
  end type dampended_forcing_type

  type :: vegn_tile_type
    ! Linked list of cohorts.
    ! Cohorts should not assumed to be ranked in any specific order.
    ! Use sort_cohorts_by_height() or implement a method following the same principle if needed.
    type(cohort_stack), private :: cohort_list
    ! Linked list of killed cohort fractions. It is empied at the end of each year.
    ! Contrary to cohort_list, this list may have duplicated uid as one cohort from cohort_stack may spawn multiple fractions placed in killed_fraction_list.
    ! Each fraction coming from the same initial cohort have the same uid as that cohort (which explains why they may not be unique).
    type(cohort_stack), private :: killed_fraction_list

    !===== Metadata
    real    :: age = 0.0           ! tile age
    integer, private :: lu_index   ! Which land use (LU) this tile represents. Given as the index in 'init_lu' array.

    !========================= Cohort aggreation ===========================!
    ! Attention: variables aggregated from cohorts are only usable after having run aggregate_pools_across_cohorts()
    real             :: density                            ! density (tree/m2)
    real, private    :: LAI                                ! leaf area index (surface of leaves per m2 of ground/tile)
    real, private    :: CAI                                ! crown area index (surface of the projected crown mer m2 of ground/tile)
    real, private    :: DBH
    real, private    :: density12
    real, private    :: DBH12
    real, private    :: QMD12
    real, private    :: MaxAge
    real, private    :: MaxVolume
    real, private    :: MaxDBH

    !===== Organic pools (cohort aggregation), kg m-2
    type(orgpool) :: pleaf                    ! leaf biomass
    type(orgpool) :: proot                    ! root biomass
    type(orgpool) :: psapw                    ! sapwood biomass
    type(orgpool) :: pwood                    ! heartwood (non-living) biomass
    type(orgpool) :: pseed                    ! biomass put aside for future progeny
    type(orgpool) :: plabl                    ! labile pool, temporary storage of N and C

    !===== C fluxes (cohort aggregation), kg yr-1 m-2
    real, private    :: NPPL                  ! NPP leaf
    real, private    :: NPPW                  ! NPP wood

    !=====  Soil carbon fluxes due to death (cohort aggregation), kg yr-1 m-2
    real, private    :: c_deadtrees           ! plant to soil C flux due to mortality
    real, private    :: n_deadtrees           ! plant to soil N flux due to mortality (kg N m-2 yr-1)
    real, private    :: m_turnover            ! C turnover due to mortality and tissue turnover

    !=====  Daily fluxes (cohort aggregation), kg day-1 m-2
    type(common_fluxes), private :: daily_fluxes

    !=====  Annual fluxes (cohort aggregation), kg yr-1 m-2
    type(common_fluxes), private :: annual_fluxes

    !========================= Tile level variables ===========================!
    !===== Soil organic pools, kg m-2
    ! renamed: metabolicL, metabolicN -> psoil_fs; structuralL, structuralN -> psoil_sl; MicrobialC, MicrobialN -> pmicr
    type(orgpool) :: psoil_fs        ! soil organic matter, fast turnover (= litter)
    type(orgpool) :: psoil_sl        ! soil organic matter, slow turnover
    type(orgpool) :: pmicr           ! microbial biomass

    !===== Inorganic pools, kg m-2
    type(orgpool) :: inorg                        ! Mineral N/C pool

    !===== Soil water pool, m3 /m3
    real    :: wcl(MAX_LEVELS)              ! volumetric soil water content for each layer (in m3 H2O / m3 soil volume)

    !=====  Averaged quantities for PPA phenology
    ! Note, these fields do not follow the usual annual cycle (january-january)
    ! so they are not reset in zero_diagnostics
    real    :: tk_daily           = 0.0           ! 24h average temperature (Kelvin)
    real    :: tk_pheno           = 0.0           ! smoothed canopy air temperature for phenology (Kelvin)
    real    :: tc_soil            = 0.0           ! Daily soil temperature in (deg C)

    !===== Annual C/N allocation to seed and non-seed, kg m-2 yr-1
    type(orgpool)    :: totSeed           ! Total seed
    type(orgpool)    :: totNewC           ! New cohort (all compartments but seed)

    !=====  N-related fluxes
    real    :: totC
    real    :: totN
    real    :: annualN            ! annual available N in a year
    real    :: Nloss_yr           ! annual N loss
    real    :: N_P2S_yr           ! N turnover (plant to soil) (kg N m-2 yr-1)

    !=====  Memory
    real    :: initialN0          ! initial available N (kg N m-2)

    !=====  Fast fluxes, kg m-2 timestep-1
    real    :: rh                                 ! soil carbon lost to the atmosphere
    !=====  Soil water fluxes, kg H2O m-2 timestep-1
    real    :: evap                               ! Evaporation
    real    :: runoff                             ! Water runoff of the tile
    real    :: precp                              ! Precipitation
    real    :: f_light_forest_floor               ! Fraction of light reaching forest floor, used to compute evaporation

    !=====  Daily fluxes, kg day-1 m-2
    real, private    :: dailyRh
    real, private    :: dailyPrcp
    real, private    :: dailyEvap
    real, private    :: dailyRoff

    !=====  Annual fluxes, kg yr-1 m-2
    real, private    :: annualRh
    real, private    :: annualPrcp
    real, private    :: annualEvap
    real, private    :: annualRoff

    ! Scrap variable used by gpp()
    type(dampended_forcing_type) :: dampended_forcing
    ! Scrap variables used to compute tsoil
    real, dimension(:), allocatable   :: dtemp_pvy          ! daily temperature of previous year (deg C)
    real, dimension(:), allocatable   :: wscal_pvy          ! daily Cramer-Prentice-Alpha of previous year (unitless)
    real, dimension(ndayyear)         :: wscal_alldays

    !===== Reporting diagnostics
    real, dimension(nvars_annual_tile) :: out_annual_tile
    real, dimension(ndayyear, nvars_daily_tile) :: out_daily_tile
    real, dimension(NCohortMax, nvars_annual_cohorts) :: out_annual_cohorts 
    
  contains

    !========= Derived variables
    ! Variables which are function of any state or temporary variable defined above.
    ! They can be used like any normal variable except that they are followed by parenthesis
    ! (indicating that they are being evaluated every time).
    ! The advantage is that they cannot be out-of-sync with the underlying data.
    ! One might think that this will increase the number of operations, but it is impossible to tell
    ! as the compiler may or may not optimize the compiled code in such a way that function calls are avoided.
    ! On the opposite, more structure and constrains in the code give the compiler more opportunities for optimizations and
    ! so far, the use of functions has actually sped up the execution time quite a lot.
    procedure thetaS_Layer2
    procedure thetaS_layers
    procedure freewater_layers
    procedure soilwater
    procedure pplant
    procedure psoil

    !========= Cohort management

    procedure n_cohorts
    procedure create_cohort
    procedure sort_cohorts_by_height
    procedure sort_cohorts_by_uid
    procedure shut_down
    procedure thin_cohort
    procedure reduce
    procedure relayer
    procedure kill_lowdensity_cohorts

    !========= Diagnostic methods

    procedure annual_diagnostics
    procedure annual_diagnostics_post_mortality
    procedure daily_diagnostics
    procedure hourly_diagnostics
    procedure zero_diagnostics

    !========= Cohort list accessors

    procedure cohorts
    procedure, private :: killed_cohort_fractions

    !========= Public helper methods

    procedure plant2soil
    procedure initialize_vegn_tile
    procedure recover_species
    procedure :: aggregate_pools_across_cohorts
    procedure :: lu_props
    procedure :: export_restart_state

    !========= Private helper methods

    procedure, private :: recover_N_balance
    procedure, private :: merge_cohorts
    procedure, private :: split_cohort
    procedure, private :: zero_daily_diagnostics
    procedure, private :: kill_cohort
    procedure, private :: seed_init_cohort
    procedure, private :: is_recovery_template

  end type vegn_tile_type

contains

  !----------------------------------------------------------------
  ! Derived variables
  !----------------------------------------------------------------

  pure real function soilwater(self)
    !////////////////////////////////////////////////////////////////
    ! Soil water, kg m-2 in root zone
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(in) :: self

    soilwater  = SUM(self%wcl(:)*thksl(:)*1000.0) ! in m*1000 = m3/m2 *1000 = kg/m2

  end function soilwater

  pure real function thetaS_Layer2(self)
    !////////////////////////////////////////////////////////////////
    ! Moisture index of soil layer 2 (0.05-0.5 m), as in BiomeE (Weng et al.):
    ! (ws - wiltpt)/(fldcap - wiltpt), (NOTE: not bounded to [0, 1])
    ! [Legacy function for SOMdecomposition and soil temperature.]
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(in) :: self

    thetaS_Layer2 = (self%wcl(2) - inputs%params_tile%WILTPT) &
            / (inputs%params_tile%FLDCAP - inputs%params_tile%WILTPT)

  end function thetaS_Layer2

  pure function thetaS_layers(self) result(res)
    !////////////////////////////////////////////////////////////////
    ! Moisture index of each soil layer: plant-available water relative to its capacity,
    ! (ws - wiltpt)/(fldcap - wiltpt), bounded below by 0 (soil evaporation can dry layer 1 below WILTPT), not above
    ! Used for the water supply (water_supply_layer()) and the water limitation of the P-model (gpp())
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(in) :: self
    real, dimension(MAX_LEVELS) :: res

    res(:) = max(0.0, (self%wcl(:) - inputs%params_tile%WILTPT) &
            / (inputs%params_tile%FLDCAP - inputs%params_tile%WILTPT))

  end function thetaS_layers

  pure function freewater_layers(self) result(res)
    !////////////////////////////////////////////////////////////////
    ! Plant-available water (above WILTPT) of each soil layer, in kg H2O m-2 (mm)
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(in) :: self
    real, dimension(MAX_LEVELS) :: res

    res(:) = max(0.0, (self%wcl(:) - inputs%params_tile%WILTPT) * thksl(:) * 1000.0)

  end function freewater_layers

  pure function pplant(self) result(res)
    !////////////////////////////////////////////////////////////////
    ! Plant pools
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(in) :: self
    type(orgpool) :: res

    res = self%plabl + self%pseed + self%pleaf + self%proot + self%psapw + self%pwood

  end function pplant

  pure function psoil(self) result(res)
    !////////////////////////////////////////////////////////////////
    ! Soil pools
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(in) :: self
    type(orgpool) :: res

    res = self%pmicr + self%psoil_fs + self%psoil_sl + self%inorg

  end function psoil

  !----------------------------------------------------------------
  ! Cohort management
  !----------------------------------------------------------------

  function n_cohorts(self) result(res)
    !////////////////////////////////////////////////////////////////
    ! Returns the current number of cohorts
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(in) :: self
    integer :: res

    res = self%cohort_list%length()
  end function n_cohorts

  subroutine split_cohort(self, item, fraction)
    !////////////////////////////////////////////////////////////////
    ! Split a cohort into two. The initial cohort gets scaled by (1 - fraction),
    ! while a newly created cohort, inserted in the cohort list, gets the complement (fraction).
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self
    type(cohort_stack_item), pointer, intent(in) :: item
    real, intent(in) :: fraction

    ! Local variable
    type(cohort_stack_item), pointer :: new

    new => item%clone(same_uid = .false.)   ! initializes new%uid_internal as 0
    new%cohort%density = item%cohort%density * fraction
    call self%cohort_list%insert_item(new)  ! upon insertion uid is created if uid_internal == 0
    item%cohort%density = item%cohort%density - new%cohort%density
  end subroutine split_cohort

  function merge_cohorts(self, c1, c2) result(next_item)
    !////////////////////////////////////////////////////////////////
    ! Merge cohort c2 into c1 and return item following c2
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self
    type(cohort_stack_item), pointer, intent(inout) :: c1, c2
    type(cohort_stack_item), pointer :: next_item


    call c1%cohort%merge_in(c2%cohort)
    next_item => self%cohort_list%destroy_item(c2)
  end function merge_cohorts

  function cohorts(self) result(head_cohort)
    !////////////////////////////////////////////////////////////////
    ! Return the head of the cohort list for iteration purpose.
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(in) :: self
    type(cohort_stack_item), pointer :: head_cohort

    head_cohort => self%cohort_list%head()
  end function cohorts

  function killed_cohort_fractions(self) result(head_cohort)
    !////////////////////////////////////////////////////////////////
    ! Return the head of the killed cohort list for iteration purpose.
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(in) :: self
    type(cohort_stack_item), pointer :: head_cohort

    head_cohort => self%killed_fraction_list%head()
  end function killed_cohort_fractions

  function thin_cohort(self, item, fraction) result(next_item)
    !////////////////////////////////////////////////////////////////
    ! Thin the provided cohort by applying a deathrate = 'fraction'.
    ! By default fraction = 1.0, which means that the whole cohort disappears.
    !
    ! Implementation details:
    ! This creates a new cohort in 'killed_fraction_list' with nindivis = cohort%nindivis * fraction
    ! And the original cohort is the complement: nindivis = cohort%nindivis * (1-fraction)
    ! If fraction is 0, nothing happens.
    ! If fraction is 1, the cohort is moved from cohorts to killed_cohort_fractions.
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self
    type(cohort_stack_item), pointer, intent(inout) :: item
    real, optional, intent(in) :: fraction
    type(cohort_stack_item), pointer :: next_item

    ! Local variables
    type(cohort_stack_item), pointer :: killed
    real :: frac

    frac = 1.0
    if (present(fraction)) frac = fraction

    if (frac <= 0.0) then
      next_item => null()
    elseif (frac >= 1.0) then
      next_item => self%kill_cohort(item)
    else
      killed => item%clone(same_uid = .true.)   ! uses same uid for killed
      killed%cohort%density = item%cohort%density * frac
      killed%cohort%deathrate = frac
      call self%killed_fraction_list%insert_item(killed)
      item%cohort%density = item%cohort%density - killed%cohort%density
      next_item => item%next()
    end if
  end function thin_cohort

  subroutine shut_down(self)
    !////////////////////////////////////////////////////////////////
    ! Free all allocated memory
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self

    call self%cohort_list%destroy_all()
    call self%killed_fraction_list%destroy_all()
    if (allocated(self%dtemp_pvy)) deallocate(self%dtemp_pvy)
    if (allocated(self%wscal_pvy)) deallocate(self%wscal_pvy)
  end subroutine shut_down

  pure function get_height(item) result(res)
    !////////////////////////////////////////////////////////////////
    ! Get height
    !---------------------------------------------------------------
    type(cohort_stack_item), intent(in) :: item
    real :: res

    res = item%cohort%height()
  end function get_height

  subroutine sort_cohorts_by_height(self, increasing)
    !////////////////////////////////////////////////////////////////
    ! Sort cohorts by height
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self
    logical, intent(in) :: increasing

    call self%cohort_list%sort(increasing, get_height)

  end subroutine sort_cohorts_by_height

  pure function get_uid(item) result(res)
    !////////////////////////////////////////////////////////////////
    ! Get uid
    !---------------------------------------------------------------
    type(cohort_stack_item), intent(in) :: item
    real :: res

    res = real(item%uid())
  end function get_uid

  subroutine sort_cohorts_by_uid(self, increasing)
    !////////////////////////////////////////////////////////////////
    ! Sorts cohorts by uid
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self
    logical, intent(in) :: increasing

    call self%cohort_list%sort(increasing, get_uid)

  end subroutine sort_cohorts_by_uid

  function create_cohort(self) result(new_item)
    !////////////////////////////////////////////////////////////////
    ! Create and insert a new cohort at the head of the list and return its pointer.
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self
    type(cohort_stack_item), pointer :: new_item

    new_item => create_item()
    call self%cohort_list%insert_item(new_item)

  end function create_cohort

  function kill_cohort(self, item) result(next_item)
    !////////////////////////////////////////////////////////////////
    ! Move item to killed_cohort_fractions and return pointer to next
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self
    type(cohort_stack_item), pointer, intent(inout) :: item
    type(cohort_stack_item), pointer :: next_item

    item%cohort%deathrate = 1.0
    next_item => self%cohort_list%detach_item(item)
    call self%killed_fraction_list%insert_item(item)
  end function kill_cohort

  subroutine relayer( self )
    !////////////////////////////////////////////////////////////////
    ! Arrange crowns into canopy layers according to their height and
    ! crown areas.
    ! We fill each layer until the maximum density is reached (layer_vegn_cover),
    ! before starting a new layer.
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self ! input cohorts

    ! ---- local constants
    real, parameter :: layer_vegn_cover = 1.0   ! i.e. max 1m2 vegetation per m2 ground

    ! local variables
    integer :: L        ! layer index (top-down)
    real    :: frac     ! fraction of the layer covered so far by the canopies
    real    :: fraction ! fraction to split off

    type(cohort_stack_item), pointer :: it  ! iterator

    ! We sort the cohorts be decreasing height (important to do it here!)
    call self%sort_cohorts_by_height(.false.)

    L = 1
    frac = 0.0

    ! For each cohort present in the old list
    it => self%cohorts()
    do while (associated(it))

      ! We set the layer
      it%cohort%layer = L
      if (L == 1) then
        it%cohort%firstlayer = 1
      endif

      if ( &
              L < NLAYERS_MAX .and. &! We check if L < NLAYERS_MAX as we do not want to create more layers than the max specified amount.
                      it%cohort%layerfrac() > layer_vegn_cover - frac &
              ) then
        ! If the current cohort does not fit in the remaining fraction on the layer,
        ! we add a copy of the cohort to the new cohort list

        fraction = (layer_vegn_cover - frac) / it%cohort%layerfrac()
        call self%split_cohort(it, fraction)

        ! We keep it as we want to continue processing it at the next iteration
        ! Since the current layer is filled-up, we open-up a new fraction
        L = L + 1
        frac = 0.0
      else
        ! Otherwise, we have used-up the whole cohort, we update the current layer fraction and insert the current cohort
        frac = frac + it%cohort%layerfrac()
        it => it%next()
      end if

    end do

  end subroutine relayer

  subroutine reduce( self )
    !////////////////////////////////////////////////////////////////
    ! Merge similar cohorts in a tile
    ! Code from BiomeE-Allocation
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self

    ! local variables
    type(cohort_stack_item), pointer :: it1
    type(cohort_stack_item), pointer :: it2

    ! This sort is not technically necessary, but is helpful for debugging
    !call self%sort_cohorts_by_uid(.true.)

    it1 => self%cohorts()
    do while (associated(it1))
      it2 => it1%next()
      do while (associated(it2))
        if (it1%cohort%can_be_merged_with(it2%cohort)) then
          it2 => self%merge_cohorts(it1, it2)
          call it1%cohort%init_bl_max_br_max()
        else
          it2 => it2%next()
        end if
      end do
      it1 => it1%next()
    end do

  end subroutine reduce


  subroutine kill_lowdensity_cohorts( self, mindensity )
    !////////////////////////////////////////////////////////////////
    ! Remove cohorts that have (almost) fully died and update tile
    ! Code from BiomeE-Allocation
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self
    real, intent(in) :: mindensity ! trees/m2
    ! local variables
    logical :: at_least_one_survivor

    type(cohort_stack_item), pointer :: it

    at_least_one_survivor = .FALSE.

    ! We first check that we won't kill all the cohorts
    it => self%cohorts()
    do while (associated(it))
      if (it%cohort%density > mindensity) then
        at_least_one_survivor = .TRUE.
        exit
      end if
      it => it%next()
    enddo

    ! If at least one cohort survives, we kill the low density ones
    ! Otherwise er do not kill anyone.
    if (at_least_one_survivor) then
      it => self%cohorts()
      do while (associated(it))
        if (it%cohort%density > mindensity) then
          it => it%next()
        else
          ! if the density is below the threshold, we kill it.
          it => self%thin_cohort(it)
        end if
      end do
    end if
  end subroutine kill_lowdensity_cohorts

  !----------------------------------------------------------------
  ! Diagnostic methods
  !----------------------------------------------------------------

  subroutine zero_diagnostics(self)
    !////////////////////////////////////////////////////////////////
    ! Reset annual all diagnostic variables
    !---------------------------------------------------------------

    ! for annual update
    class(vegn_tile_type), intent(inout) :: self

    ! local variables
    type(cohort_stack_item), pointer :: it !iterator

    ! daily
    call self%zero_daily_diagnostics()

    ! annual
    self%annual_fluxes = common_fluxes()
    self%annualPrcp   = 0.0
    self%annualEvap   = 0.0
    self%annualRoff   = 0.0
    self%annualRh     = 0.0
    self%N_P2S_yr     = 0.0
    self%annualN      = 0.0
    self%Nloss_yr     = 0.0
    self%n_deadtrees  = 0.0
    self%c_deadtrees  = 0.0
    self%m_turnover   = 0.0
    self%totseed      = orgpool() ! initializes with zero
    self%totNewC      = orgpool() ! initializes with zero


    ! We reset the cohorts internal state
    it => self%cohorts()
    do while (associated(it))
      call it%cohort%reset_cohort_fluxes()
      it => it%next()
    end do

    ! We clear the list of killed cohort fractions
    call self%killed_fraction_list%destroy_all()

  end subroutine zero_diagnostics

  subroutine zero_daily_diagnostics(self)
    ! Reset dauly diagnostic variables
    class(vegn_tile_type), intent(inout) :: self

    self%daily_fluxes = common_fluxes() ! initializes with zero
    self%dailyRh   = 0.0
    self%dailyPrcp = 0.0
    self%dailyEvap = 0.0
    self%dailyRoff = 0.0

  end subroutine zero_daily_diagnostics

  subroutine hourly_diagnostics(self)
    !////////////////////////////////////////////////////////////////
    ! Updates sub-daily cohort and tile-level variables and takes running daily sums
    !---------------------------------------------------------------
    use md_interface_in_biomee, only: inputs

    class(vegn_tile_type), intent(inout) :: self

    ! local variables
    type(cohort_type), pointer :: cc
    type(cohort_stack_item), pointer :: it

    self%age = self%age + inputs%dt_fast_yr

    it => self%cohorts()
    do while (associated(it))
      cc => it%cohort

      ! cohort daily
      call cc%daily_fluxes%add(cc%fast_fluxes)

      ! Reset fast fluxes
      cc%fast_fluxes = common_fluxes()

      it => it%next()
    enddo

    self%dailyRh     = self%dailyRh      + self%rh
    self%dailyEvap   = self%dailyEvap    + self%evap
    self%dailyRoff   = self%dailyRoff    + self%runoff
    self%dailyPrcp   = self%dailyPrcp    + self%precp

  end subroutine hourly_diagnostics


  subroutine daily_diagnostics(self, iyears, idoy, daily_reporting)
    !////////////////////////////////////////////////////////////////
    ! Updates daily tile-level variables and takes running annual sums
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self
    integer, intent(in) :: iyears, idoy
    logical, intent(in) :: daily_reporting

    ! local variables
    type(cohort_type), pointer :: cc
    type(cohort_stack_item), pointer :: it

    it => self%cohorts()
    do while (associated(it))
      cc => it%cohort

      ! running annual sum
      call cc%annual_fluxes%add(cc%daily_fluxes)
      call self%daily_fluxes%add(cc%daily_fluxes, cc%density)

      ! running annual maximum (state at the end of the previous day; the end-of-year state is added in
      ! annual_diagnostics)
      cc%leafC_max = max(cc%leafC_max, cc%pleaf%c12)

      ! Reset daily variables
      cc%daily_fluxes = common_fluxes()

      it => it%next()
    enddo

    if (daily_reporting) then
      call self%aggregate_pools_across_cohorts()

      self%out_daily_tile(idoy, DAILY_TILE_YEAR       ) = iyears
      self%out_daily_tile(idoy, DAILY_TILE_DOY        ) = idoy
      self%out_daily_tile(idoy, DAILY_TILE_TK         ) = self%tk_daily
      self%out_daily_tile(idoy, DAILY_TILE_TKSOIL      ) = self%tc_soil + kTkelvin
      self%out_daily_tile(idoy, DAILY_TILE_PRCP       ) = self%dailyPrcp
      self%out_daily_tile(idoy, DAILY_TILE_SOIL_W     ) = self%soilwater()
      self%out_daily_tile(idoy, DAILY_TILE_TRSP       ) = self%daily_fluxes%trsp
      self%out_daily_tile(idoy, DAILY_TILE_EVAP       ) = self%dailyEvap
      self%out_daily_tile(idoy, DAILY_TILE_RUNOFF     ) = self%dailyRoff
      self%out_daily_tile(idoy, DAILY_TILE_WS1        ) = self%wcl(1)*thksl(1) * 1000
      self%out_daily_tile(idoy, DAILY_TILE_WS2        ) = self%wcl(2)*thksl(2) * 1000
      self%out_daily_tile(idoy, DAILY_TILE_WS3        ) = self%wcl(3)*thksl(3) * 1000
      self%out_daily_tile(idoy, DAILY_TILE_LAI        ) = self%LAI
      self%out_daily_tile(idoy, DAILY_TILE_NPP        ) = self%daily_fluxes%NPP()
      self%out_daily_tile(idoy, DAILY_TILE_GPP        ) = self%daily_fluxes%GPP
      self%out_daily_tile(idoy, DAILY_TILE_RESP       ) = self%daily_fluxes%Resp
      self%out_daily_tile(idoy, DAILY_TILE_RH         ) = self%dailyRh
      self%out_daily_tile(idoy, DAILY_TILE_NSC        ) = self%plabl%c12
      self%out_daily_tile(idoy, DAILY_TILE_SEED_C     ) = self%pseed%c12
      self%out_daily_tile(idoy, DAILY_TILE_LEAF_C     ) = self%pleaf%c12
      self%out_daily_tile(idoy, DAILY_TILE_ROOT_C     ) = self%proot%c12
      self%out_daily_tile(idoy, DAILY_TILE_SWC        ) = self%psapw%c12
      self%out_daily_tile(idoy, DAILY_TILE_HWC        ) = self%pwood%c12
      self%out_daily_tile(idoy, DAILY_TILE_NSN        ) = self%plabl%n14
      self%out_daily_tile(idoy, DAILY_TILE_SEED_N     ) = self%pseed%n14
      self%out_daily_tile(idoy, DAILY_TILE_LEAF_N     ) = self%pleaf%n14
      self%out_daily_tile(idoy, DAILY_TILE_ROOT_N     ) = self%proot%n14
      self%out_daily_tile(idoy, DAILY_TILE_SW_N       ) = self%psapw%n14
      self%out_daily_tile(idoy, DAILY_TILE_HW_N       ) = self%pwood%n14
      self%out_daily_tile(idoy, DAILY_TILE_MCRB_C     ) = self%pmicr%c12
      self%out_daily_tile(idoy, DAILY_TILE_FASTSOM    ) = self%psoil_fs%c12
      self%out_daily_tile(idoy, DAILY_TILE_SLOWSOM    ) = self%psoil_sl%c12
      self%out_daily_tile(idoy, DAILY_TILE_MCRB_N     ) = self%pmicr%n14
      self%out_daily_tile(idoy, DAILY_TILE_FS_N       ) = self%psoil_fs%n14
      self%out_daily_tile(idoy, DAILY_TILE_SL_N       ) = self%psoil_sl%n14
      self%out_daily_tile(idoy, DAILY_TILE_INORG_N    ) = self%inorg%n14
      self%out_daily_tile(idoy, DAILY_TILE_N_UPTK     ) = self%daily_fluxes%Nup
      self%out_daily_tile(idoy, DAILY_TILE_FAPAR      ) = 1.0 - self%f_light_forest_floor
    endif

    ! running annual sums
    self%annualRh   = self%annualRh   + self%dailyRh
    self%annualPrcp = self%annualPrcp + self%dailyPrcp
    self%annualEvap = self%annualEvap + self%dailyevap
    self%annualRoff = self%annualRoff + self%dailyRoff

    ! zero:
    call self%zero_daily_diagnostics()

  end subroutine daily_diagnostics


  subroutine annual_diagnostics(self, iyears, cohort_reporting)
    !////////////////////////////////////////////////////////////////
    ! Updates tile-level variables and populates annual output
    !---------------------------------------------------------------
    use md_interface_in_biomee, only: inputs

    class(vegn_tile_type), intent(inout) :: self
    integer, intent(in) :: iyears
    logical, intent(in) :: cohort_reporting

    ! local variables
    real :: treeG, fseed, fleaf, froot, fwood, dDBH, dBA
    real :: plantC, plantN, soilC, soilN
    type(cohort_type), pointer :: cc
    type(cohort_stack_item), pointer :: it
    integer :: i
    type(orgpool) :: pool

    i = 0
    ! We initialize years to 0, indicating a lack of data
    self%out_annual_cohorts(:, ANNUAL_COHORTS_YEAR) = 0

    ! Cohorts ouput
    it => self%cohorts()
    do while (associated(it))
      cc => it%cohort

      i = i + 1

      ! annual maximum, including the end-of-year state
      cc%leafC_max = max(cc%leafC_max, cc%pleaf%c12)

      if (cohort_reporting) then

        treeG     = cc%pseed%c12 + cc%NPPleaf + cc%NPProot + cc%NPPwood
        fseed     = cc%pseed%c12 / treeG
        fleaf     = cc%NPPleaf / treeG
        froot     = cc%NPProot / treeG
        fwood     = cc%NPPwood / treeG
        dDBH      = cc%dbh() - cc%DBH_ys !in m
        dBA       = cc%basal_area() - cc%BA_ys ! _ys: year start

        if (i <= NCohortMax) then

          self%out_annual_cohorts(i, ANNUAL_COHORTS_ID         ) = i
          self%out_annual_cohorts(i, ANNUAL_COHORTS_YEAR       ) = iyears
          self%out_annual_cohorts(i, ANNUAL_COHORTS_CID        ) = it%uid()
          self%out_annual_cohorts(i, ANNUAL_COHORTS_PFT        ) = cc%species
          self%out_annual_cohorts(i, ANNUAL_COHORTS_LAYER      ) = cc%layer
          self%out_annual_cohorts(i, ANNUAL_COHORTS_DENSITY    ) = cc%density * 10000   ! *10000 to convert in tree per ha
          self%out_annual_cohorts(i, ANNUAL_COHORTS_FLAYER     ) = cc%layerfrac()
          self%out_annual_cohorts(i, ANNUAL_COHORTS_DBH        ) = cc%dbh() * 100       ! *100 to convert m in cm
          self%out_annual_cohorts(i, ANNUAL_COHORTS_DDBH       ) = dDBH * 100           ! *100 to convert m in cm
          self%out_annual_cohorts(i, ANNUAL_COHORTS_HEIGHT     ) = cc%height()
          self%out_annual_cohorts(i, ANNUAL_COHORTS_AGE        ) = cc%age
          self%out_annual_cohorts(i, ANNUAL_COHORTS_BA         ) = cc%basal_area()
          self%out_annual_cohorts(i, ANNUAL_COHORTS_DBA        ) = dBA
          self%out_annual_cohorts(i, ANNUAL_COHORTS_ACROWN     ) = cc%crownarea()
          self%out_annual_cohorts(i, ANNUAL_COHORTS_ALEAF      ) = cc%leafarea()
          self%out_annual_cohorts(i, ANNUAL_COHORTS_NSC        ) = cc%plabl%c12
          self%out_annual_cohorts(i, ANNUAL_COHORTS_NSN        ) = cc%plabl%n14
          self%out_annual_cohorts(i, ANNUAL_COHORTS_SEED_C     ) = cc%pseed%c12
          self%out_annual_cohorts(i, ANNUAL_COHORTS_LEAF_C     ) = cc%pleaf%c12
          self%out_annual_cohorts(i, ANNUAL_COHORTS_ROOT_C     ) = cc%proot%c12
          self%out_annual_cohorts(i, ANNUAL_COHORTS_SW_C       ) = cc%psapw%c12
          self%out_annual_cohorts(i, ANNUAL_COHORTS_HW_C       ) = cc%pwood%c12
          self%out_annual_cohorts(i, ANNUAL_COHORTS_TREEG      ) = treeG
          self%out_annual_cohorts(i, ANNUAL_COHORTS_FSEED      ) = fseed
          self%out_annual_cohorts(i, ANNUAL_COHORTS_FLEAF      ) = fleaf
          self%out_annual_cohorts(i, ANNUAL_COHORTS_FROOT      ) = froot
          self%out_annual_cohorts(i, ANNUAL_COHORTS_FWOOD      ) = fwood
          self%out_annual_cohorts(i, ANNUAL_COHORTS_NPP        ) = cc%annual_fluxes%NPP()
          self%out_annual_cohorts(i, ANNUAL_COHORTS_GPP        ) = cc%annual_fluxes%GPP
          self%out_annual_cohorts(i, ANNUAL_COHORTS_RESP       ) = cc%annual_fluxes%Resp
          self%out_annual_cohorts(i, ANNUAL_COHORTS_N_UPTK     ) = cc%annual_fluxes%Nup
          self%out_annual_cohorts(i, ANNUAL_COHORTS_N_FIX      ) = cc%annual_fluxes%fixedN
          self%out_annual_cohorts(i, ANNUAL_COHORTS_DEATHRATE  ) = 0
          self%out_annual_cohorts(i, ANNUAL_COHORTS_N_LOSS     ) = 0
          self%out_annual_cohorts(i, ANNUAL_COHORTS_C_LOSS     ) = 0
          self%out_annual_cohorts(i, ANNUAL_COHORTS_SEED_N     ) = cc%pseed%n14
          self%out_annual_cohorts(i, ANNUAL_COHORTS_LEAF_N     ) = cc%pleaf%n14
          self%out_annual_cohorts(i, ANNUAL_COHORTS_ROOT_N     ) = cc%proot%n14
          self%out_annual_cohorts(i, ANNUAL_COHORTS_SW_N       ) = cc%psapw%n14
          self%out_annual_cohorts(i, ANNUAL_COHORTS_HW_N       ) = cc%pwood%n14
          self%out_annual_cohorts(i, ANNUAL_COHORTS_LEAF_C_MAX ) = cc%leafC_max
          self%out_annual_cohorts(i, ANNUAL_COHORTS_ALEAF_MAX  ) = cc%leafarea_max()
          
          ! print *, 'NSC,NSN', self%out_annual_cohorts(i, ANNUAL_COHORTS_NSC), self%out_annual_cohorts(i, ANNUAL_COHORTS_NSN), cc%plabl%c12, cc%plabl%n14
          ! print *, 'Seed', self%out_annual_cohorts(i, ANNUAL_COHORTS_SEED_C     ), cc%pseed%c12, cc%pseed%n14
          ! print *, 'Leaf', self%out_annual_cohorts(i, ANNUAL_COHORTS_LEAF_C     ), cc%pleaf%c12, cc%pleaf%n14
          ! print *, 'Root', self%out_annual_cohorts(i, ANNUAL_COHORTS_ROOT_C     ), cc%proot%c12, cc%proot%n14
          ! print *, 'sapw', self%out_annual_cohorts(i, ANNUAL_COHORTS_SW_C       ), cc%psapw%c12, cc%psapw%n14
          ! print *, 'heaw', self%out_annual_cohorts(i, ANNUAL_COHORTS_HW_C       ), cc%pwood%c12, cc%pwood%n14

        end if

      end if

      call self%annual_fluxes%add(cc%annual_fluxes, cc%density)

      it => it%next()

    enddo

    call self%aggregate_pools_across_cohorts()

    pool = self%pplant()
    plantC = pool%c12
    plantN = pool%n14
    pool = self%psoil()
    soilC = pool%c12
    soilN = pool%n14

    self%out_annual_tile(ANNUAL_TILE_YEAR            ) = iyears
    self%out_annual_tile(ANNUAL_TILE_CAI             ) = self%CAI
    self%out_annual_tile(ANNUAL_TILE_LAI             ) = self%LAI
    self%out_annual_tile(ANNUAL_TILE_DENSITY         ) = self%density * 10000   ! * 10000 to convert in indivs/ha
    self%out_annual_tile(ANNUAL_TILE_DBH             ) = self%DBH * 100         ! * 100 to convert in cm
    self%out_annual_tile(ANNUAL_TILE_DENSITY12       ) = self%density12 * 10000 ! * 10000 to convert in indivs/ha
    self%out_annual_tile(ANNUAL_TILE_DBH12           ) = self%DBH12 * 100       ! * 100 to convert in cm
    self%out_annual_tile(ANNUAL_TILE_QMD12           ) = self%QMD12 * 100       ! * 100 to convert in cm
    self%out_annual_tile(ANNUAL_TILE_NPP             ) = self%annual_fluxes%NPP()
    self%out_annual_tile(ANNUAL_TILE_GPP             ) = self%annual_fluxes%GPP
    self%out_annual_tile(ANNUAL_TILE_RESP            ) = self%annual_fluxes%Resp
    self%out_annual_tile(ANNUAL_TILE_RH              ) = self%annualRh
    self%out_annual_tile(ANNUAL_TILE_PRCP            ) = self%annualPrcp
    self%out_annual_tile(ANNUAL_TILE_SOIL_W          ) = self%SoilWater()
    self%out_annual_tile(ANNUAL_TILE_TRSP            ) = self%annual_fluxes%Trsp
    self%out_annual_tile(ANNUAL_TILE_EVAP            ) = self%annualEvap
    self%out_annual_tile(ANNUAL_TILE_RUNOFF          ) = self%annualRoff
    self%out_annual_tile(ANNUAL_TILE_PLANT_C         ) = plantC
    self%out_annual_tile(ANNUAL_TILE_SOIL_C          ) = SoilC
    self%out_annual_tile(ANNUAL_TILE_TOT_C           ) = self%totC
    self%out_annual_tile(ANNUAL_TILE_PLANT_N         ) = plantN
    self%out_annual_tile(ANNUAL_TILE_SOIL_N          ) = SoilN
    self%out_annual_tile(ANNUAL_TILE_TOT_N           ) = self%totN
    self%out_annual_tile(ANNUAL_TILE_NS_C            ) = self%plabl%c12
    self%out_annual_tile(ANNUAL_TILE_SEED_C          ) = self%pseed%c12
    self%out_annual_tile(ANNUAL_TILE_LEAF_C          ) = self%pleaf%c12
    self%out_annual_tile(ANNUAL_TILE_ROOT_C          ) = self%proot%c12
    self%out_annual_tile(ANNUAL_TILE_SW_C            ) = self%psapw%c12
    self%out_annual_tile(ANNUAL_TILE_HW_C            ) = self%pwood%c12
    self%out_annual_tile(ANNUAL_TILE_NSN             ) = self%plabl%n14
    self%out_annual_tile(ANNUAL_TILE_SEED_N          ) = self%pseed%n14
    self%out_annual_tile(ANNUAL_TILE_LEAF_N          ) = self%pleaf%n14
    self%out_annual_tile(ANNUAL_TILE_ROOT_N          ) = self%proot%n14
    self%out_annual_tile(ANNUAL_TILE_SW_N            ) = self%psapw%n14
    self%out_annual_tile(ANNUAL_TILE_HW_N            ) = self%pwood%n14
    self%out_annual_tile(ANNUAL_TILE_MCRB_C          ) = self%pmicr%c12
    self%out_annual_tile(ANNUAL_TILE_FASTSOM         ) = self%psoil_fs%c12
    self%out_annual_tile(ANNUAL_TILE_SLOWSOM         ) = self%psoil_sl%c12
    self%out_annual_tile(ANNUAL_TILE_MCRB_N          ) = self%pmicr%n14
    self%out_annual_tile(ANNUAL_TILE_FS_N            ) = self%psoil_fs%n14
    self%out_annual_tile(ANNUAL_TILE_SL_N            ) = self%psoil_sl%n14
    self%out_annual_tile(ANNUAL_TILE_INORG_N         ) = self%inorg%n14
    self%out_annual_tile(ANNUAL_TILE_N_FIX           ) = self%annual_fluxes%fixedN
    self%out_annual_tile(ANNUAL_TILE_N_UPTK          ) = self%annual_fluxes%Nup
    self%out_annual_tile(ANNUAL_TILE_NYRMIN          ) = self%annualN
    self%out_annual_tile(ANNUAL_TILE_NP2S            ) = 0
    self%out_annual_tile(ANNUAL_TILE_NLOSS           ) = self%Nloss_yr
    self%out_annual_tile(ANNUAL_TILE_TOTSEED_C       ) = 0
    self%out_annual_tile(ANNUAL_TILE_TOTSEED_N       ) = 0
    self%out_annual_tile(ANNUAL_TILE_SEEDLING_C      ) = 0
    self%out_annual_tile(ANNUAL_TILE_SEEDLING_N      ) = 0
    self%out_annual_tile(ANNUAL_TILE_MAX_AGE         ) = self%MaxAge
    self%out_annual_tile(ANNUAL_TILE_MAX_VOLUME      ) = self%MaxVolume
    self%out_annual_tile(ANNUAL_TILE_MAX_DBH         ) = self%MaxDBH
    self%out_annual_tile(ANNUAL_TILE_NPP_L           ) = self%NPPL
    self%out_annual_tile(ANNUAL_TILE_NPP_W           ) = self%NPPW
    self%out_annual_tile(ANNUAL_TILE_DEADTREES_N     ) = 0
    self%out_annual_tile(ANNUAL_TILE_DEADTREES_C     ) = 0
    self%out_annual_tile(ANNUAL_TILE_M_TURNOVER      ) = 0
    self%out_annual_tile(ANNUAL_TILE_C_TURNOVER_TIME ) = self%pwood%c12 / self%NPPW

    !print *, 'MCRB_C', self%out_annual_tile(ANNUAL_TILE_MCRB_C  ), self%pmicr%c12,    self%pmicr%n14
    !print *, 'FASTSOM', self%out_annual_tile(ANNUAL_TILE_FASTSOM ), self%psoil_fs%c12, self%psoil_fs%n14
    !print *, 'SLOWSOM', self%out_annual_tile(ANNUAL_TILE_SLOWSOM ), self%psoil_sl%c12, self%psoil_sl%n14
    !print *, 'INORG_N', self%out_annual_tile(ANNUAL_TILE_INORG_N ), self%inorg%n14

    ! Rebalance N (to compensate for the adjunction in vegn_N_uptake)
    if (inputs%params_siml%do_closedN_run) call self%recover_N_balance()

  end subroutine annual_diagnostics


  subroutine annual_diagnostics_post_mortality(self, cohort_reporting)
    !////////////////////////////////////////////////////////////////
    ! Updates tile-level variables and populates annual output after 
    ! reproduction and mortality processes
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self
    logical, intent(in) :: cohort_reporting

    ! local variables
    type(cohort_type), pointer :: cc
    type(cohort_stack_item), pointer :: it
    integer :: i
    type(orgpool) :: loss_fine, loss_coarse, dtot, dL, dL_fine, dL_coarse
    real :: dAleaf

    ! We go through each killed fraction of cohort and we map the fraction to the cohort
    ! it originated from (they have the same uid).
    it => self%killed_cohort_fractions()
    do while (associated(it))
      cc => it%cohort

      associate (sp => cc%sp())

        ! Carbon and Nitrogen from plants to soil pools        
        ! partition leaves into: dL = dL_fine+dL_coarse
        !    express leaf biomass loss (dL) as leaf area loss in order to define fraction
        !    of C,N that belongs to fine litter (metabolic) or coarse litter (structural):
        dAleaf = cc%leafarea() ! = cc%pleaf%c12/sp%LMA ! biomass of leaves / LMA == kg C/individual / kg C/m2leaf == m2leaf/individual
        dL     = cc%pleaf ! kg C,N per individual

        dL_fine = orgpool(&
          inputs%params_tile%LMAmin * dAleaf, &
          cc%pleaf%d13, &
          sp%LNbase * dAleaf &
        ) ! kg C,N per individual
        dL_coarse = dL - dL_fine  ! kg C,N per individual

        loss_coarse = dL_coarse + cc%pwood + cc%psapw            ! kg C,N per individual
        loss_fine   = dL_fine + cc%plabl + cc%pseed + cc%proot ! kg C,N per individual

      end associate

      ! transform these losses to litter pools directly into soil organic matter
      ! (multiply by density to have per ground area)
      call self%plant2soil(loss_coarse * cc%density, loss_fine * cc%density)

      dtot = (loss_coarse + loss_fine) * cc%density  ! kg C,N per m2 ground

      self%m_turnover   = self%m_turnover    + dtot%c12 ! We add C from dead trees to get the total turnover
      self%c_deadtrees  = self%c_deadtrees   + dtot%c12
      self%n_deadtrees  = self%n_deadtrees   + dtot%n14

      if (cohort_reporting) then
        do i = 1, NCohortMax
          if (int(self%out_annual_cohorts(i, ANNUAL_COHORTS_CID)) == it%uid()) then

            self%out_annual_cohorts(i, ANNUAL_COHORTS_DEATHRATE) = self%out_annual_cohorts(i, ANNUAL_COHORTS_DEATHRATE) &
                    + cc%deathrate
            self%out_annual_cohorts(i, ANNUAL_COHORTS_N_LOSS)    = self%out_annual_cohorts(i, ANNUAL_COHORTS_N_LOSS) &
                    + dtot%n14
            self%out_annual_cohorts(i, ANNUAL_COHORTS_C_LOSS)    = self%out_annual_cohorts(i, ANNUAL_COHORTS_C_LOSS) &
                    + dtot%c12

            exit
          end if
        end do
      end if

      it => it%next()
    enddo

    self%out_annual_tile(ANNUAL_TILE_NP2S       ) = self%N_P2S_yr
    self%out_annual_tile(ANNUAL_TILE_DEADTREES_N) = self%n_deadtrees
    self%out_annual_tile(ANNUAL_TILE_DEADTREES_C) = self%c_deadtrees
    self%out_annual_tile(ANNUAL_TILE_M_TURNOVER ) = self%m_turnover
    self%out_annual_tile(ANNUAL_TILE_TOTSEED_C  ) = self%totseed%c12
    self%out_annual_tile(ANNUAL_TILE_TOTSEED_N  ) = self%totseed%n14
    self%out_annual_tile(ANNUAL_TILE_SEEDLING_C ) = self%totNewC%c12
    self%out_annual_tile(ANNUAL_TILE_SEEDLING_N ) = self%totNewC%n14

  end subroutine annual_diagnostics_post_mortality

  !----------------------------------------------------------------
  ! Public helper methods
  !----------------------------------------------------------------

  subroutine plant2soil(self, loss_coarse, loss_fine)
    !////////////////////////////////////////////////////////////////
    ! Redistribute C and N from plants to vegetation soil pools
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self
    type(orgpool), intent(in) :: loss_coarse, loss_fine

    self%psoil_fs = self%psoil_fs + & 
            loss_fine   * inputs%params_tile%fsc_fine + &
            loss_coarse * inputs%params_tile%fsc_wood
    self%psoil_sl = self%psoil_sl + & 
            loss_fine   * (1.0 - inputs%params_tile%fsc_fine) + &
            loss_coarse * (1.0 - inputs%params_tile%fsc_wood)

    ! annual N from plants to soil and C turnover
    self%N_P2S_yr = self%N_P2S_yr + &
            loss_fine%n14 + &
            loss_coarse%n14

  end subroutine

  subroutine initialize_vegn_tile( self, lu_index )
    !////////////////////////////////////////////////////////////////////////
    ! Initialize vegetation tile and cohorts pools
    ! 'lu_index' parameter sets the eponym variable.
    !---------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self
    integer, intent(in) :: lu_index

    ! Local variables
    integer :: i, init_n_cohorts
    logical :: has_restart_state
    type(cohort_type), pointer :: cc

    ! Initialize lu_index
    self%lu_index = lu_index
    has_restart_state = .false.

    ! If it is an LU acception vegetation (typically anything else than urban), we add the cohorts matching the lu_index
    if (inputs%init_lu(lu_index)%vegetated) then

      ! Initialize plant cohorts
      init_n_cohorts = size(inputs%init_cohort)

      do i = 1, init_n_cohorts

        ! If this cohorts init does not belong to the land use type of this vegetation tile, we move on to the next item.
        ! If the cohort's registered lu_index is negative, it belongs to all LU types (except urban)
        if (inputs%init_cohort(i)%lu_index > 0 .and. self%lu_index /= inputs%init_cohort(i)%lu_index) cycle

        ! Bioclimatic limits: new cohorts (no restart state) are only seeded if their species can establish in the
        ! climate of the gridcell
        if (inputs%init_cohort(i)%restart_status < 0) then
          if (.not. inputs%params_species(inputs%init_cohort(i)%init_cohort_species)%can_establish( &
                  bioclim%tk_cold, bioclim%gdd5)) cycle ! cycle stops current iter and jumps to next i
        end if

        cc => self%seed_init_cohort(i)

        ! Other memory variables (needed for restarting a simulation)
        if (inputs%init_cohort(i)%restart_status >= 0) then
          cc%status = inputs%init_cohort(i)%restart_status
          has_restart_state = .true.
        end if

        if (inputs%init_cohort(i)%restart_layer > 0) then
          cc%layer = inputs%init_cohort(i)%restart_layer
          has_restart_state = .true.
        end if

        if (inputs%init_cohort(i)%restart_firstlayer >= 0) then
          cc%firstlayer = inputs%init_cohort(i)%restart_firstlayer
          has_restart_state = .true.
        end if

        if (.not. ieee_is_nan(inputs%init_cohort(i)%restart_gdd)) then
          cc%gdd = inputs%init_cohort(i)%restart_gdd
          has_restart_state = .true.
        end if

        if (.not. ieee_is_nan(inputs%init_cohort(i)%restart_ndm)) then
          cc%ndm = int(inputs%init_cohort(i)%restart_ndm)
          has_restart_state = .true.
        end if

        if (.not. ieee_is_nan(inputs%init_cohort(i)%restart_leaf_age)) then
          cc%leaf_age = inputs%init_cohort(i)%restart_leaf_age
          has_restart_state = .true.
        end if

        if (.not. ieee_is_nan(inputs%init_cohort(i)%restart_topyear)) then
          cc%topyear = inputs%init_cohort(i)%restart_topyear
          has_restart_state = .true.
        end if

        if (.not. ieee_is_nan(inputs%init_cohort(i)%restart_bl_max) .and. &
            .not. ieee_is_nan(inputs%init_cohort(i)%restart_br_max)) then
          cc%bl_max = inputs%init_cohort(i)%restart_bl_max
          cc%br_max = inputs%init_cohort(i)%restart_br_max
          has_restart_state = .true.
        else
          ! Cold starts still derive these targets from the initialized structure.
          call cc%init_bl_max_br_max()
        end if

      enddo

      ! Split initial layer in smaller layers (if it is full)
      if (.not. has_restart_state) call self%relayer() ! restart states do not need relayer(), they already carry layer assignments

    end if

    ! Initial Soil pools and environmental conditions
    self%psoil_fs%c12 = inputs%init_soil%init_fast_soil_C  ! fast soil carbon pool, (kg C/m2)
    self%psoil_sl%c12 = inputs%init_soil%init_slow_soil_C  ! slow soil carbon pool, (kg C/m2)
    self%psoil_fs%n14 = inputs%init_soil%init_fast_soil_N ! fast soil nitrogen pool, (kg N/m2)
    self%psoil_sl%n14 = inputs%init_soil%init_slow_soil_N ! slow soil nitrogen pool, (kg N/m2)
    self%inorg%n14    = inputs%init_soil%init_Nmineral     ! Mineral nitrogen pool, (kg N/m2)

    ! debug: adding microbial biomass initialisation
    self%pmicr = orgpool(inputs%init_soil%init_pmicr_C,   &
                         inputs%init_soil%init_pmicr_d13C, &
                         inputs%init_soil%init_pmicr_N)

    ! Initialize soil volumetric water content
    self%wcl = (/inputs%init_soil%init_wcl1, inputs%init_soil%init_wcl2, inputs%init_soil%init_wcl3/)

    ! Initialize initialN0, that is used for nitrogen workaround: keep the N in the system constant at this value
    self%initialN0 = inputs%init_soil%init_N0_ecosystem

    if (.not. ieee_is_nan(inputs%init_soil%restart_tk_pheno)) self%tk_pheno = inputs%init_soil%restart_tk_pheno 
    !if (.not. ieee_is_nan(inputs%init_soil%restart_vegn_gdd)) self%gdd      = inputs%init_soil%restart_vegn_gdd
    
    !call self%aggregate_pools_across_cohorts()
    !self%initialN0 =  self%totN

  end subroutine initialize_vegn_tile

  function seed_init_cohort( self, i ) result( cc )
    !////////////////////////////////////////////////////////////////////////
    ! Create a cohort with the species, density, age, and C and N pools
    ! of init_cohort(i) (without its restart state) and return it.
    !------------------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self
    integer, intent(in) :: i
    type(cohort_type), pointer :: cc

    ! Local variables
    type(cohort_stack_item), pointer :: new

    new => self%create_cohort()
    cc => new%cohort
    cc%species   = inputs%init_cohort(i)%init_cohort_species
    cc%density   = inputs%init_cohort(i)%init_cohort_density ! trees/m2
    cc%age       = inputs%init_cohort(i)%init_cohort_age ! years

    ! C pools
    cc%plabl%c12 = inputs%init_cohort(i)%init_cohort_nsc
    cc%psapw%c12 = inputs%init_cohort(i)%init_cohort_bsw
    cc%pwood%c12 = inputs%init_cohort(i)%init_cohort_bHW
    cc%pleaf%c12 = inputs%init_cohort(i)%init_cohort_bl
    cc%proot%c12 = inputs%init_cohort(i)%init_cohort_br
    cc%pseed%c12 = inputs%init_cohort(i)%init_cohort_seedC

    ! N pools
    cc%plabl%n14 = inputs%init_cohort(i)%init_cohort_nsc_n14
    cc%psapw%n14 = inputs%init_cohort(i)%init_cohort_bsw_n14
    cc%pwood%n14 = inputs%init_cohort(i)%init_cohort_bHW_n14
    cc%pleaf%n14 = inputs%init_cohort(i)%init_cohort_bl_n14
    cc%proot%n14 = inputs%init_cohort(i)%init_cohort_br_n14
    cc%pseed%n14 = inputs%init_cohort(i)%init_cohort_seedC_n14

  end function seed_init_cohort

  subroutine recover_species( self )
    !////////////////////////////////////////////////////////////////////////
    ! Species recovery (BiomeESS, vegn_species_recovery, Weng 2018): seed
    ! again, as at a cold start, the cohorts of init_cohort (rows without
    ! restart state) whose species has no cohort left in this tile and can
    ! establish in the climate of the gridcell (bioclimatic limits).
    ! A species whose cohorts all have a density at or below the threshold
    ! of the low-density cleanup (min_cohort_density) counts as died out:
    ! these cohorts are removed first. (The cleanup keeps such cohorts when
    ! no other cohort exceeds the threshold; their density then decays
    ! towards zero and their N per individual grows until it overflows.)
    ! The C and N of the new cohorts are taken from the slow soil pool, at
    ! most 99% of it (as in BiomeESS); what it cannot provide enters from
    ! outside the tile.
    !------------------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self

    ! Local variables
    logical, dimension(size(inputs%params_species)) :: has_cohort_above_mindensity, recovers
    type(cohort_stack_item), pointer :: it
    type(cohort_type), pointer :: cc
    real :: mindensity       ! trees/m2
    real :: added_c, added_n ! kg m-2
    integer :: i, sp_idx

    if (.not. inputs%init_lu(self%lu_index)%vegetated) return

    mindensity = max(0.0, inputs%params_siml%min_cohort_density) ! < 0: cleanup disabled

    ! 1) Species that still have a cohort above the density threshold in this tile
    has_cohort_above_mindensity = .false.
    it => self%cohorts()
    do while (associated(it))
      if (it%cohort%density > mindensity) has_cohort_above_mindensity(it%cohort%species) = .true.
      it => it%next()
    end do

    ! 2a) List species to seed again: rows of init_cohort selected as in initialize_vegn_tile()
    recovers = .false.
    do i = 1, size(inputs%init_cohort)
      if (.not. self%is_recovery_template(i)) cycle  ! cycle stops current iter and jumps to next i
      sp_idx = inputs%init_cohort(i)%init_cohort_species
      if (.not. has_cohort_above_mindensity(sp_idx)) recovers(sp_idx) = &
        inputs%params_species(sp_idx)%can_establish(bioclim%tk_cold, bioclim%gdd5)
    end do
    if (.not. any(recovers)) return

    ! 2b) Remove their remaining cohorts (all at or below the threshold); they go to the soil like other dead trees
    it => self%cohorts()
    do while (associated(it))
      if (recovers(it%cohort%species)) then
        it => self%thin_cohort(it)
      else
        it => it%next()
      endif
    end do

    ! 2c) Seed them again
    added_c = 0.0
    added_n = 0.0
    do i = 1, size(inputs%init_cohort)
      if (.not. self%is_recovery_template(i)) cycle  ! cycle stops current iter and jumps to next i
      if (.not. recovers(inputs%init_cohort(i)%init_cohort_species)) cycle  ! cycle stops current iter and jumps to next i

      cc => self%seed_init_cohort(i)
      call cc%init_bl_max_br_max()
      added_c = added_c + cc%density * (cc%plabl%c12 + cc%psapw%c12 + cc%pwood%c12 + &
                                        cc%pleaf%c12 + cc%proot%c12 + cc%pseed%c12)
      added_n = added_n + cc%density * (cc%plabl%n14 + cc%psapw%n14 + cc%pwood%n14 + &
                                        cc%pleaf%n14 + cc%proot%n14 + cc%pseed%n14)
    end do

    ! C and N balance
    self%psoil_sl%c12 = self%psoil_sl%c12 - min(max(0.0, 0.99 * self%psoil_sl%c12), added_c)
    self%psoil_sl%n14 = self%psoil_sl%n14 - min(max(0.0, 0.99 * self%psoil_sl%n14), added_n)

  end subroutine recover_species

  pure logical function is_recovery_template( self, i )
    !////////////////////////////////////////////////////////////////////////
    ! Whether row i of init_cohort is seeded again by recover_species() in
    ! this tile: i.e. it belongs to the land use (lu_index) of the tile (as in
    ! initialize_vegn_tile()) and has no restart state.
    !------------------------------------------------------------------------
    class(vegn_tile_type), intent(in) :: self
    integer, intent(in) :: i

    is_recovery_template = ( inputs%init_cohort(i)%lu_index <= 0 .or. self%lu_index == inputs%init_cohort(i)%lu_index) &
            .and. inputs%init_cohort(i)%restart_status < 0

  end function is_recovery_template

  subroutine export_restart_state(self, output_init_cohort, output_init_soil)
    !////////////////////////////////////////////////////////////////////////
    ! Export the current tile state in a format compatible with init_cohort
    ! and init_soil, including restart-only cohort and tile fields.
    !------------------------------------------------------------------------
    class(vegn_tile_type), intent(in) :: self
    real(kind=c_double), dimension(:, :), intent(out) :: output_init_cohort
    real(kind=c_double), dimension(:), intent(out) :: output_init_soil

    type(cohort_type), pointer :: cc
    type(cohort_stack_item), pointer :: it
    integer :: i

    i = 0
    it => self%cohorts()
    do while (associated(it) .and. i < size(output_init_cohort, 1))
      cc => it%cohort
      i = i + 1

      output_init_cohort(i, 1)  = cc%species
      output_init_cohort(i, 2)  = cc%density
      output_init_cohort(i, 3)  = cc%age
      output_init_cohort(i, 4)  = cc%pleaf%c12
      output_init_cohort(i, 5)  = cc%proot%c12
      output_init_cohort(i, 6)  = cc%psapw%c12
      output_init_cohort(i, 7)  = cc%pwood%c12
      output_init_cohort(i, 8)  = cc%pseed%c12
      output_init_cohort(i, 9)  = cc%plabl%c12
      output_init_cohort(i, 10) = cc%pleaf%n14
      output_init_cohort(i, 11) = cc%proot%n14
      output_init_cohort(i, 12) = cc%psapw%n14
      output_init_cohort(i, 13) = cc%pwood%n14
      output_init_cohort(i, 14) = cc%pseed%n14
      output_init_cohort(i, 15) = cc%plabl%n14
      output_init_cohort(i, 16) = self%lu_index
      output_init_cohort(i, 17) = cc%status
      output_init_cohort(i, 18) = cc%layer
      output_init_cohort(i, 19) = cc%firstlayer
      output_init_cohort(i, 20) = cc%gdd
      output_init_cohort(i, 21) = cc%leaf_age
      output_init_cohort(i, 22) = cc%topyear
      output_init_cohort(i, 23) = cc%bl_max
      output_init_cohort(i, 24) = cc%br_max
      output_init_cohort(i, 25) = cc%ndm

      it => it%next()
    end do

    output_init_soil(1)  = self%psoil_fs%c12
    output_init_soil(2)  = self%psoil_sl%c12
    output_init_soil(3)  = self%inorg%n14
    output_init_soil(4)  = inputs%init_soil%N_input
    output_init_soil(5)  = self%psoil_fs%n14
    output_init_soil(6)  = self%psoil_sl%n14
    output_init_soil(7)  = self%pmicr%c12
    output_init_soil(8)  = self%pmicr%d13
    output_init_soil(9)  = self%pmicr%n14
    output_init_soil(10) = self%wcl(1)
    output_init_soil(11) = self%wcl(2)
    output_init_soil(12) = self%wcl(3)
    output_init_soil(13) = self%initialN0
    output_init_soil(14) = self%tk_pheno
    !output_init_soil(15) = self%gdd ! previously we had a vegn%gdd, but use only cc%gdd

  end subroutine export_restart_state

  !----------------------------------------------------------------
  ! Private helper methods
  !----------------------------------------------------------------

  subroutine aggregate_pools_across_cohorts( self )
    !////////////////////////////////////////////////////////////////////////
    ! Update tile-level variables from aggration across living cohorts.
    !------------------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self

    ! local variables
    type(cohort_type), pointer :: cc
    type(cohort_stack_item), pointer :: it !iterator
    real :: dbh ! cache variable
    type(orgpool) :: total_pool

    ! State variables
    self%plabl = orgpool()
    self%pleaf = orgpool()
    self%proot = orgpool()
    self%psapw = orgpool()
    self%pwood = orgpool()
    self%pseed = orgpool()

    it => self%cohorts()
    do while (associated(it))
      cc => it%cohort

      ! organic pools
      self%plabl = self%plabl + cc%plabl * cc%density
      self%pleaf = self%pleaf + cc%pleaf * cc%density
      self%proot = self%proot + cc%proot * cc%density
      self%psapw = self%psapw + cc%psapw * cc%density
      self%pwood = self%pwood + cc%pwood * cc%density
      self%pseed = self%pseed + cc%pseed * cc%density

      it => it%next()

    enddo

    total_pool = self%pplant() + self%psoil() ! pplant requires updated pools: plabl,pseed,pleaf,proot,psapw,pwood and pmicr,psoil_fs,psoil_sl,inorg
    self%totC = total_pool%c12
    self%totN = total_pool%n14

    ! Derived quantities on tile level
    self%LAI          = 0.0
    self%CAI          = 0.0
    self%density      = 0.0
    self%DBH          = 0.0
    self%density12    = 0.0
    self%DBH12        = 0.0
    self%QMD12        = 0.0
    self%MaxAge       = 0.0
    self%MaxVolume    = 0.0
    self%MaxDBH       = 0.0
    self%NPPL         = 0.0
    self%NPPW         = 0.0
    self%m_turnover   = 0.0

    it => self%cohorts()
    do while (associated(it))
      cc => it%cohort

      self%NPPL         = self%NPPL          + cc%NPPleaf    * cc%density
      self%NPPW         = self%NPPW          + cc%NPPwood    * cc%density
      self%m_turnover   = self%m_turnover    + cc%m_turnover * cc%density

      self%CAI          = self%CAI      + cc%crownarea() * cc%density
      self%LAI          = self%LAI      + cc%leafarea()  * cc%density

      ! New tile outputs
      dbh = cc%dbh()
      self%DBH          = self%DBH      + dbh * cc%density
      self%density      = self%density  + cc%density

      if (dbh > 0.12) then
        self%DBH12      = self%DBH12     + dbh * cc%density
        self%density12  = self%density12 + cc%density
        self%QMD12  = self%QMD12 + dbh ** 2 * cc%density
      endif

      self%MaxAge    = MAX(cc%age, self%MaxAge)
      self%MaxVolume = MAX(cc%volume(), self%MaxVolume)
      self%MaxDBH    = MAX(dbh, self%MaxDBH)

      it => it%next()

    enddo

    if (self%density > 0.0) self%DBH   = self%DBH / self%density
    if (self%density12 > 0.0) self%DBH12 = self%DBH12 / self%density12
    if (self%density12 > 0.0) self%QMD12   = sqrt(self%QMD12 / self%density12)

  end subroutine aggregate_pools_across_cohorts

  function lu_props(self) result(res)
    !////////////////////////////////////////////////////////////////////////
    ! Return land use (LU) properties (from init_lu) for this tile
    !------------------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self
    type(init_lu_biomee) :: res

    res = inputs%init_lu(self%lu_index)
  end function lu_props

  subroutine recover_N_balance(self)
    !////////////////////////////////////////////////////////////////////////
    ! We scale the N pools to constrain the yearly N (soil + plant) to be constant.
    ! ATTENTION: this is a hack which leads to negative N pools...
    !------------------------------------------------------------------------
    class(vegn_tile_type), intent(inout) :: self
    real :: delta

    delta = self%totN - self%initialN0

    if (abs(delta) > 1e-6) then
      self%psoil_sl%n14 = self%psoil_sl%n14 - delta
      self%totN = self%initialN0
    endif
  end subroutine recover_N_balance

end module md_vegetation_tile_biomee
