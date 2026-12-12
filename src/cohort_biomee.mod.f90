module md_cohort
  !////////////////////////////////////////////////////////////////
  ! Derived type for modeling Biomee cohorts
  !----------------------------------------------------------------
  use md_interface_in_biomee, only: inputs, params_species_biomee, MAX_LEVELS
  use md_params_core, only: pi
  use md_orgpool
  use md_common_fluxes

  ! define data types and constants
  implicit none
  private
  !=============== Public types ===========================================================
  public :: cohort_type

  !=============== Public subroutines =====================================================


  integer, public, parameter :: LEAF_OFF                 = 0   ! phenology
  integer, public, parameter :: LEAF_ON                  = 1   ! phenology
  integer, public, parameter :: PT_C3                    = 0   ! physiology types
  integer, public, parameter :: PT_C4                    = 1   ! physiology types

  !=============== Cohort level data type =============================================================
  type :: cohort_type

    !======================== State
    ! The cohort state contains cohort properties which persist from year to years

    !===== Metadata
    integer :: layer      = 1            ! the layer of this cohort (numbered from top, top layer=1)
    integer :: firstlayer = 0            ! 0 = never been in the first layer; 1 = at least one year in first layer
    integer :: species    = 1            ! vegetation species

    !===== Population structure
    real :: density       = 0.0          ! density of vegetation, tree m-2
    real :: deathrate     = 0.0          ! Deathrate (0 to 1) of the original cohort. Only set for cohorts in the killed list.
    real :: age           = 0.0          ! age of cohort, years
    real :: topyear       = 0.0          ! number of years the cohort is in top layer

    !===== Biological prognostic variables (i.e. state variables)
    real    :: gdd        = 0.0          ! growing degree-day (phenology)
    integer :: ndm        = 0            ! days since leaf-off (dormant days; phenology of deciduous species)
    integer :: status     = LEAF_OFF     ! growth status of plant
    real :: leaf_age      = 0.0          ! leaf age (years)

    !===== Organic pools, kg tree-1
    type(orgpool) :: pleaf               ! leaf biomass
    type(orgpool) :: proot               ! fine root biomass
    type(orgpool) :: psapw               ! sapwood biomass
    type(orgpool) :: pwood               ! heartwood (non-living) biomass
    type(orgpool) :: pseed               ! biomass put aside for future progeny
    type(orgpool) :: plabl               ! labile pool, temporary storage of N and C

    !===== Nitrogen model related variables (persistent from year to year), kg C tree-1
    real    :: bl_max     = 0.0          ! Max. leaf biomass
    real    :: br_max     = 0.0          ! Max. fine root biomass

    !=================== Temporary variables
    ! Contrary to the state variables, temporary variables are reset every step, day, or year (as appropriate).

    !===== Fast step fluxes, kg timestep-1 tree-1
    type(common_fluxes) :: fast_fluxes
    real    :: resl               = 0.0           ! leaf respiration
    real    :: resr               = 0.0           ! root respiration

    !===== Daily fluxes, kg day-1 tree-1
    type(common_fluxes) :: daily_fluxes
    real    :: C_growth           = 0.0           ! Carbon gain since last growth
    real    :: N_growth           = 0.0           ! Nitrogen used for plant tissue growth
    real    :: resg               = 0.0           ! growth respiration

    !===== Annual fluxes, kg yr-1 tree-1
    type(common_fluxes) :: annual_fluxes
    real    :: NPPleaf            = 0.0           ! C allocated to leaf
    real    :: NPProot            = 0.0           ! C allocated to root
    real    :: NPPwood            = 0.0           ! C allocated to wood
    real    :: m_turnover         = 0.0           ! C turnover due to tissue turnover

    !===== Annual maxima, kg tree-1
    real    :: leafC_max          = 0.0           ! maximum leaf C of the year (of the daily and end-of-year states)

    !===== Water uptake-related variables
    real    :: WupL(MAX_LEVELS)   = 0.0           ! normalized vertical distribution of uptake

    !===== Memory variables used for computing deltas
    real    :: DBH_ys            = 0.0            ! DBH at the begining of a year (growing season)
    real    :: BA_ys             = 0.0            ! Basal area at the beginning og a year
    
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

      procedure NSNmax
      procedure leafarea
      procedure leafarea_max
      procedure crownarea
      procedure height
      procedure dbh
      procedure W_supply
      procedure rootareaL
      procedure lai
      procedure basal_area
      procedure volume
      procedure merge_in
      procedure layerfrac
      procedure sp

      !========== Other member procedures

      procedure reset_cohort_fluxes
      procedure rescale_annual
      procedure init_bl_max_br_max
      procedure can_be_merged_with

  end type cohort_type

contains

  !----------------------------------------------------------------
  ! Derived variables
  !----------------------------------------------------------------

  pure function sp(self) result(res)
    ! Returns the species parameters
    type(params_species_biomee) :: res
    class(cohort_type), intent(in) :: self

    res = inputs%params_species(self%species)
  end function sp

  pure function NSNmax(self) result(res)
    ! NSNmax
    real :: res
    class(cohort_type), intent(in) :: self

    ! Local variable
    type(params_species_biomee) :: sp

    sp = self%sp()

    res = sp%fNSNmax * &
            (self%bl_max / (sp%CNleaf0 * sp%leafLS) + self%br_max / sp%CNroot0)
  end function NSNmax

  pure function dbh(self) result(res)
    ! Diameter at breast height, m
    ! Allometry equation from Ray Dybzinski et al. 2011 and Forrior et al. in review
    real :: res
    class(cohort_type), intent(in) :: self

    ! Local variable
    type(params_species_biomee) :: sp
    real :: btot

    btot = max(0.0001, self%pwood%c12 + self%psapw%c12)
    sp = self%sp()

    res = (btot / sp%alphaBM) ** ( 1.0/sp%thetaBM )
  end function dbh

  pure function height(self) result(res)
    ! Vegetation height, m
    ! Allometry equation from Ray Dybzinski et al. 2011 and Forrior et al. in review
    real :: res
    class(cohort_type), intent(in) :: self

    ! Local variable
    type(params_species_biomee) :: sp

    sp = self%sp()

    res = sp%alphaHT * self%dbh() ** sp%thetaHT
  end function height

  pure function crownarea(self) result(res)
    ! Crown area, m2 tree-1
    ! Allometry equation from Ray Dybzinski et al. 2011 and Forrior et al. in review
    real :: res
    class(cohort_type), intent(in) :: self

    ! Local variable
    type(params_species_biomee) :: sp

    sp = self%sp()

    res = sp%alphaCA * self%dbh() ** sp%thetaCA
  end function crownarea

  pure function leafarea(self) result(res)
    ! Total area of leaves, m2 tree-1
    real :: res
    class(cohort_type), intent(in) :: self

    ! Local variable
    type(params_species_biomee) :: sp

    sp = self%sp()

    res = self%pleaf%c12 / sp%LMA
  end function leafarea

  pure function leafarea_max(self) result(res)
    ! Maximum area of leaves of the year (leafarea() of leafC_max), m2 tree-1
    real :: res
    class(cohort_type), intent(in) :: self

    ! Local variable
    type(params_species_biomee) :: sp

    sp = self%sp()

    res = self%leafC_max / sp%LMA
  end function leafarea_max

  pure function W_supply(self) result(res)
    ! Potential water uptake rate per unit time per tree
    real :: res
    class(cohort_type), intent(in) :: self

    res = sum(self%WupL(:))
  end function W_supply

  pure function rootareaL(self, level) result(res)
    ! Root length per layer, m of root/m
    real :: res
    integer, intent(in) :: level
    class(cohort_type), intent(in) :: self

    ! Local variable
    type(params_species_biomee) :: sp

    sp = self%sp()

    res = rootarea(self) * sp%root_frac(level)
  end function rootareaL

  pure function rootarea(self) result(res)
    ! Total fine root area per tree
    real :: res
    class(cohort_type), intent(in) :: self

    ! Local variable
    type(params_species_biomee) :: sp

    sp = self%sp()

    res  = self%proot%c12 * sp%SRA
  end function rootarea

  pure function lai(self) result(res)
    ! Leaf area index: surface of leaves per m2 of crown
    real :: res
    class(cohort_type), intent(in) :: self

    res = self%leafarea() / self%crownarea() !(cohort%crownarea() *(1.0-sp%internal_gap_frac))
  end function lai

  pure function basal_area(self) result(res)
    ! Tree basal area, m2 tree-1
    real :: res
    class(cohort_type), intent(in) :: self

    res = pi/4 * self%dbh() * self%dbh()
  end function basal_area

  pure function volume(self) result(res)
    ! Tree basal volume, m3 tree-1
    real :: res
    class(cohort_type), intent(in) :: self
    ! Local variable
    type(params_species_biomee) :: sp

    sp = self%sp()

    res = (self%psapw%c12 + self%pwood%c12) / sp%rho_wood
  end function volume

  pure function layerfrac(self) result(res)
    ! Fraction of layer area occupied by this cohort
    real :: res
    class(cohort_type), intent(in) :: self

    res = self%density * self%crownarea()
  end function layerfrac

  !----------------------------------------------------------------
  ! Cohort interaction procedures
  !----------------------------------------------------------------

  pure subroutine merge_in(self, other)
    !////////////////////////////////////////////////////////////////
    ! Merge cohort 'other' into this cohort ('sef')
    ! The pools and density of 'self' are updated with an average of both cohorts.
    ! 'other' is not modified and should be destroyed after calling this function.
    !---------------------------------------------------------------
    class(cohort_type), intent(inout) :: self
    type(cohort_type), intent(in) :: other
    real :: x1, x2 ! normalized relative weights

    if (other%density > 0.0 .or. self%density > 0.0) then

      x1 = other%density / (other%density + self%density)
      x2 = self%density / (other%density + self%density)

      ! update number of individuals in merged cohort
      self%density = other%density + self%density

      ! Average pools
      self%pleaf = other%pleaf * x1 + self%pleaf * x2
      self%proot = other%proot * x1 + self%proot * x2
      self%psapw = other%psapw * x1 + self%psapw * x2
      self%pwood = other%pwood * x1 + self%pwood * x2
      self%pseed = other%pseed * x1 + self%pseed * x2
      self%plabl = other%plabl * x1 + self%plabl * x2

      ! Annual maxima (per tree)
      self%leafC_max = other%leafC_max * x1 + self%leafC_max * x2

      ! Cohort age
      self%age = x1 * other%age + x2 * self%age
      self%topyear = x1 * other%topyear + x2 * self%topyear
    endif

  end subroutine merge_in

  pure subroutine reset_cohort_fluxes(self)
    !////////////////////////////////////////////////////////////////
    ! Reset cohort temporary data (used yearly)
    !---------------------------------------------------------------
    class(cohort_type), intent(inout) :: self

    ! Save last year's values
    self%DBH_ys        = self%dbh()       ! _ys: year start
    self%BA_ys         = basal_area(self) ! _ys: year start

    self%WupL(:)       = 0.0

    self%N_growth      = 0.0
    self%N_growth      = 0.0

    self%resl          = 0.0
    self%resr          = 0.0
    self%resg          = 0.0

    self%fast_fluxes   = common_fluxes()

    ! Reset daily
    self%daily_fluxes  = common_fluxes()

    ! annual
    self%annual_fluxes = common_fluxes()
    self%NPPleaf       = 0.0
    self%NPProot       = 0.0
    self%NPPwood       = 0.0

    self%m_turnover    = 0.0
    self%deathrate     = 0.0

    ! annual maxima
    self%leafC_max     = 0.0
  end subroutine reset_cohort_fluxes

  pure subroutine rescale_annual(self, scale)
    !////////////////////////////////////////////////////////////////
    ! Rescale the sums and maxima of the year so far, which are per plant, when the same plants are represented
    ! by a different density (scale = old density / new density). Their amounts per ground area do not change.
    !---------------------------------------------------------------
    class(cohort_type), intent(inout) :: self
    real, intent(in) :: scale
    type(common_fluxes) :: annual_fluxes

    call annual_fluxes%add(self%annual_fluxes, scale)
    self%annual_fluxes = annual_fluxes
    self%NPPleaf       = self%NPPleaf    * scale
    self%NPProot       = self%NPProot    * scale
    self%NPPwood       = self%NPPwood    * scale
    self%m_turnover    = self%m_turnover * scale
    self%leafC_max     = self%leafC_max  * scale
  end subroutine rescale_annual

  function can_be_merged_with(self, other) result(res)
    !////////////////////////////////////////////////////////////////
    ! Check if the conditions for merging this cohort with cohort 'other' are met.
    ! To cohorts can be merged if they belong to the same species and layer, and have roughly the same size.
    !---------------------------------------------------------------
    class(cohort_type), intent(in) :: self
    type(cohort_type), intent(in) :: other
    logical :: res

    ! Local variables
    logical :: sameSpecies, sameLayer, sameSize, sameSizeTree, sameSizeGrass
    real :: self_dbh, other_dbh, dbh_diff

    self_dbh = self%dbh()
    other_dbh = other%dbh()
    dbh_diff = abs(self_dbh - other_dbh)

    associate (spdata => inputs%params_species)

      sameSpecies  = self%species == other%species

      sameLayer    = (self%layer == other%layer) .or. &
              ((spdata(self%species)%lifeform == 0) .and. &
                      (spdata(other%species)%lifeform == 0) .and. &
                      (self%layer > 1 .and. other%layer > 1))

      sameSizeTree = (spdata(self%species)%lifeform == 1).and.(spdata(other%species)%lifeform ==1) .and.( & ! both must be trees
              (self_dbh >  0.05 .and. dbh_diff <= 0.009) .or. &                                           ! above 5cm if DBH diff <= 1cm (actually 0.9cm)
              (self_dbh <= 0.05 .and. (dbh_diff/(self_dbh + other_dbh) < 0.09 ).or. (dbh_diff < 0.001)))   ! below 5cm if DBH diff <= 20% or <1mm (actually <=18%)

      ! Grasses: not the seedlings of this year, whose age would be averaged with that of older plants (the density of
      ! grasses is only reset at leaf-on if age > 0.5), and not plants with leaves on with dormant ones (merge_in() keeps
      ! the status of self)
      sameSizeGrass= (spdata(self%species)%lifeform == 0) .and. &
              (spdata(other%species)%lifeform == 0) .and. &
              self%status == other%status .and. &
              min(self%age, other%age) > 0.5 .and. &
              dbh_diff <= 0.09 * (self_dbh + other_dbh)                                                   ! if DBH diff <= 20% (actually <=18%), as small trees

      sameSize = sameSizeTree .or. sameSizeGrass

      res = sameSpecies .and. sameLayer .and. sameSize

    end associate

  end function

  !----------------------------------------------------------------
  ! Other helper functions
  !----------------------------------------------------------------

  pure subroutine init_bl_max_br_max( self )
    !////////////////////////////////////////////////////////////////
    ! Derive bl_max and br_max from crownarea
    !---------------------------------------------------------------
    class(cohort_type), intent(inout) :: self

    ! Local variable
    type(params_species_biomee) :: sp
    real :: crownarea ! Cache variable

    sp = self%sp()

    crownarea = self%crownarea()

    ! calculations of bl_max and br_max are used as target values for leaf and
    ! root growth. They affect how much carbon is pulled from NSC towards growth
    self%bl_max = sp%LMA   * sp%LAImax        * crownarea / self%layer  
    self%br_max = sp%phiRL * sp%LAImax/sp%SRA * crownarea / self%layer

  end subroutine init_bl_max_br_max

end module md_cohort
