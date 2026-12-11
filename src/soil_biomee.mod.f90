module md_soil_biomee
  !/////////////////////////////////////////////////////////////////////////
  ! The subroutines are from BiomeESS, the version used in Weng et al. 2016.
  ! This simulator can simulate evolutionarily stable strategy (ESS) of LMA
  ! and reproduce the forest succession patterns shown in Weng et al.,
  ! 2016 Global Change Biology along the graidient of temperature. 
  ! Code is adopted from BiomeE https://doi.org/10.5281/zenodo.7125963.
  !-------------------------------------------------------------------------
 use md_interface_in_biomee, only: inputs, MAX_LEVELS
 use md_vegetation_tile_biomee
 use md_sofunutils, only: calc_esat
 use md_forcing_biomee
 use, intrinsic :: ieee_arithmetic, only: ieee_is_nan

 implicit none
 private

! ------ public subroutines ---------
public :: SoilWaterDynamicsLayer, water_supply_layer

!---------------------------------
! ==== module data ===========================================================
real, public :: &
     cpw = 1952.0, & ! specific heat of water vapor at constant pressure
     clw = 4218.0, & ! specific heat of water (liquid)
     csw = 2106.0    ! specific heat of water (ice)

contains

    !========================================================================
    ! Water supply of each cohort from each soil layer, cc%WupL (kg H2O tree-1 step-1), for both photosynthesis
    ! options (Weng 2017-10-18, compute available water for photosynthesis): the uptake potential of the fine roots
    ! of each cohort in a layer, scaled down where all cohorts together would take more than frac_uptake_max of the
    ! plant-available water of the layer. The water is removed from the layers in SoilWaterDynamicsLayer(), as the
    ! transpiration of each cohort (cc%fast_fluxes%trsp) split by its cc%WupL.
    ! - limit_by_roots = .true. (gs_leuning, BiomeE): uptake potential from the fine root area, the root conductance
    !   Kw_root and the soil-root water potential difference dpsiSR, for all cohorts.
    ! - limit_by_roots = .false. (pmodel with water limitation): no root conductance limit, since the soil moisture
    !   stress function of the P-model represents the effect of soil moisture on GPP (and Kw_root is not calibrated
    !   for the P-model): frac_uptake_max of the plant-available water of a layer is shared by fine root area among
    !   the cohorts that take up water, i.e. with leaves and with water limitation (soilm_thetastar, soilm_betao);
    !   the other cohorts get none.
    !========================================================================
    subroutine water_supply_layer( vegn, limit_by_roots )
      type(vegn_tile_type), intent(inout) :: vegn
      logical, intent(in) :: limit_by_roots

      real, parameter :: frac_uptake_max = 0.25 ! max. fraction of the plant-available water of a layer taken up per step

    !----- local var --------------
      type(cohort_type),pointer :: cc
      real :: fWup(MAX_LEVELS)      ! fraction of the uptake potential that is supplied
      real :: freewater(MAX_LEVELS) ! plant-available water, kg H2O m-2
      real :: totWsup(MAX_LEVELS)   ! uptake potential of all cohorts per layer, kg H2O m-2 step-1 (pmodel: fine root area, m2 m-2)
      real :: thetaS(MAX_LEVELS) ! soil moisture index (0~1)
      real :: dpsiSR(MAX_LEVELS) ! pressure difference between soil water and root water, Pa
      integer :: i
      type(cohort_stack_item), pointer :: it

      freewater(:) = vegn%freewater_layers() ! kg H2O m-2 ground
      thetaS(:)    = vegn%thetaS_layers()

    !! Water supply from each layer
      do i=1, MAX_LEVELS ! Calculate water uptake potential layer by layer
         dpsiSR(i) = 1.5 *1.0e6 * thetaS(i)**2 ! Pa
         ! Layer allocation, water uptake capacity
         totWsup(i) = 0.0 ! Potential water uptake per layer by all cohorts
         it => vegn%cohorts()
         do while (associated(it))
            cc => it%cohort
            associate ( sp => cc%sp() )
            if (limit_by_roots) then
              cc%WupL(i) = cc%rootareaL(i)*sp%Kw_root*dpsiSR(i) * (inputs%step_seconds*h2o_molmass*1e-3) ! kg H2O tree-1 step-1
              totWsup(i) = totWsup(i) + cc%WupL(i) * cc%density ! water uptake per layer by all cohorts (kg H2O step-1 m-2 ground)
            else if (cc%status == LEAF_ON .and. sp%with_water_limitation()) then
              cc%WupL(i) = cc%rootareaL(i) ! m2root tree-1: only a weight (no root conductance limit)
              totWsup(i) = totWsup(i) + cc%WupL(i) * cc%density ! water uptake per layer by all cohorts (m2 root m-2 ground)
            else
              cc%WupL(i) = 0.0
              ! totWsup(i) = totWsup(i) + cc%WupL(i) * cc%density ! unneeded zero addition
            end if
            end associate
            it => it%next()
         end do
         ! adjust cc%WupL(i) according to available water
         fWup(i) = 0.0
         if (totWsup(i) > 0.0) then
           if (limit_by_roots) then
             fWup(i) = min(frac_uptake_max * freewater(i) / totWsup(i), 1.0) ! ratio of available soil water (kg H2O * step)
           else
             fWup(i) = frac_uptake_max * freewater(i) / totWsup(i) ! ratio of available soil water (kg H2O m-2 root)
           end if
         end if
         it => vegn%cohorts()
         do while (associated(it))
            cc => it%cohort
            cc%WupL(i) = fWup(i) * cc%WupL(i) ! kg H2O tree-1 step-1
            it => it%next()
         end do ! cohort for each layer
      enddo    ! all layers

     end subroutine water_supply_layer

    ! ============================================================================
    ! Weng, 2017-10-27
    subroutine SoilWaterDynamicsLayer(forcing,vegn)    !outputs
    !     All of inputs, the unit of water is 'mm',
    !     soil moisture (soil water content) is a ratio
      use md_params_core, only: kR

      type(vegn_tile_type), intent(inout) :: vegn
      type(climate_type),intent(in):: forcing

    !----- local var --------------
      type(cohort_type),pointer :: cc
      real    :: infiltration,W_deficit(MAX_LEVELS),W_add(MAX_LEVELS)
      real    :: Esoil      ! soil surface evaporation, kg m-2 s-1
      real    :: Rsoilabs   ! W/m2
      real    :: Hgrownd    ! Ground heat flux, W/m2
      real    :: TairK,TairC! temperature, K and C, respectively
      real    :: RH         ! relative humidity, ratio to the saturated (0~1)
      real    :: Dair       ! VPD, pa
      real    :: rhocp !
      real    :: H2OLv
      real    :: slope
      real    :: psyc
      real    :: Cmolar ! mole density of air (mol/m3)
      real    :: rsoil  ! s m-1
      real    :: raero
      real    :: wsupply
      real    :: WaterBudgetL(MAX_LEVELS) ! kg H2O m-2 ground per step
      real    :: lai_tile   ! leaf area index of the tile (m2 leaves per m2 ground)
      real    :: Eint       ! evaporation of rain intercepted by the canopy, kg m-2 step-1
      integer :: i
      type(cohort_stack_item), pointer :: it

      ! Water uptaken by roots, per timestep
      WaterBudgetL = 0.0
      lai_tile = 0.0
      it => vegn%cohorts()
      do while (associated(it))
          cc => it%cohort
          lai_tile = lai_tile + cc%leafarea() * cc%density
          ! Compare with soil water
          ! cc%W_supply() = sum(cc%WupL(:))
          ! cc%transp   = min(cc%transp,cc%W_supply())
          ! deduct from soil water pool
          wsupply = cc%W_supply()
          if(wsupply > 0.0) then
              WaterBudgetL(:) = WaterBudgetL(:) - cc%WupL(:)/wsupply * cc%fast_fluxes%trsp * cc%density
          endif

          it => it%next()
      end do ! all cohorts

    !! Soil surface evaporation
      ! Read light extinction computed previously:
      Rsoilabs = forcing%radiation * vegn%f_light_forest_floor

    !    thermodynamic parameters for air

          Hgrownd = 0.0
          TairK = forcing%TairK
          TairC = forcing%TairC
          rhocp = cp * 1.0e3 * forcing%P_air * kMa * 1e-3 / (kR * TairK)
          H2OLv = H2oLv0 - 2.365e3 * TairC
          RH = forcing%RH  ! Check forcing's unit of humidity
          Dair  = calc_esat(TairC)*(1.0 - RH)
          slope = (calc_esat(TairC+0.1)-calc_esat(TairC))/0.1
          psyc = forcing%P_air * cp * 1.0e3 * kMa / (H2OLv * h2o_molmass)
          Cmolar = forcing%P_air/(kR * TairK) ! mole density of air (mol/m3)
          rsoil = exp(8.206-4.255*inputs%params_tile%FLDCAP) ! s m-1, Liu Yanlan et al. 2017, PNAS
          !Rsoil=3.0E+10 * (FILDCP-vegn%wcl(1))**16 ! Kondo et al. 1990
          !rsoil=7500 * exp(-50.0*vegn%wcl(1))  ! s m-1
          raero = 50./(forcing%windU + 0.2)
    !     latent heat flux into air from soil
    !           Eleaf(ileaf)=1.0*
    !     &     (slope*Y*Rnstar(ileaf)+rhocp*Dair/(rbH_L+raero))/    !2* Weng 0215
    !     &     (slope*Y+psyc*(rswv+rbw+raero)/(rbH_L+raero))
          Esoil=(slope*Rsoilabs + rhocp*Dair/raero)/ &
                (slope + psyc*(1.0+rsoil/raero)) *   &
                max(vegn%wcl(1),0.0)/inputs%params_tile%FLDCAP ! (vegn%wcl(1)-ws0)/(FLDCAP-ws0)

      !Calculate Esoil, kg m-2 step-1
      vegn%evap = min(Esoil/H2OLv * inputs%step_seconds, 0.2*vegn%wcl(1) * thksl(1) *1000.) ! kg m-2 step-1
      !vegn%wcl(1) = vegn%wcl(1) - vegn%evap/(thksl(1) *1000.)
      WaterBudgetL(1) = WaterBudgetL(1) - vegn%evap

    !! Interception: the canopy holds up to canopy_storage (mm per unit LAI) of the rain of a time step, which
    !  evaporates in the same time step, at most at the Priestley-Taylor rate of the shortwave radiation absorbed by
    !  the canopy (1.26 slope / (slope + psyc) Rcan / lambda; little at high latitudes in winter). It does not reach the
    !  soil, and is reported with the soil evaporation (vegn%evap: output Evap). canopy_storage NaN: no interception.
      Eint = 0.0
      if (.not. ieee_is_nan(inputs%params_tile%canopy_storage)) then
        Eint = min(forcing%rain * inputs%step_seconds, &                  ! case when all rain is intercepted
                   inputs%params_tile%canopy_storage * lai_tile, &        ! case when rain fully fills interception storage (and)
                   1.26 * slope / (slope + psyc) * &                      ! case when limited energy to evaporate limits amount that does not eventually infiltrate
                   forcing%radiation * (1.0 - vegn%f_light_forest_floor) / H2OLv * inputs%step_seconds)
        Eint = max(Eint, 0.0)
      endif

    !! soil water infiltration by precipitation
      vegn%precp = forcing%rain * inputs%step_seconds
      vegn%evap  = vegn%evap + Eint
      infiltration =  forcing%rain * inputs%step_seconds - Eint
      if(infiltration > 0.0)then
         do i=1, MAX_LEVELS
            W_deficit(i) = (inputs%params_tile%FLDCAP - vegn%wcl(i)) * thksl(i)*1000.0
            W_add(i) = min(infiltration, W_deficit(i))
            infiltration = infiltration - W_add(i)
            !vegn%wcl(i) = vegn%wcl(i) + W_add(i)/(thksl(i)*1000.0)
            WaterBudgetL(i) = WaterBudgetL(i) + W_add(i)

            if(infiltration<=0.0) exit
         enddo
      endif
      vegn%runoff = infiltration ! mm step-1

      ! Total soil water
      vegn%wcl(:) = vegn%wcl(:) +  WaterBudgetL(:)/(thksl(:)*1000.0)

    end subroutine SoilWaterDynamicsLayer

end module md_soil_biomee



