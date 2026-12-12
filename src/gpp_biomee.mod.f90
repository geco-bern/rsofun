module md_gpp_biomee
  !////////////////////////////////////////////////////////////////
  ! Module containing a wrapper for using different photosynthesis
  ! schemes within BiomeE.
  ! Code for gs_leuning photosynthesis option is adopted from BiomeE https://doi.org/10.5281/zenodo.7125963.
  ! Code for pmodel photosynthesis option is for P-model (Stocker et al., 2020 GMD)
  !----------------------------------------------------------------
  use md_vegetation_tile_biomee
  use md_interface_in_biomee, only: inputs, MAX_LEVELS, thksl
  use md_soil_biomee, only: water_supply_layer
  use md_sofunutils, only: calc_esat

  implicit none

  private
  public gpp

contains

  subroutine gpp( forcing, vegn )
    !//////////////////////////////////////////////////////////////////////
    ! GPP
    ! Calculates light availability and photosynthesis for each cohort 
    ! and sets the following cohort-level variables:
    ! - An_op   
    ! - An_cl   
    ! - w_scale 
    ! - transp  
    ! - gpp     
    !
    ! Subroutines from BiomeE-Allocation
    !------------------------------------------------------------------------
    use md_forcing_biomee, only: climate_type
    use md_photosynth, only: pmodel, zero_pmodel, outtype_pmodel, calc_ftemp_inst_rd, calc_bigdelta
    use md_photosynth, only: calc_kphio_temp, calc_soilmstress
    use md_params_core, only: kTkelvin, kfFEC, c_molmass
    use md_sofunutils, only: dampen_variability
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan

    type(climate_type), intent(in):: forcing
    type(vegn_tile_type), intent(inout) :: vegn

    ! local variables used for BiomeE-Allocation part
    type(cohort_type), pointer :: cc
    type(cohort_stack_item), pointer :: it
    integer :: i
    real   :: rad_top                                      ! downward radiation at the top of the canopy, W/m2
    real   :: rad_net                                      ! net radiation absorbed by the canopy, W/m2
    real   :: TairC, TairK                                 ! air temperature, deg C and deg K
    real   :: cana_q                                       ! specific humidity in canopy air space, kg/kg
    real   :: cana_co2                                     ! co2 concentration in canopy air space, mol CO2/mol dry air
    real   :: p_surf                                       ! surface pressure, Pa
    real   :: water_supply                                 ! water supply per m2 of leaves
    real   :: fw, fs                                       ! wet and snow-covered fraction of leaves
    real   :: psyn                                         ! net photosynthesis, mol C/(m2 of leaves s)
    real   :: resp                                         ! leaf respiration, mol C/(m2 of leaves s)
    real   :: w_scale2, transp                             ! mol H20 per m2 of leaf per second
    real   :: f_light(nlayers_max+1)                       ! incident light fraction at top of a given layer (+1 to include the forest floor)
    real   :: LAIlayer(nlayers_max)                        ! leaf area index per layer, corrected for gaps (representative for the tree-covered fraction)
    real   :: accuCAI
    real   :: par                                          ! just for temporary use
    real, allocatable :: fapar_tree(:)                     ! tree-level fAPAR based on LAI within the crown
    real, dimension(nlayers_max) :: fapar_layer
    real, dimension(nlayers_max) :: cover_layer            ! crown area per ground area of each layer (more than 1 where crowns overlap)
    real, dimension(nlayers_max) :: f_overlap              ! light per crown area relative to the light per ground area of each layer

    ! local variables used for P-model part
    real :: kphio_temp
    logical :: pmodel_ok ! whether the P-model has a solution (see below)
    logical :: is_c4     ! whether the species has the C4 pathway (params_species column 'pt')
    type(outtype_pmodel) :: out_pmodel      ! list of P-model output variables

    ! local variables used for the water limitation of the P-model
    real, parameter :: chi_max_trsp = 0.95     ! max. ci/ca in the transpiration (avoids dividing by ca - ci = 0)
    real :: thetaS(MAX_LEVELS)                 ! plant-available water relative to its capacity (0: WILTPT, 1: FLDCAP), per layer
    real :: whc_soil                           ! plant-available water capacity of the soil, (FLDCAP - WILTPT) * 2 m, mm
    real :: soilmstress                        ! GPP reduction factor (unitless)
    real :: trsp_demand                        ! transpiration at the (water stressed) GPP, kg H2O tree-1 step-1

    allocate(fapar_tree(vegn%n_cohorts())) ! no need to deallocate
    fapar_layer(:) = 0.0
    cover_layer(:) = 0.0
    LAIlayer(:) = 0.0

    !-----------------------------------------------------------
    ! Canopy light absorption
    !-----------------------------------------------------------
    ! ! Calculate kappa according to sun zenith angle 
    ! kappa = extinct/max(cosz,0.01)

    ! Sum leaf area over cohorts in each crown layer -> LAIlayer(layer)
    i = 0
    it => vegn%cohorts()
    do while (associated(it))
      cc => it%cohort
      i = i + 1

      associate ( sp => cc%sp() )
      LAIlayer(cc%layer) = LAIlayer(cc%layer) + cc%leafarea() * cc%density / (1.0 - sp%internal_gap_frac)
      fapar_tree(i) = 1.0 - exp(-sp%kappa * cc%leafarea() / cc%crownarea())   ! at individual-level: cc%leafarea() represents leaf area index within the crown
      fapar_layer(cc%layer) = fapar_layer(cc%layer) + fapar_tree(i) * cc%crownarea() * cc%density
      cover_layer(cc%layer) = cover_layer(cc%layer) + cc%crownarea() * cc%density
      end associate
      it => it%next()
    end do

    ! The crowns of a layer cover at most the ground area when they are arranged (relayer(): at the end of the year and at
    ! leaf-on), but grow in between; grasses from seedling size to their full crown within a season. Where the crown
    ! area exceeds the ground area, the crowns share the light. (Otherwise the layer absorbs more than 100% of it.)
    f_overlap(:)   = 1.0 / max(1.0, cover_layer(:))
    fapar_layer(:) = fapar_layer(:) * f_overlap(:)

    ! Get light received at each crown layer as a fraction of top-of-canopy -> f_light(layer) 
    f_light(:) = 0.0
    f_light(1) = 1.0
    do i = 2, nlayers_max+1 ! +1 to include the forest floor
      ! f_light(i) = f_light(i-1) * (exp(-sp%kappa * LAIlayer(i-1)) + sp%internal_gap_frac)                                    ! originally in LM3-PPA
      ! f_light(i) = f_light(i-1) * ((1.0 - sp%internal_gap_frac) * exp(-sp%kappa * LAIlayer(i-1)) + sp%internal_gap_frac)     ! corrected version, corresponding to original LM3-PPA approach
      f_light(i) = f_light(i-1) * (1.0 - fapar_layer(i-1))                                                                     ! alternative version for conserving energy
    enddo
    vegn%f_light_forest_floor = f_light(nlayers_max+1) ! store result for computation of evaporation


    if (trim(inputs%params_siml%method_photosynth) == "gs_leuning") then
      !===========================================================
      ! Original BiomeE-Allocation
      !-----------------------------------------------------------
      ! Water supply for photosynthesis, Layers (limited by root conductance)
      call water_supply_layer(vegn, limit_by_roots = .true.)

      ! Photosynthesis
      accuCAI = 0.0

      it => vegn%cohorts()
      do while (associated(it))

        cc => it%cohort
        associate ( sp => cc%sp() )

        if (cc%status == LEAF_ON) then   !.and. cc%lai > 0.1

          ! Convert forcing data
          rad_top  = f_light(cc%layer) * f_overlap(cc%layer) * forcing%radiation ! downward radiation at the top of the canopy, W/m2

          !===============================
          ! ORIGINAL
          !===============================
          rad_net  = f_light(cc%layer) * f_overlap(cc%layer) * forcing%radiation * 0.9 ! net radiation absorbed by the canopy, W/m2
          p_surf   = forcing%P_air  ! Pa
          TairK    = forcing%TairK ! K
          TairC    = forcing%TairC ! deg C
          cana_q   = (calc_esat(TairC) * forcing%RH * h2o_molmass) / (p_surf * kMa)  ! air specific humidity, kg/kg
          cana_co2 = forcing%CO2 ! co2 concentration in canopy air space, mol CO2/mol dry air

          ! recalculate the water supply to mol H20 per m2 of leaf per second
          water_supply = cc%W_supply() / (cc%leafarea() * inputs%step_seconds * h2o_molmass * 1e-3) ! mol m-2 leafarea s-1

          !call get_vegn_wet_frac (cohort, fw=fw, fs=fs)
          fw = 0.0
          fs = 0.0

          call gs_leuning(rad_top, rad_net, TairK, cana_q, cc%lai(), &
            p_surf, water_supply, cc%species, sp%pt, &
            cana_co2, sp%extinct, fs+fw, &
            psyn, resp, w_scale2, transp ) ! computes: psyn,resp in (molC/s per m2 leaf) and transp in (molH20/s per m2 leaf)

          ! store the calculated photosynthesis, photorespiration, and transpiration for future use in growth (scale to tree level)
          cc%fast_fluxes%trsp = transp * h2o_molmass * 1e-3 * cc%leafarea() * inputs%step_seconds      ! Transpiration (kgH2O/(tree step), Weng, 2017-10-16
          cc%resl = -resp * c_molmass * 1e-3 * cc%leafarea() * inputs%step_seconds ! kgC tree-1 step-1
          cc%fast_fluxes%gpp = (psyn - resp) * c_molmass * 1e-3 * cc%leafarea() * inputs%step_seconds ! kgC step-1 tree-1

          ! Calculate isotopic 13C signature of recent assimilates, given atmospheric 13C signature and discrimination (bigdelta)
          ! Discrimination is calculated as a function of ci:ca (chi) in gpp().
          cc%fast_fluxes%bigdelta = 20.0 ! permil, hold fixed for demo implementation of d13C in method_photosynth == "gs_leuning"
          cc%fast_fluxes%d13c_gpp = &
            ( forcing%d13c_atm - cc%fast_fluxes%bigdelta ) / &
            ( cc%fast_fluxes%bigdelta / 1000.0 + 1.0 ) !(e.g. eq 2; Brüggemann, 10.5194/bg-8-3457-2011)
          endif
        end associate

        it => it%next()
      end do

    else if (trim(inputs%params_siml%method_photosynth) == "pmodel") then
      !===========================================================
      ! P-model
      !-----------------------------------------------------------
      ! Calculate environmental conditions with memory, time scale 
      ! relevant for Rubisco turnover
      !----------------------------------------------------------------
      if (.not. vegn%dampended_forcing%initialized) then
        vegn%dampended_forcing%co2  = forcing%CO2 * 1.0e6
        vegn%dampended_forcing%temp = (forcing%TairC)
        vegn%dampended_forcing%vpd  = forcing%vpd
        vegn%dampended_forcing%patm = forcing%P_air
        vegn%dampended_forcing%par = forcing%radiation
        vegn%dampended_forcing%initialized = .True.
      else
        vegn%dampended_forcing%co2  = dampen_variability( forcing%CO2 * 1.0e6,        inputs%params_tile%tau_acclim, &
                vegn%dampended_forcing%co2 )
        vegn%dampended_forcing%temp = dampen_variability( (forcing%TairC),  inputs%params_tile%tau_acclim, &
                vegn%dampended_forcing%temp)
        vegn%dampended_forcing%vpd  = dampen_variability( forcing%vpd,                &
                inputs%params_tile%tau_acclim, vegn%dampended_forcing%vpd )
        vegn%dampended_forcing%patm = dampen_variability( forcing%P_air,              &
                inputs%params_tile%tau_acclim, vegn%dampended_forcing%patm )
        vegn%dampended_forcing%par = dampen_variability( forcing%radiation,              &
                inputs%params_tile%tau_acclim, vegn%dampended_forcing%par )
      end if

      !----------------------------------------------------------------
      ! Prepare water limitation (species with soilm_thetastar and soilm_betao, see below):
      ! - water supply of each cohort from each soil layer (cc%WupL), with the routine of the gs_leuning option but
      !   without its root conductance limit (see water_supply_layer(); only cohorts with leaves and water
      !   limitation get a supply)
      ! - (non-species-specific) plant-available water relative to its capacity per layer, `thetaS`, and the
      !   plant-available water capacity of the soil in mm, `whc_soil`, for the stress
      !----------------------------------------------------------------
      call water_supply_layer(vegn, limit_by_roots = .false.)
      thetaS(:) = min(1.0, vegn%thetaS_layers())
      whc_soil  = (inputs%params_tile%FLDCAP - inputs%params_tile%WILTPT) * sum(thksl(:)) * 1000.0

      !----------------------------------------------------------------
      ! Photosynthesis for each cohort
      !----------------------------------------------------------------
      i = 0
      it => vegn%cohorts()
      do while (associated(it))

        cc => it%cohort
        i = i + 1

        associate ( sp => cc%sp() )
        is_c4 = (sp%pt == PT_C4)

        !----------------------------------------------------------------
        ! Instantaneous temperature effect on quantum yield efficiency
        ! C4: kphio_temp = kphio * 8 * (-0.008 + 0.00375 T - 0.000058 T^2), at most 0.42 * kphio (at 32 deg C)
        !----------------------------------------------------------------
        kphio_temp = calc_kphio_temp( (forcing%TairC), &
                is_c4, &
                sp%kphio, &
                sp%kphio_par_a, &
                sp%kphio_par_b )

        if (cc%status == LEAF_ON) then  
          ! photosynthetically active radiation level at this layer
          par = f_light(cc%layer) * f_overlap(cc%layer) * vegn%dampended_forcing%par * kfFEC * 1.0e-6 ! (mol light s-1 per m2 crown)

          !----------------------------------------------------------------
          ! P-model call to get a list of variables that are 
          ! acclimated to slowly varying conditions
          !----------------------------------------------------------------
          out_pmodel = pmodel(  &
                                kphio          = kphio_temp, &
                                beta           = sp%beta, & 
                                kc_jmax        = sp%kc_jmax, &
                                ppfd           = par, &
                                co2            = vegn%dampended_forcing%co2, &
                                tc             = vegn%dampended_forcing%temp, &
                                vpd            = vegn%dampended_forcing%vpd, &
                                patm           = vegn%dampended_forcing%patm, &
                                tc_home        = inputs%site_info%tc_home, &
                                c4             = is_c4, &
                                method_optci   = "prentice14", &
                                method_jmaxlim = "wang17" &
                                )
                                ! out_pmodel%lue in (g CO2 m-2 s-1 / (mol light m-2 s-1))

          ! store the calculated photosynthesis, photorespiration, (transpiration (i.e. cc%fast_fluxes%trsp) stays at the initialized 0,
          ! except with water limitation, see below) for future use in growth
          ! quantities per tree and cumulated over seconds in time step (kgC step-1 tree-1 )
          ! The P-model has no solution at very low temperatures (NaN chi and vcmax25, e.g. at a damped temperature of
          ! -43 deg C, under the leaves of deciduous species that stay on in winter): then no photosynthesis (kphio_temp
          ! is 0 there anyway), leaf respiration, transpiration, or 13C discrimination in this time step (instead of NaN)
          pmodel_ok = .not. (ieee_is_nan(out_pmodel%chi) .or. ieee_is_nan(out_pmodel%vcmax25))
          if (pmodel_ok) then
            cc%fast_fluxes%gpp = par * fapar_tree(i) * out_pmodel%lue * cc%crownarea() * inputs%step_seconds * 1.0e-3
            cc%resl = fapar_tree(i) * out_pmodel%vcmax25 * sp%rd_to_vcmax * calc_ftemp_inst_rd( forcing%TairC ) &
              * cc%crownarea() * inputs%step_seconds * c_molmass * 1.0e-3
          else
            cc%fast_fluxes%gpp = 0.0
            cc%resl = 0.0
          endif

          !----------------------------------------------------------------
          ! Water limitation (when soilmthetastar and are nan (default) water limitation is inactivated, and there is no transpiration)
          ! 1) GPP is multiplied by the soil moisture stress function of the P-model, calc_soilmstress() (Stocker et al.,
          ! 2020, GMD 13, 1545-1581; the same function the P-model without BiomeE applies to its bucket),
          ! of the plant-available water of the root zone in mm, as in the P-model without BiomeE (and its phydro branch):
          ! - water: whc_soil * sum(root_frac * thetaS), i.e. the relative water 'thetaS' (-, 0 at WILTPT, 1 at FLDCAP) of
          !   the soil layers weighted by the root fractions of the species ('root_frac', from 'root_zeta'), times the
          !   plant-available water capacity of the soil 'whc_soil' (mm; with FLDCAP from e.g. the water storage capacity
          !   of Stocker et al., 2023). It equals the plant-available water of the soil in mm where the layers are equally
          !   moist. [in the P-model without BiomeE the root zone is a single bucket of capacity whc]
          ! - threshold: 'soilm_thetastar' (mm), capped at 'whc_soil' (as in the phydro branch of rsofun): GPP is reduced
          !   below soilm_thetastar of plant-available water, or below full capacity where the soil holds less. The
          !   reduction thus starts at a smaller fraction of the capacity in soils with a large capacity.
          ! - as in the P-model without BiomeE, the stress reduces GPP only (via the light use efficiency), not the
          !   acclimated Vcmax25 and therefore not the leaf respiration (resl)
          ! 2) Transpiration demand follows from the stomatal conductance of the P-model at this GPP (Fick's law for CO2 and
          !    for water vapour through the same stomata, 1.6 = ratio of their diffusivities in air):
          !    E = 1.6 gs D = 1.6 D A / (ca - ci) = 1.6 A D / (ca (1 - chi)), with the acclimated chi of the P-model and the VPD of the time step (both in Pa). 
          !    The stress of 1) thus reduces A and E at the same chi = ci/ca.
          !    NOTE: with daily time steps, D is the daily mean VPD, lower than during photosynthesis in daytime, so E is likely underestimated.
          ! 3) The supply is that of water_supply_layer() (above): at most 0.25 of the plant-available water of each layer per time step, shared by fine root area. 
          !    The water is removed from the soil layers in SoilWaterDynamicsLayer() (by cc%WupL), as for the gs_leuning option.
          ! ***TODO: is this needed? Isn't this accounting twice for soilmstress? ***: Where it is lower than the demand of 2), transpiration is the supply and GPP is reduced in proportion (at constant chi = ci/ca). 
          !----------------------------------------------------------------
          if (pmodel_ok .and. sp%with_water_limitation()) then
            ! TODO: NOTE: thetaS is not species-specific!
            soilmstress = calc_soilmstress( whc_soil * sum(sp%root_frac(:) * thetaS(:)), &
                                            min(sp%soilm_thetastar, whc_soil), sp%soilm_betao )
            cc%fast_fluxes%gpp = cc%fast_fluxes%gpp * soilmstress

            ! quantities per tree and cumulated over seconds in time step (kgH2O step-1 tree-1 )
            trsp_demand = 1.6 * cc%fast_fluxes%gpp * max(forcing%vpd, 0.0) &
                    / (out_pmodel%ca * (1.0 - min(out_pmodel%chi, chi_max_trsp))) &
                    * (h2o_molmass / c_molmass)                                     ! kg H2O tree-1 step-1

            cc%fast_fluxes%trsp = min(trsp_demand, cc%W_supply())
            ! TODO: is this needed? Isn't this accounting twice for soilmstress? if (trsp_demand > cc%fast_fluxes%trsp) then
            ! TODO: is this needed? Isn't this accounting twice for soilmstress?   cc%fast_fluxes%gpp = cc%fast_fluxes%gpp * cc%fast_fluxes%trsp / trsp_demand
            ! TODO: is this needed? Isn't this accounting twice for soilmstress? end if
          end if

          ! Calculate isotopic 13C signature of recent assimilates, given atmospheric 13C signature and discrimination (bigdelta)
          ! Discrimination is calculated as a function of ci:ca (chi) in gpp().
          ! TODO: calc_bigdelta() is for C3 plants. For C4 plants (PT_C4) it overestimates the discrimination (about 4-5 permil).
          if (pmodel_ok) then
            cc%fast_fluxes%bigdelta = calc_bigdelta( out_pmodel%chi, out_pmodel%ca, out_pmodel%gammastar )
            cc%fast_fluxes%d13c_gpp = &
              ( forcing%d13c_atm - cc%fast_fluxes%bigdelta ) / &
              ( cc%fast_fluxes%bigdelta / 1000.0 + 1.0 ) !(e.g. eq 2; Brüggemann, 10.5194/bg-8-3457-2011)
          endif

        endif
        end associate
        it => it%next()
      end do

    end if

  end subroutine gpp


  subroutine gs_leuning( rad_top, rad_net, tl, ea, lai, &
    p_surf, ws, species, pt, ca, kappa, leaf_wet, &
    apot, acl, w_scale2, transp )

    ! taking from params_core (SOFUN)
    use md_params_core, only: kR, kTkelvin
    use, intrinsic :: ieee_arithmetic

    real,    intent(in)    :: rad_top ! PAR dn on top of the canopy, w/m2
    real,    intent(in)    :: rad_net ! PAR net on top of the canopy, w/m2
    real,    intent(in)    :: tl   ! leaf temperature, K
    real,    intent(in)    :: ea   ! specific humidity in the canopy air, kg/kg
    real,    intent(in)    :: lai  ! leaf area index
    !real,    intent(in)    :: leaf_age ! age of leaf since budburst (deciduos), days
    real,    intent(in)    :: p_surf ! surface pressure, Pa
    real,    intent(in)    :: ws   ! water supply, mol H20/(m2 of leaf s)
    integer, intent(in)    :: species  ! species
    integer, intent(in)    :: pt   ! physiology type (C3 or C4)
    real,    intent(in)    :: ca   ! concentartion of CO2 in the canopy air space, mol CO2/mol dry air
    real,    intent(in)    :: kappa ! canopy extinction coefficient (move inside f(species))
    real,    intent(in)    :: leaf_wet ! fraction of leaf that's wet or snow-covered
    ! integer, intent(in)    :: layer  ! the layer of this canopy
    ! note that the output is per area of leaf; to get the quantities per area of
    ! land, multiply them by LAI
    !real,    intent(out)   :: gs   ! stomatal conductance, m/s
    real,    intent(out)   :: apot ! net photosynthesis, mol C/(m2 s)
    real,    intent(out)   :: acl  ! leaf respiration, mol C/(m2 s)
    real,    intent(out)   :: w_scale2, transp  ! transpiration, mol H20/(m2 of leaf s)
    
    ! local variables     
    ! photosynthesis
    real :: vm
    real :: kc, ko ! Michaelis-Menten constants for CO2 and O2, respectively
    real :: ci
    real :: capgam ! CO2 compensation point
    real :: f2, f3
    real :: coef0, coef1
    real :: Resp

    ! conductance related
    real :: gs
    real :: b
    real :: ds  ! humidity deficit, kg/kg
    real :: hl  ! saturated specific humidity at the leaf temperature, kg/kg
    real :: do1

    ! misceleneous
    real :: dum2
    real, parameter :: light_crit = 0
    real, parameter :: gs_lim = 0.25

    ! new average computations
    real :: lai_eq
    real, parameter :: rad_phot = 0.0000046 ! PAR conversion factor of J -> mol of quanta 
    real :: light_top
    real :: par_net
    real :: Ag
    real :: An
    real :: Ag_l
    real :: Ag_rb
    real :: anbar
    real :: gsbar
    real :: w_scale
    real :: kk

    ! soil water stress
    real :: Ed, an_w, gs_w


    associate (spdata => inputs%params_species)

    b = 0.01
    do1 = 0.15 ! kg/kg

    ! Convert Solar influx from W/(m^2s) to mol_of_quanta/(m^2s) PAR,
    ! empirical relationship from McCree is light=rn*0.0000046
    light_top = rad_top*rad_phot;
    par_net   = rad_net*rad_phot;

    ! calculate humidity deficit, kg/kg
    hl = qscomp(tl, p_surf)
    ds = max(hl - ea,0.0)

    !  ko=0.25   *exp(1400.0*(1.0/288.2-1.0/tl))*kPo/p_surf;
    !  kc=0.00015*exp(6000.0*(1.0/288.2-1.0/tl))*kPo/p_surf;
    !  vm=spdata(species)%Vmax*exp(3000.0*(1.0/288.2-1.0/tl));
    ! corrected by Weng, 2013-01-17
    ! Weng, 2013-01-10
    ko=0.248    * exp(35948/kR*(1.0/298.2-1.0/tl))*kPo/p_surf ! Weng, 2013-01-10
    kc=0.000404 * exp(59356/kR*(1.0/298.2-1.0/tl))*kPo/p_surf ! Weng, 2013-01-10
    vm=spdata(species)%Vmax*exp(24920/kR*(1.0/298.2-1.0/tl)) ! / ((layer-1)*1.0+1.0) ! Ea = 33920
    !decrease Vmax due to aging of temperate deciduous leaves 
    !(based on Wilson, Baldocchi and Hanson (2001)."Plant,Cell, and Environment", vol 24, 571-583)
    !! Turned off by Weng, 2013-02-01, since we can't trace new leaves
    !  if (spdata(species)%leaf_age_tau>0 .and. leaf_age>spdata(species)%leaf_age_onset) then
    !     vm=vm*exp(-(leaf_age-spdata(species)%leaf_age_onset)/spdata(species)%leaf_age_tau)
    !  endif

    ! capgam=0.209/(9000.0*exp(-5000.0*(1.0/288.2-1.0/tl))); - Foley formulation, 1986
    capgam=0.5*kc/ko*0.21*0.209; ! Farquhar & Caemmerer 1982

    ! Find respiration for the whole canopy layer

    !  Resp=spdata(species)%gamma_resp*vm*lai /((layer-1)*1.0+1.0)  ! Weng, 2013-01-17 add '/ ((layer-1)*1.0+1.0)'

    ! 2014-09-03, for Nitrogen model: resp = D*(A + B*LMA)
    ! (A+B*LMA) = LNA, D=Vmax/LNA = 25E-6/0.0012 = 0.02 for a standard deciduous species
    !! Leaf resp as a function of nitrogen
    !  Resp=spdata(species)%gamma_resp*0.04*spdata(species)%LNA  & ! basal rate, mol m-2 s-1
    !       * exp(24920/kR*(1.0/298.2-1.0/tl))         & ! temperature scaled
    !       * lai                                        & ! whole canopy
    !       /((layer-1)*1.0+1.0)                         !
    !! as a function of LMA
    !  Resp=(spdata(species)%gamma_LNbase*spdata(species)%LNbase+spdata(species)%gamma_LMA*spdata(species)%LMA)  & ! basal rate, mol m-2 s-1
    !  Resp=spdata(species)%gamma_LNbase*(2.5*spdata(species)%LNA-1.5*spdata(species)%LNbase)     & ! basal rate, mol m-2 s-1
    Resp = spdata(species)%gamma_LN/seconds_per_year & ! per seconds, ! basal rate, mol m-2 s-1
            * spdata(species)%LNA * lai / (c_molmass * 1e-3)    &     ! whole canopy, ! basal rate, mol m-2 s-1
            * exp(24920/kR*(1.0/298.2-1.0/tl))     ! temperature scaled
    !                                  &
    !       /((layer-1)*1.0+1.0)
    ! Temperature effects
    Resp=Resp/((1.0+exp(0.4*(5.0 - tl + kTkelvin)))*(1.0+exp(0.4*(tl - 45.0 - kTkelvin))));


    ! ignore the difference in concentrations of CO2 near
    !  the leaf and in the canopy air, rb=0.
    Ag_l=0.;
    Ag_rb=0.;
    Ag=0.;
    anbar=-Resp/lai;
    gsbar=b;
    ! find the LAI level at which gross photosynthesis rates are equal
    ! only if PAR is positive
    if ( light_top > light_crit ) then

      coef0=(1+ds/do1)/spdata(species)%m_cond
      ci=(ca+1.6*coef0*capgam)/(1+1.6*coef0)

      if (ci>capgam) then

        if (pt==PT_C4) then ! C4 species

          f2=vm
          f3=18000.0*vm*ci ! 18000 or 1800?
          kk = 1.0

        else ! C3 species

          coef1=kc*(1.0+0.209/ko)
          f2=vm*(ci-capgam)/(ci+coef1)
          f3=vm/2.
          kk = (ci+2.*capgam)/(ci-capgam)

        end if

        dum2=min(f2,f3)

        ! find LAI level at which rubisco limited rate is equal to light limited rate
        lai_eq = -log(dum2*kk/(kappa*spdata(species)%alpha_phot*light_top))/kappa
        lai_eq = min(max(0.0,lai_eq),lai) ! limit lai_eq to physically possible range

        ! gross photosynthesis for light-limited part of the canopy
        Ag_l   = spdata(species)%alpha_phot * par_net &
                * (exp(-lai_eq*kappa)-exp(-lai*kappa))/(1-exp(-lai*kappa))

        ! We test if Ag_l is NaN and, if so, we set it to 0
        ! (which is the value Ag_l tends to just before exploding due to numerical instability)
        if (ieee_is_nan(Ag_l)) Ag_l = 0.0

        ! gross photosynthesis for rubisco-limited part of the canopy
        Ag_rb  = dum2 * lai_eq

        Ag= (Ag_l + Ag_rb)/((1.0+exp(0.4*(5.0-tl+kTkelvin)))*(1.0+exp(0.4*(tl-45.0-kTkelvin))))
        An=Ag-Resp
        anbar=An/lai

        if (anbar>0.0) then
          gsbar=anbar/(ci-capgam)/coef0
        endif

      endif ! ci>capgam

    endif ! light is available for photosynthesis

    an_w=anbar

    if (an_w > 0.) then
      an_w=an_w*(1-spdata(species)%wet_leaf_dreg*leaf_wet);
    endif
    gs_w = 1.56 * gsbar *(1-spdata(species)%wet_leaf_dreg*leaf_wet); !Weng: 1.56 for H2O?

    if (gs_w > gs_lim) then
      if (an_w > 0.) an_w = an_w*gs_lim/gs_w
      gs_w = gs_lim
    endif

    ! find water availability diagnostic demand
    Ed = gs_w * ds * kMa / h2o_molmass ! ds * kMa * h2o_molmass is the humidity deficit in [mol_h2o/mol_air]

    ! the factor kMa/mol_h2o makes units of gs_w and humidity deficit ds compatible:
    if (Ed>ws) then
      w_scale = ws/Ed
      gs_w = w_scale * gs_w
      if (an_w > 0.0) an_w = an_w * w_scale
      if (an_w < 0.0 .and. gs_w >b) gs_w = b
    endif

    gs=gs_w
    apot=an_w
    acl=-Resp/lai
    transp = min(ws,Ed) ! mol H20/(m2 of leaf s)
    ! just for reporting
    if (Ed>0.0) then
      w_scale2=min(1.0,ws/Ed)
    else
      w_scale2=1.0
    end if

    ! finally, convert units of stomatal conductance to m/s from mol/(m2 s) by
    ! multiplying it by a volume of a mole of gas
    gs = gs * kR * Tl / p_surf
    !write(899, '(25(E12.4,","))') rad_net,par_net,apot*3600*12,acl*3600*12,Ed

    end associate

  end subroutine gs_leuning


  ! subroutine calc_solarzen(td, latdegrees, cosz, solarelev, solarzen)
  !   ! Calculate solar zenith angle **in radians**
  !   ! From Spitters, C. J. T. (1986), AgForMet 38: 231-242.
  !   implicit none
  !   real, intent(in) :: td             ! day(to minute fraction)
  !   real, intent(in) :: latdegrees     ! latitude in degrees
  !   real :: hour,latrad
  !   real :: delta    ! declination angle
  !   real :: pi, rad
  !   real, intent(out) :: cosz        ! cosz=cos(zen angle)=sin(elev angle)
  !   real, intent(out) :: solarelev    ! solar elevation angle (rad)
  !   real, intent(out) :: solarzen     ! solar zenith angle (rad)

  !   pi  = 3.1415926
  !   rad = pi / 180.0 ! Conversion from degrees to radians.
  !   hour = (td-floor(td))*24.0
  !   latrad = latdegrees*rad
  !   delta  = asin(-sin(rad*23.450)*cos(2.0*pi*(td+10.0)/365.0))
  !   cosz = sin(latrad)*sin(delta) + &
  !   cos(latrad)*cos(delta)*cos(rad* 15.0*(hour-12.0))
  !   cosz = max (cosz, 0.01)  ! Sun's angular is 0.01
  !   ! compute the solar elevation and zenth angles below
  !   solarelev = asin(cosz)/pi*180.0  !since asin(cos(zen))=pi/2-zen=elev
  !   solarzen = 90.0 - solarelev ! pi/2.d0 - solarelev

  ! end subroutine calc_solarzen

  function qscomp(T, p) result(qsat)
    !--------Output
    real :: qsat ! Output type: saturated specific humidity, kg/kg
    !--------Inputs
    real :: T    ! temperature, K
    real :: p    ! pressure, Pa
    !--------local var
    real :: myesat ! sat. water vapor pressure
    real :: Temp ! deg C

    ! calculate saturated specific humidity
    Temp = T - 273.16 ! deg C
    myesat=MIN(610.78*exp(17.27*Temp/(Temp+237.3)), p) ! Pa
    qsat = 0.622*myesat /(p - 0.378*myesat )

  end function qscomp

end module md_gpp_biomee
