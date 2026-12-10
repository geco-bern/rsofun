#include <R.h>
#include <Rinternals.h>
#include <stdlib.h> // for NULL
#include <Rmath.h>
#include <R_ext/Rdynload.h>

// Fortran subroutine registration
// See https://www.stat.berkeley.edu/~spector/s243/calling.pdf for more details

/////////////////////////////////////////////////////////////
// P-model for time series
/////////////////////////////////////////////////////////////

void F77_NAME(pmodel_f)(
    int    *spinup, // LOGICAL type is not supported in the C interface (LTO)
    int    *spinupyears,
    int    *recycle,
    int    *firstyeartrend,
    int    *nyeartrend,
    int    *secs_per_tstep,
    int    *in_ppfd,// LOGICAL
    int    *in_netrad,// LOGICAL
    int    *outdt,
    int    *ltre,// LOGICAL
    int    *ltne,// LOGICAL
    int    *ltrd,// LOGICAL
    int    *ltnd,// LOGICAL
    int    *lgr3,// LOGICAL
    int    *lgn3,// LOGICAL
    int    *lgr4,// LOGICAL
    double *longitude,
    double *latitude,
    double *altitude,
    double *whc,
    double *tc_home,
    int    *nt,
    double *par,
    double *forcing,
    double *output
    );

// C wrapper function for P-model
extern SEXP pmodel_f_C(
    SEXP secs_per_tstep,
    SEXP in_ppfd,
    SEXP in_netrad,
    SEXP spinup,
    SEXP spinupyears,
    SEXP recycle,
    SEXP firstyeartrend,
    SEXP nyeartrend,
    SEXP outdt,
    SEXP ltre,
    SEXP ltne,
    SEXP ltrd,
    SEXP ltnd,
    SEXP lgr3,
    SEXP lgn3,
    SEXP lgr4,
    SEXP longitude,
    SEXP latitude,
    SEXP altitude,
    SEXP whc,
    SEXP tc_home,
    SEXP n,
    SEXP par,
    SEXP forcing
    ){

    // Number of time steps (same in forcing and output)
    const int nt = asInteger(n);

    // Specify output
    // 2nd agument to allocMatrix is number of rows, 3rd is number of columns
    SEXP output = PROTECT( allocMatrix(REALSXP, nt, 21) );

    // Fortran subroutine call
    F77_CALL(pmodel_f)(
        INTEGER(spinup),
        INTEGER(spinupyears),
        INTEGER(recycle),
        INTEGER(firstyeartrend),
        INTEGER(nyeartrend),
        INTEGER(secs_per_tstep),
        INTEGER(in_ppfd),
        INTEGER(in_netrad),
        INTEGER(outdt),
        INTEGER(ltre),
        INTEGER(ltne),
        INTEGER(ltrd),
        INTEGER(ltnd),
        INTEGER(lgr3),
        INTEGER(lgn3),
        INTEGER(lgr4),
        REAL(longitude),
        REAL(latitude),
        REAL(altitude),
        REAL(whc),
        REAL(tc_home),
        INTEGER(n),
        REAL(par),
        REAL(forcing),
        REAL(output)
        );

    UNPROTECT(1);

    return output;
}


/////////////////////////////////////////////////////////////
// P-model for one step
/////////////////////////////////////////////////////////////

void F77_NAME(pmodel_onestep_f)(
    int    *lc4, // LOGICAL
    double *par,
    double *forcing,
    double *output
    );

// C wrapper function for P-model
extern SEXP pmodel_onestep_f_C(
    SEXP lc4,
    SEXP par,
    SEXP forcing
    ){

    // Specify output
    // 2nd agument to allocVector is number of rows, 3rd is number of columns
    SEXP output = PROTECT( allocVector(REALSXP, 9) );

    // Fortran subroutine call
    F77_CALL(pmodel_onestep_f)(
        INTEGER(lc4),
        REAL(par),
        REAL(forcing),
        REAL(output)
        );

    // // Output as list
    // SEXP out_full = PROTECT( allocVector(VECSXP, 1) );
    // SET_VECTOR_ELT(out_full, 0, output);

    UNPROTECT(1);

    return output;
}



/////////////////////////////////////////////////////////////
// biomee
/////////////////////////////////////////////////////////////
// Must equal the Fortran parameters
// NCohortMax (src/vegetation_tile_biomee.mod.f90: maximum number of cohorts in the annual cohort output and in the restart state),
// nvars_annual_cohorts (src/interface_out_biosphere_biomee.mod.f90),
// nvars_forcing (src/forcing_siterun_biomee.mod.f90) and
// nvars_init_cohorts, nvars_params_siml, ... (src/interface_in_biosphere_biomee.mod.f90)
#define BIOMEE_NCOHORTMAX           300
#define BIOMEE_NVARS_ANNUAL_COHORTS 42
#define BIOMEE_NVARS_INIT_COHORTS   24
#define BIOMEE_NVARS_PARAMS_SIML    14
#define BIOMEE_NVARS_SITE_INFO      4
#define BIOMEE_NVARS_PARAMS_TILE    20
#define BIOMEE_NVARS_PARAMS_SPECIES 71
#define BIOMEE_NVARS_INIT_SOIL      14
#define BIOMEE_NVARS_FORCING        8
#define BIOMEE_NVARS_INIT_LU        5
#define BIOMEE_NVARS_LUC_PRETRANS   40  // tree wood C and stems in the 20 D-BEN DBH classes (nvars_luc_pretransition)

// Fortran reads a fixed number of columns of each input (the parameters above): stop with an error instead of
// letting it read past the end of an input with too few columns (results would depend on the memory there)
static void biomee_check_ncols(SEXP x, int ncols_fortran, const char *name){
    if (ncols(x) != ncols_fortran)
        error("biomee_f_C: '%s' has %d columns, but the Fortran code reads %d", name, ncols(x), ncols_fortran);
}

void F77_NAME(biomee_f)(
    double *params_siml,
    double *site_info,
    double *params_tile,
    int    *n_params_species,
    double *params_species,
    int    *n_init_cohort,
    double *init_cohort,
    double *init_soil,
    int    *nt,
    int    *nt_daily,
    int    *nt_annual,
    int    *nt_annual_cohorts,
    double *forcing,
    int    *n_lu,
    double *init_lu,
    int    *n_lu_tr_years,
    double *luc_forcing,
    double *output_daily_tile,
    double *output_annual_tile,
    double *output_annual_cohorts,
    double *output_annual_aggregated,
    double *output_restart_cohorts,
    double *output_restart_soil,
    double *output_luc_pretransition
  );

// C wrapper function for biomee
extern SEXP biomee_f_C(
    SEXP params_siml,
    SEXP site_info,
    SEXP params_tile,
    SEXP params_species,
    SEXP init_cohort,
    SEXP init_soil,
    SEXP forcing,
    SEXP init_lu,
    SEXP luc_forcing,
    SEXP n_daily,
    SEXP n_annual,
    SEXP n_annual_trans
    ){

    // Number of columns of the inputs, as read by Fortran
    biomee_check_ncols(params_siml,    BIOMEE_NVARS_PARAMS_SIML,    "params_siml");
    biomee_check_ncols(site_info,      BIOMEE_NVARS_SITE_INFO,      "site_info");
    biomee_check_ncols(params_tile,    BIOMEE_NVARS_PARAMS_TILE,    "params_tile");
    biomee_check_ncols(params_species, BIOMEE_NVARS_PARAMS_SPECIES, "params_species");
    biomee_check_ncols(init_cohort,    BIOMEE_NVARS_INIT_COHORTS,   "init_cohort");
    biomee_check_ncols(init_soil,      BIOMEE_NVARS_INIT_SOIL,      "init_soil");
    biomee_check_ncols(forcing,        BIOMEE_NVARS_FORCING,        "forcing");
    biomee_check_ncols(init_lu,        BIOMEE_NVARS_INIT_LU,        "init_lu");

    // Number of time steps (same in forcing and output)
    int nt_daily = asInteger(n_daily);
    int nt_annual = asInteger(n_annual);
    int nt_annual_trans = asInteger(n_annual_trans);
    int n_init_cohort, n_params_species, nt, n_lu, n_lu_tr_years;
    SEXP Rdim;

    // Extracting array dimensions (they need to be passed to fortran separately)
    // To extract the 1st dimension size: x = asInteger(Rdim);
    // To extract the nth dimension size: x = INTEGER(Rdim)[n-1]
    Rdim = getAttrib(params_species,R_DimSymbol);
    n_params_species = asInteger(Rdim);
    Rdim = getAttrib(init_cohort,R_DimSymbol);
    n_init_cohort = asInteger(Rdim);
    Rdim = getAttrib(forcing,R_DimSymbol);
    nt = asInteger(Rdim);
    Rdim = getAttrib(init_lu,R_DimSymbol);
    n_lu = asInteger(Rdim);
    Rdim = getAttrib(luc_forcing,R_DimSymbol);
    n_lu_tr_years = INTEGER(Rdim)[2];


    // Output list
    SEXP out_list = PROTECT( allocVector(VECSXP, 7) );

    /******* Output sub-lists *******/
    SEXP output_daily_tile             = PROTECT( alloc3DArray(REALSXP, nt_daily,  38, n_lu) );
    SEXP output_annual_tile            = PROTECT( alloc3DArray(REALSXP, nt_annual, 61, n_lu) );

    // Dimensions
    int pDims[4] = {BIOMEE_NCOHORTMAX, nt_annual_trans, BIOMEE_NVARS_ANNUAL_COHORTS, n_lu};
    SEXP dims = PROTECT( allocVector(INTSXP, 4) );
    // INTEGER(dims) is a int* which we initialise with pDims
    memcpy(INTEGER(dims), pDims, 4 * sizeof(int));
    // Allocate 4D array
    SEXP output_annual_cohort_tile = PROTECT( allocArray(REALSXP, dims) );

    SEXP output_annual_aggregated  = PROTECT( allocMatrix(REALSXP, nt_annual, 71) );
    SEXP output_restart_cohorts    = PROTECT( alloc3DArray(REALSXP, BIOMEE_NCOHORTMAX, BIOMEE_NVARS_INIT_COHORTS, n_lu) );
    SEXP output_restart_soil       = PROTECT( allocMatrix(REALSXP, BIOMEE_NVARS_INIT_SOIL, n_lu) );
    SEXP output_luc_pretransition  = PROTECT( alloc3DArray(REALSXP, n_lu_tr_years, BIOMEE_NVARS_LUC_PRETRANS, n_lu) );
    /****************/

    // Fortran subroutine call
    F77_CALL(biomee_f)(
        REAL(params_siml),
        REAL(site_info),
        REAL(params_tile),
        &n_params_species,
        REAL(params_species),
        &n_init_cohort,
        REAL(init_cohort),
        REAL(init_soil),
        &nt,
        &nt_daily,
        &nt_annual,
        &nt_annual_trans,
        REAL(forcing),
        &n_lu,
        REAL(init_lu),
        &n_lu_tr_years,
        REAL(luc_forcing),
        REAL(output_daily_tile),
        REAL(output_annual_tile),
        REAL(output_annual_cohort_tile),
        REAL(output_annual_aggregated),
        REAL(output_restart_cohorts),
        REAL(output_restart_soil),
        REAL(output_luc_pretransition)
        );

    SET_VECTOR_ELT(out_list, 0, output_daily_tile);
    SET_VECTOR_ELT(out_list, 1, output_annual_tile);
    SET_VECTOR_ELT(out_list, 2, output_annual_cohort_tile);
    SET_VECTOR_ELT(out_list, 3, output_annual_aggregated);
    SET_VECTOR_ELT(out_list, 4, output_restart_cohorts);
    SET_VECTOR_ELT(out_list, 5, output_restart_soil);
    SET_VECTOR_ELT(out_list, 6, output_luc_pretransition);

    UNPROTECT(9);

    return out_list;
}

/////////////////////////////////////////////////////////////
// Declarations for all functions
/////////////////////////////////////////////////////////////
static const R_CallMethodDef CallEntries[] = {
  {"pmodel_f_C",   (DL_FUNC) &pmodel_f_C,   24},  // Specify number of arguments to C wrapper as the last number here
  {"pmodel_onestep_f_C",   (DL_FUNC) &pmodel_onestep_f_C,   3},  // Specify number of arguments to C wrapper as the last number here
  {"biomee_f_C",   (DL_FUNC) &biomee_f_C,   12},  // Number of arguments of the C wrapper function for biomee (the SEXP variables, not the output)
  { NULL,          NULL,                    0 }
};

void R_init_rsofun(DllInfo *dll)
{
    R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
    R_useDynamicSymbols(dll, FALSE);

    R_RegisterCCallable("rsofun", "pmodel_f_C",  (DL_FUNC) &pmodel_f_C);
    R_RegisterCCallable("rsofun", "pmodel_onestep_f_C",  (DL_FUNC) &pmodel_onestep_f_C);
    R_RegisterCCallable("rsofun", "biomee_f_C",  (DL_FUNC) &biomee_f_C);
}
