#!/bin/csh
#
# swell_config.csh - settings of the swell layer of GEOS-ADAS (GEOSJEDI=2)
#
# Read by swell_env.csh and the swell_*.csh scripts. Search order for this file:
#    $SWELL_CONFIG  (if set)
#    $FVHOME/run/swell/swell_config.csh   (experiment copy, identical to the installed one)
#    $FVROOT/etc/swell/swell_config.csh   (installed)
#
# The settings of an experiment are not in this file: fvsetup writes them to
# $FVHOME/run/swell/swell_exp.csh (swell_setup.pl -set KEY=VALUE), read first below.
# Precedence: environment > swell_exp.csh > the defaults in this file.
# ---------------------------------------------------------------------------

# experiment settings, written by fvsetup (swell_setup.pl)
if ( $?FVHOME ) then
   if ( -e $FVHOME/run/swell/swell_exp.csh ) source $FVHOME/run/swell/swell_exp.csh
endif

# Required, no defaults (swell_exp.csh; checked by swell_env.csh):
#   SWELL_VENV          python venv with swell installed   (fvsetup prompt: swell venv)
#   SWELL_SRC           swell source tree                  (fvsetup prompt: swell source directory)
#   SWELL_JEDI_BUILD    JEDI build used by swell           (fvsetup prompt: JEDI build directory)
#   SWELL_JEDI_SRC      JEDI source of that build          (from the build's CMakeCache.txt)
#   SWELL_STATIC_FILES  JEDI static files                  (fvsetup -jedistatic DIR)

# Expected swell commit (full or abbreviated hash). Empty string disables the check.
# SWELL_COMMIT_STRICT=1 aborts on mismatch; 0 only warns.
# The swell commit check is commented out here and in swell_env.csh (swell changes often).
#if ( ! $?SWELL_COMMIT )        setenv SWELL_COMMIT        ""
#if ( ! $?SWELL_COMMIT_STRICT ) setenv SWELL_COMMIT_STRICT 1

# JEDI executables run by this layer itself (EDA member increments, fv3jedi_diffstates.x):
# run-time modules (csh, sourced in a subshell) and MPI launcher
if ( ! $?SWELL_JEDI_MODULES ) then
   if ( $?SWELL_JEDI_BUILD ) then
      setenv SWELL_JEDI_MODULES $SWELL_JEDI_BUILD/modules
   endif
endif
if ( ! $?SWELL_JEDI_MPIRUN )  setenv SWELL_JEDI_MPIRUN  mpirun

# CRTM coefficients
if ( ! $?SWELL_CRTM_COEFFS ) then
   if ( $?FVHOME ) then
      setenv SWELL_CRTM_COEFFS $FVHOME/fvInput/gsi/etc/JEDI-CRTM-2.4.1j1-GMAO-1/Little_Endian/
   endif
endif

# swell platform and workflow behavior
if ( ! $?SWELL_PLATFORM )      setenv SWELL_PLATFORM      nccs_discover_sles15
if ( ! $?SWELL_TIMEOUT )       setenv SWELL_TIMEOUT       PT5M   # cylc stall timeout after a task failure
if ( ! $?SWELL_KEEP_CYLC_RUN ) setenv SWELL_KEEP_CYLC_RUN 0      # 1: keep ~/cylc-run/<id>-suite after success

# slurm settings for swell tasks that run as batch jobs
if ( ! $?SWELL_SLURM_ACCOUNT ) then
   if ( $?GID ) then
      setenv SWELL_SLURM_ACCOUNT $GID
   endif
endif
if ( ! $?SWELL_SLURM_QOS )        setenv SWELL_SLURM_QOS        allnccs
if ( ! $?SWELL_SLURM_CONSTRAINT ) setenv SWELL_SLURM_CONSTRAINT mil

# ---------------------------------------------------------------------------
# Central analysis (GEOSJEDI=2: GEOSdas.csm runs swell_driver.csh; suite 3dfgat_atmos)
# ---------------------------------------------------------------------------
# Observations: converted from the GSI ncdiags of the cycle (default), or taken from
# an IODA archive <dir>/<yyyymmddThhmmssZ>/geos_atmosphere (e.g. when SKIPGSI)
if ( ! $?SWELL_OFFLINE_IODA_DIR ) setenv SWELL_OFFLINE_IODA_DIR ""

if ( ! $?SWELL_FEEDBACK_VARBC ) setenv SWELL_FEEDBACK_VARBC 1   # cycle JEDI VarBC (else GSI biases)
if ( ! $?SWELL_MKIAU )          setenv SWELL_MKIAU          1   # make the JEDI IAU forcing
# SWELL_IAU_OVERWRITE=1: the JEDI IAU forcing drives the GCM. GEOSdas.csm (CoupleAnaToGcm_) reads
# it here too: with DO4DIAU=1 GSI then makes no IAU, and swell_upd4geos.csh provides agcm09/ana09
# and the central analysis of the ensemble. 0: JEDI runs alongside, the GCM keeps the GSI IAU.
if ( ! $?SWELL_IAU_OVERWRITE )  setenv SWELL_IAU_OVERWRITE  1   # GEOS uses it instead of the GSI IAU
if ( ! $?SWELL_MKIAU_MPIRUN )   setenv SWELL_MKIAU_MPIRUN   mpirun

# SWELL_CENTRAL_CRES (swell_exp.csh): cubed-sphere resolution of the JEDI backgrounds
# as npx (C90 -> 91, ...). Processor layout and GSIBEC grid follow from it (see
# swell_ana_central.csh).

if ( ! $?SWELL_GSIBEC_VERSION )   setenv SWELL_GSIBEC_VERSION   1.0.2   # $SWELL_STATIC_FILES/.../gsibec/<version>
if ( ! $?SWELL_VAR_NITER )        setenv SWELL_VAR_NITER        100     # inner iterations
if ( ! $?SWELL_VAR_BKG_FREQ )     setenv SWELL_VAR_BKG_FREQ     PT3H    # FGAT background frequency
if ( ! $?SWELL_CENTRAL_WALLTIME ) setenv SWELL_CENTRAL_WALLTIME 00:40:00

# Where GEOS keeps <EXPID>/rs/Y%Y/M%m/<EXPID>.bkgcrst.<date>.tar: the archive of
# the experiment ($FVARCH from FVDAS_Run_Config, else $ARCHIVE)
if ( ! $?SWELL_BKG_ARCHIVE ) then
   if ( $?FVARCH ) then
      setenv SWELL_BKG_ARCHIVE $FVARCH
   else if ( $?ARCHIVE ) then
      setenv SWELL_BKG_ARCHIVE $ARCHIVE
   endif
endif

# GMAO observing system database (gmao_satinfo.db, gmao_ozinfo.db)
if ( ! $?SWELL_MKSI_PATH ) then
   if ( $?FVROOT ) then
      setenv SWELL_MKSI_PATH $FVROOT/etc/
   endif
endif

# Persistent copy of the latest JEDI VarBC output, used by the next cycle
# when SWELL_FEEDBACK_VARBC=1 (bootstrap from the GSI biases when empty)
if ( ! $?SWELL_VARBC_DIR ) then
   if ( $?FVHOME ) then
      setenv SWELL_VARBC_DIR $FVHOME/swell/varbc
   endif
endif

# Observations and biases used by the central analysis, per cycle, read by the
# ensemble analysis of the same cycle (latest SWELL_OBS_SHARE_KEEP cycles kept)
if ( ! $?SWELL_OBS_SHARE ) then
   if ( $?FVHOME ) then
      setenv SWELL_OBS_SHARE $FVHOME/swell/obs
   endif
endif
if ( ! $?SWELL_OBS_SHARE_KEEP ) setenv SWELL_OBS_SHARE_KEEP 4

# ---------------------------------------------------------------------------
# Ensemble analysis (GEOSJEDI=2: swell_ens.j runs swell_ana_atmens.csh)
# ---------------------------------------------------------------------------
# SWELL_ENSEMBLE (swell_exp.csh; fvsetup jedi_ens_scheme 1 -> eda, 2 -> getkf2):
# eda: eda_atmos; getkf: localensembleda; getkf2: localensembleda_2steps;
# none: no ensemble analysis (no hybrid ensemble)
if ( ! $?SWELL_ENSEMBLE ) setenv SWELL_ENSEMBLE none

# SWELL_ENS_CRES (swell_exp.csh): cubed-sphere resolution of the ensemble backgrounds
# as npx (C90 -> 91, C180 -> 181). Layout and GSIBEC grid follow from it (see
# swell_ana_atmens.csh). SWELL_ENS_NMEM (swell_exp.csh): number of members.

if ( ! $?SWELL_ENS_NITER )    setenv SWELL_ENS_NITER    50      # EDA inner iterations
if ( ! $?SWELL_ENS_OBS_PERT ) setenv SWELL_ENS_OBS_PERT 0.5     # EDA obs perturbation amplitude
if ( ! $?SWELL_ENS_WALLTIME ) setenv SWELL_ENS_WALLTIME 00:40:00
# Obs thinning rejection fraction; default 0.8 (eda) / 0.75 (getkf), as in jedi_eda/getkf.yaml
#if ( ! $?SWELL_ENS_THIN ) setenv SWELL_ENS_THIN 0.8
