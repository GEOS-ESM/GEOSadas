#!/bin/csh -f
#
# swell_obs_stage.csh - observations and bias correction of one cycle, as swell reads them
#
# usage: swell_obs_stage.csh nymdb nhmsb nymda nhmsa obsdir
#
#   nymdb nhmsb  beginning of the analysis window
#   nymda nhmsa  analysis time
#   obsdir       directory to fill (normally <ioda_locations_not_in_r2d2>/<A>T..Z/geos_atmosphere)
#
# Links $FVWORK/ioda.<nymda>_<hh>0000/* (swell_gsi2ioda.csh, or SWELL_OFFLINE_IODA_DIR links)
# into obsdir, then the bias correction at the background time (ptag = window begin - TIMEINC):
#   GSI bootstrap: <sensor>.<ptag>.satbias_cov.nc4 -> satbias file,
#                  aircraft_abias_air.<ptag>.nc4   -> aircraft_temperature.<ptag>.acftbias{,_cov}
#   cycled VarBC (SWELL_FEEDBACK_VARBC=1): files at ptag in $SWELL_VARBC_DIR replace those.
# Used by swell_ana_central.csh and by swell_driver.csh obsonly (first cycle).
# ---------------------------------------------------------------------------

set myname = swell_obs_stage.csh

if ( $#argv < 5 ) then
   echo "usage: $myname nymdb nhmsb nymda nhmsa obsdir"
   exit 1
endif

set nymdb  = $1
set nhmsb  = `echo $2 | awk '{printf "%06d", $1}'`
set nymda  = $3
set nhmsa  = `echo $4 | awk '{printf "%06d", $1}'`
set obsdir = $5
set hhb    = `echo $nhmsb | cut -c1-2`
set hha    = `echo $nhmsa | cut -c1-2`

if ( ! $?EXPID || ! $?FVHOME || ! $?FVWORK ) then
   echo "${myname}: EXPID, FVHOME and FVWORK must be defined, aborting"
   exit 1
endif
if ( ! $?TIMEINC ) setenv TIMEINC 360
if ( ! $?SWELL_FEEDBACK_VARBC || ! $?SWELL_VARBC_DIR ) then
   if ( ! -e $FVHOME/run/swell/swell_config.csh ) then
      echo "${myname}: $FVHOME/run/swell/swell_config.csh not found, aborting"
      exit 1
   endif
   source $FVHOME/run/swell/swell_config.csh
endif

# ptag: previous window begin = background time of the bias correction
@ dtsec = $TIMEINC * 60
set pdate = ( `tick $nymdb $nhmsb -$dtsec` )
if ( $#pdate != 2 ) then
   echo "${myname}: tick failed, aborting"
   exit 1
endif
set hhp  = `echo $pdate[2] | awk '{printf "%06d", $1}' | cut -c1-2`
set ptag = $pdate[1]T${hhp}0000Z

# --- observations ----------------------------------------------------------
set iodasrc = $FVWORK/ioda.${nymda}_${hha}0000
set nsrc = `find -H $iodasrc -maxdepth 1 \( -type f -o -type l \) |& grep -c "^$iodasrc/"`
if ( $nsrc == 0 ) then
   echo "${myname}: no IODA input in $iodasrc, aborting"
   exit 1
endif

mkdir -p $obsdir
foreach f ( `find -H $iodasrc -maxdepth 1 \( -type f -o -type l \)` )
   ln -sf $f $obsdir/
end
cd $obsdir

# bootstrap from GSI biases: satbias covariance = satbias file, aircraft bias renamed
foreach f ( `find -H . -maxdepth 1 -name "*.${ptag}.satbias.nc4"` )
   set sensor = `basename $f .${ptag}.satbias.nc4`
   if ( ! -e ${sensor}.${ptag}.satbias_cov.nc4 ) then
      ln -sf $f:t ${sensor}.${ptag}.satbias_cov.nc4
   endif
end
if ( -e aircraft_abias_air.${ptag}.nc4 ) then
   if ( ! -e aircraft_temperature.${ptag}.acftbias ) then
      ln -sf aircraft_abias_air.${ptag}.nc4 aircraft_temperature.${ptag}.acftbias
   endif
   if ( ! -e aircraft_temperature.${ptag}.acftbias_cov ) then
      ln -sf aircraft_abias_air.${ptag}.nc4 aircraft_temperature.${ptag}.acftbias_cov
   endif
endif

# cycled VarBC: previous JEDI output at this background time replaces the GSI biases
set vbcsrc = "GSI (bootstrap)"
if ( $SWELL_FEEDBACK_VARBC ) then
   set prev = ()
   if ( -d $SWELL_VARBC_DIR ) set prev = ( `find -H $SWELL_VARBC_DIR -maxdepth 1 -type f -name "*.${ptag}.*"` )
   if ( $#prev > 0 ) then
      foreach f ( $prev )
         ln -sf $f $f:t
      end
      set vbcsrc = "JEDI $SWELL_VARBC_DIR ($#prev files)"
   else
      echo "${myname}: WARNING: no VarBC at $ptag in $SWELL_VARBC_DIR, using GSI biases"
   endif
endif
echo "${myname}: $nsrc IODA input file(s) staged in $obsdir; bias correction from $vbcsrc"
exit 0
