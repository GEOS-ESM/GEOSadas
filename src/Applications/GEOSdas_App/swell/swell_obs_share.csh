#!/bin/csh -f
#
# swell_obs_share.csh - keep the observations and bias correction of one cycle for the
#                       ensemble analysis (swell_ana_atmens.csh) of the same cycle
#
# usage: swell_obs_share.csh nymda nhmsa obsdir
#
#   nymda nhmsa  analysis time
#   obsdir       staged inputs (swell_obs_stage.csh); links are dereferenced
#
# Copies obsdir to $SWELL_OBS_SHARE/<nymda>T<nhmsa>Z/geos_atmosphere (swell_config.csh:
# $FVHOME/swell/obs, outside $FVWORK) and keeps the latest SWELL_OBS_SHARE_KEEP cycles.
# Used by swell_ana_central.csh and by swell_driver.csh obsonly (first cycle).
# ---------------------------------------------------------------------------

set myname = swell_obs_share.csh

if ( $#argv < 3 ) then
   echo "usage: $myname nymda nhmsa obsdir"
   exit 1
endif

set nymda  = $1
set nhmsa  = `echo $2 | awk '{printf "%06d", $1}'`
set obsdir = $3

if ( ! $?SWELL_OBS_SHARE && $?FVHOME ) then
   if ( -e $FVHOME/run/swell/swell_config.csh ) source $FVHOME/run/swell/swell_config.csh
endif
if ( ! $?SWELL_OBS_SHARE ) then
   echo "${myname}: SWELL_OBS_SHARE not set, observations not saved for the ensemble"
   exit 0
endif

set nobs = `find -H $obsdir -maxdepth 1 \( -type f -o -type l \) |& grep -c "^$obsdir/"`
if ( $nobs == 0 ) then
   echo "${myname}: no inputs in $obsdir, aborting"
   exit 1
endif

set share = $SWELL_OBS_SHARE/${nymda}T${nhmsa}Z/geos_atmosphere
/bin/rm -rf $share
mkdir -p $share
/bin/cp -L $obsdir/* $share/
if ( $status ) then
   echo "${myname}: failed to copy the inputs of this analysis to $share, aborting"
   exit 1
endif
if ( ! $?SWELL_OBS_SHARE_KEEP ) setenv SWELL_OBS_SHARE_KEEP 4
@ k1 = $SWELL_OBS_SHARE_KEEP + 1
foreach d ( `find -H $SWELL_OBS_SHARE -mindepth 1 -maxdepth 1 -type d -name "*T*Z" | sort -r | tail -n +$k1` )
   /bin/rm -rf $d
end
echo "${myname}: observations and biases for the ensemble saved in $share ($nobs files)"
exit 0
