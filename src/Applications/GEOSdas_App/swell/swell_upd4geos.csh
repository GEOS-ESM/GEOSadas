#!/bin/csh -f
#
# swell_upd4geos.csh - make the GEOS model use the JEDI IAU forcing of this cycle
#
# usage: swell_upd4geos.csh nymdb nhmsb nymda nhmsa
#
# Sets in $FVWORK, from $FVWORK/jedi.<nymda>.<nhmsa> (swell_mkiau.csh), what GEOSdas.csm
# (CoupleAnaToGcm_) sets from the GSI analysis:
#   $EXPID.agcm_import_rst.<T>.nc4   JEDI IAU forcing at each IAU time T (hard link to
#                                    jedi.*/iau, else copy; archived in $EXPID.agcmrst.<B>.tar)
#   agcm_import_rst.<T>.nc4 -> $EXPID.agcm_import_rst.<T>.nc4    (read by the GCM)
#   agcm_import_rst         -> $EXPID.agcm_import_rst.<B>.nc4
# IAU times: DO4DIAU=1, every ASYNBKG minutes of the window (TIMEINC minutes), all of
# them required (no mix of GSI and JEDI forcing); DO4DIAU=0, the window begin.
# With DO4DIAU=1 CoupleAnaToGcm_ makes no GSI IAU (GEOSJEDI=2, SWELL_IAU_OVERWRITE=1),
# so this also writes, at the window end E,
#   $EXPID.agcm09_import_rst.<E>.nc4   $EXPID.ana09.eta.<E>.nc4
# and stages the JEDI analyses as the central analysis of the ensemble:
#   $STAGE4HYBGSI/$EXPID.ana.eta.<T>.nc4   $FVHOME/.DONE_MEM001_analyzer.<A>
# (when HYBRIDGSI and STAGE4HYBGSI are set, and there is no atmens_replay.acq).
# ---------------------------------------------------------------------------

set myname = swell_upd4geos.csh

if ( $#argv < 4 ) then
   echo "usage: $myname nymdb nhmsb nymda nhmsa"
   exit 1
endif

set nymdb = $1
set nhmsb = `echo $2 | awk '{printf "%06d", $1}'`
set nymda = $3
set nhmsa = `echo $4 | awk '{printf "%06d", $1}'`
set hhb   = `echo $nhmsb | cut -c1-2`
set hha   = `echo $nhmsa | cut -c1-2`
set hhmmb = `echo $nhmsb | cut -c1-4`
set yyyymmddhh = ${nymdb}${hhb}

if ( ! $?EXPID || ! $?FVHOME || ! $?FVWORK ) then
   echo "${myname}: EXPID, FVHOME and FVWORK must be defined, aborting"
   exit 1
endif
if ( ! $?DO4DIAU ) setenv DO4DIAU 0
if ( ! $?TIMEINC ) setenv TIMEINC 360
if ( ! $?ASYNBKG ) setenv ASYNBKG 60

set donefile = $FVWORK/.DONE_${myname}.$yyyymmddhh
if ( -e $donefile ) then
   echo "${myname}: already done"
   exit 0
endif

set iaudir = $FVWORK/jedi.${nymda}.${nhmsa}/iau
set anadir = $FVWORK/jedi.${nymda}.${nhmsa}/ana

# --- IAU times read by the GCM (yyyymmdd_hhmm) -------------------------------
set iautags = ( )
if ( $DO4DIAU ) then
   @ winsec = $TIMEINC * 60
   @ frqsec = $ASYNBKG * 60
   if ( $frqsec <= 0 || $frqsec > $winsec ) then
      echo "${myname}: ASYNBKG=$ASYNBKG does not fit TIMEINC=$TIMEINC, aborting"
      exit 1
   endif
   @ nstep = $winsec / $frqsec
   @ i = 0
   while ( $i <= $nstep )
      @ dt = $i * $frqsec
      set t = ( `tick $nymdb $nhmsb $dt` )
      set nhms = `echo $t[2] | awk '{printf "%06d", $1}'`
      set iautags = ( $iautags $t[1]_`echo $nhms | cut -c1-4` )
      @ i++
   end
else
   set iautags = ( ${nymdb}_${hhmmb} )
endif

# --- the JEDI IAU forcing, named as GEOSdas names the GSI one ----------------
cd $FVWORK
foreach tag ( $iautags )
   set src = $iaudir/$EXPID.agcm_import_rst.${tag}z.nc4
   if ( ! -e $src ) then
      echo "${myname}: $src not found, aborting"
      exit 1
   endif
   set dst = $EXPID.agcm_import_rst.${tag}z.nc4
   /bin/rm -f $dst agcm_import_rst.${tag}z.nc4
   /bin/ln -f $src $dst >& /dev/null
   if ( $status ) /bin/cp $src $dst
   if ( ! -e $dst ) then
      echo "${myname}: cannot place $src as $FVWORK/$dst, aborting"
      exit 1
   endif
   /bin/ln -sf $dst agcm_import_rst.${tag}z.nc4
end
/bin/ln -sf $EXPID.agcm_import_rst.${iautags[1]}z.nc4 agcm_import_rst
echo "${myname}: GEOS will use the JEDI IAU forcing at $#iautags time(s): $iautags"

if ( $DO4DIAU ) then

   # --- window end: kept as "09" files (the next cycle reuses the names at this time)
   set etag = ${iautags[$#iautags]}
   set anae = $anadir/$EXPID.jedi_ana.eta.${etag}z.nc4
   if ( ! -e $anae ) then
      echo "${myname}: $anae not found, aborting"
      exit 1
   endif
   /bin/cp -f $EXPID.agcm_import_rst.${etag}z.nc4 $EXPID.agcm09_import_rst.${etag}z.nc4
   /bin/cp -f $anae $EXPID.ana09.eta.${etag}z.nc4

   # --- central analysis for the ensemble (recentering), as CoupleAnaToGcm_ does for GSI
   set stage = 0
   if ( $?HYBRIDGSI && $?STAGE4HYBGSI ) then
      if ( "$HYBRIDGSI" != "/dev/null" && "$STAGE4HYBGSI" != "/dev/null" ) then
         if ( ! -e $FVHOME/run/atmens_replay.acq ) set stage = 1
      endif
   endif
   if ( $stage ) then
      mkdir -p $STAGE4HYBGSI
      foreach tag ( $iautags )
         set ana = $anadir/$EXPID.jedi_ana.eta.${tag}z.nc4
         if ( ! -e $ana ) then
            echo "${myname}: $ana not found, aborting"
            exit 1
         endif
         /bin/cp -f $ana $STAGE4HYBGSI/$EXPID.ana.eta.${tag}z.nc4
      end
      touch $FVHOME/.DONE_MEM001_analyzer.${nymda}${hha}
      echo "${myname}: JEDI analyses staged in $STAGE4HYBGSI (central analysis of the ensemble)"
   endif
endif

ls -l | grep -E "agcm_import_rst|agcm09_import_rst|ana09"

touch $donefile
echo "${myname}: Complete"
exit 0
