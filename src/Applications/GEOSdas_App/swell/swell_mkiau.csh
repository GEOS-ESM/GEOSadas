#!/bin/csh -f
#
# swell_mkiau.csh - GEOS analyses and IAU forcing from the central JEDI increment(s)
#
# usage: swell_mkiau.csh nymdb nhmsb nymda nhmsa
#
#   nymdb nhmsb  beginning of the analysis window (IAU start)
#   nymda nhmsa  analysis time
#
# In $JEDIWORK=$FVWORK/jedi.<nymda>.<nhmsa> (as left by swell_ana_central.csh):
#   inc/$EXPID.jedi_inc1.eta.<yyyymmdd_hhmmss>z.nc4   lat-lon JEDI increment(s)
#      one file   3D-Var/3D-FGAT: the increment holds for the whole window
#      N files    4D (e.g. 4DEnVar): one increment at each IAU time
# IAU times T:
#   DO4DIAU=1  every ASYNBKG minutes from the window begin to its end (TIMEINC minutes),
#              as the GSI 4D-IAU (ana4dupd.pl); with one increment, the analysis at T is
#              the background at T plus that increment
#   DO4DIAU=0  the analysis time only (3D-IAU)
# produces, for each T:
#   ana/$EXPID.jedi_ana.eta.<T>.nc4      dyn_jediupd.x: lat-lon bkg(T) + increment
#   iau/$EXPID.agcm_import_rst.<T>.nc4   mkiau.x (IAU_DATE/IAU_TIME = T)
#   inc/$EXPID.jedi_inc.eta.<T>.nc4      increment on the bkg grid (when grids differ)
# With one increment mkiau.x runs once, at the analysis time, and the other IAU times
# get that file (hard link; SWELL_MKIAU_EACH_TIME=1: mkiau.x at every IAU time).
# (DO4DIAU=0: the single IAU file is tagged with the window begin, as GEOSdas expects)
# and $FVWORK/$EXPID.jedi_{agcmrst,ana,inc}.<B>.tar
#
# Lat-lon backgrounds: $FVHOME/recycle/$EXPID.bkg??_eta_rst.<date>.nc4
# mkiau resource: mkiau.rc.tenv ($FVHOME/run/swell, else $FVROOT/etc/swell), with
# ANADATE ANATIME ANAFNAME BKGFNAME AGCMIMPRST filled at run time.
# ---------------------------------------------------------------------------

set myname = swell_mkiau.csh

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
set hhmma = `echo $nhmsa | cut -c1-4`
set yyyymmddhh = ${nymda}${hha}

if ( ! $?EXPID || ! $?FVHOME || ! $?FVWORK ) then
   echo "${myname}: EXPID, FVHOME and FVWORK must be defined, aborting"
   exit 1
endif
if ( ! $?SWELL_MKIAU_MPIRUN ) setenv SWELL_MKIAU_MPIRUN mpirun
if ( ! $?SWELL_MKIAU_EACH_TIME ) setenv SWELL_MKIAU_EACH_TIME 0
if ( ! $?DO4DIAU )            setenv DO4DIAU 0
if ( ! $?TIMEINC )            setenv TIMEINC 360
if ( ! $?ASYNBKG )            setenv ASYNBKG 60

set donefile = $FVWORK/.DONE_${myname}.$yyyymmddhh
if ( -e $donefile ) then
   echo "${myname}: already done"
   exit 0
endif

set mydir = `dirname $0`
set mydir = `cd $mydir && pwd`

set rctmpl = ""
foreach d ( $FVHOME/run/swell $mydir/../etc/swell $mydir/etc )
   if ( "$rctmpl" == "" && -e $d/mkiau.rc.tenv ) set rctmpl = $d/mkiau.rc.tenv
end
if ( "$rctmpl" == "" ) then
   echo "${myname}: cannot find mkiau.rc.tenv, aborting"
   exit 1
endif

setenv JEDIWORK $FVWORK/jedi.${nymda}.${nhmsa}
if ( ! -d $JEDIWORK/inc ) then
   echo "${myname}: $JEDIWORK/inc not found, aborting"
   exit 1
endif
cd $JEDIWORK
mkdir -p ana bkg iau

# --- lat-lon backgrounds (GEOSdas removes some from FVWORK when GSI runs) ---
# (links named like archived files: keep fvarchive out of bkg/)
touch bkg/.no_archiving
foreach fn ( `find -H $FVHOME/recycle -maxdepth 1 -name "${EXPID}.bkg*_eta_rst.*.nc4"` )
   set sfx = `basename $fn | cut -d. -f3-`
   ln -sf $fn bkg/$EXPID.bkg.eta.$sfx
end

# --- IAU times (yyyymmdd_hhmm) ---------------------------------------------
set iautags = ( )
if ( $DO4DIAU ) then
   @ winsec = $TIMEINC * 60
   @ frqsec = $ASYNBKG * 60
   if ( $frqsec <= 0 || $frqsec > $winsec ) then
      echo "${myname}: ASYNBKG=$ASYNBKG does not fit TIMEINC=$TIMEINC, aborting"
      exit 1
   endif
   @ rem = $winsec % $frqsec
   if ( $rem != 0 ) then
      echo "${myname}: TIMEINC=$TIMEINC is not a multiple of ASYNBKG=$ASYNBKG, aborting"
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
   set iautags = ( ${nymda}_${hhmma} )
endif

# --- increment(s) ----------------------------------------------------------
set incs = ( `find -H inc -maxdepth 1 -name "$EXPID.jedi_inc1.eta.*.nc4" | sort` )
if ( $#incs == 0 ) then
   echo "${myname}: no inc/$EXPID.jedi_inc1.eta.*.nc4, aborting"
   exit 1
endif
if ( $#incs == 1 ) then
   # 3D-Var/3D-FGAT: one increment for the whole window (FGAT writes it at the
   # window begin); tag it with the analysis time
   set inc3d = inc/$EXPID.jedi_inc1.eta.${nymda}_${nhmsa}z.nc4
   if ( "$incs[1]" != "$inc3d" ) then
      /bin/mv $incs[1] $inc3d
      reset_time.x $inc3d $nymda $nhmsa -9
   endif
   echo "${myname}: one (3D) increment, used at $#iautags IAU time(s): $iautags"
else
   echo "${myname}: $#incs (4D) increments for $#iautags IAU time(s): $iautags"
endif

# --- where mkiau.x runs -----------------------------------------------------
# With one (3D) increment the IAU forcing is the same at every IAU time: mkiau.x
# runs once, at the analysis time, and the other IAU times get that file (hard
# link). The time stored in the file does not matter: the GCM (exact replay)
# reads it with MAPL_ESMFStateReadFromFile, which ignores it.
# SWELL_MKIAU_EACH_TIME=1: mkiau.x at every IAU time, from bkg(T) + increment.
# With 4D increments mkiau.x always runs at every IAU time.
set atag = ${nymda}_${hhmma}
set mkiau_once = 0
if ( $#incs == 1 && ! $SWELL_MKIAU_EACH_TIME ) set mkiau_once = 1
set mkiautags = ( $iautags )
if ( $mkiau_once ) set mkiautags = ( $atag )

# analyses at every IAU time, and where mkiau.x runs
set anatags = ( $iautags )
foreach tag ( $mkiautags )
   set found = 0
   foreach t ( $anatags )
      if ( "$t" == "$tag" ) set found = 1
   end
   if ( ! $found ) set anatags = ( $anatags $tag )
end

# --- analysis = background + increment, at each time ------------------------
foreach tag ( $anatags )
   set nymd = `echo $tag | cut -c1-8`
   set hhmm = `echo $tag | cut -c10-13`
   set nhms = ${hhmm}00

   set bkgfn = bkg/$EXPID.bkg.eta.${tag}z.nc4
   if ( ! -e $bkgfn ) then
      echo "${myname}: $bkgfn not found (from $FVHOME/recycle), aborting"
      exit 1
   endif
   if ( $#incs == 1 ) then
      set incfn  = $inc3d
      set incout = NULL
      if ( "$tag" == "$atag" ) set incout = inc/$EXPID.jedi_inc.eta.${tag}z.nc4
   else
      set incfn  = inc/$EXPID.jedi_inc1.eta.${nymd}_${nhms}z.nc4
      set incout = inc/$EXPID.jedi_inc.eta.${tag}z.nc4
      if ( ! -e $incfn ) then
         echo "${myname}: no JEDI increment at ${tag}z ($incfn), aborting"
         exit 1
      endif
   endif

   set anafn = ana/$EXPID.jedi_ana.eta.${tag}z.nc4
   /bin/rm -f $anafn
   dyn_jediupd.x $nymd $nhms -o $incout $bkgfn $incfn $anafn
   if ( $status || ! -e $anafn ) then
      echo "${myname}: dyn_jediupd.x failed to create $anafn, aborting"
      exit 1
   endif
   echo "${myname}: ${tag}z: $bkgfn + $incfn -> $anafn"
end

# --- IAU forcing ------------------------------------------------------------
touch input.nml
foreach tag ( $mkiautags )
   set nymd = `echo $tag | cut -c1-8`
   set hhmm = `echo $tag | cut -c10-13`
   set nhms = ${hhmm}00
   set bkgfn = bkg/$EXPID.bkg.eta.${tag}z.nc4
   set anafn = ana/$EXPID.jedi_ana.eta.${tag}z.nc4
   set iaufn = iau/$EXPID.agcm_import_rst.${tag}z.nc4
   /bin/rm -f $iaufn
   setenv ANADATE    $nymd
   setenv ANATIME    $nhms
   setenv ANAFNAME   $anafn
   setenv BKGFNAME   $bkgfn
   setenv AGCMIMPRST $iaufn
   vED -env $rctmpl -o mkiau.rc
   set nx = `echorc.x -rc mkiau.rc NX`
   set ny = `echorc.x -rc mkiau.rc NY`
   @ ncpus = $nx * $ny
   $SWELL_MKIAU_MPIRUN -np $ncpus mkiau.x
   if ( $status || ! -e $iaufn ) then
      echo "${myname}: mkiau.x failed to create $iaufn, aborting"
      exit 1
   endif
   echo "${myname}: ${tag}z: mkiau.x -> $iaufn"
end

# --- one mkiau.x run: the same forcing at the other IAU times ---------------
if ( $mkiau_once ) then
   set src = iau/$EXPID.agcm_import_rst.${atag}z.nc4
   foreach tag ( $iautags )
      if ( "$tag" == "$atag" ) continue
      set dst = iau/$EXPID.agcm_import_rst.${tag}z.nc4
      /bin/rm -f $dst
      /bin/ln -f $src $dst >& /dev/null
      if ( $status ) /bin/cp $src $dst
      if ( ! -e $dst ) then
         echo "${myname}: cannot make $dst from $src, aborting"
         exit 1
      endif
   end
   echo "${myname}: one mkiau.x run (${atag}z); the same IAU forcing at: $iautags"
endif

# 3D-IAU: the single IAU file carries the time tag of the IAU start (as GEOSdas expects)
if ( ! $DO4DIAU ) then
   /bin/mv iau/$EXPID.agcm_import_rst.${nymda}_${hhmma}z.nc4 iau/$EXPID.agcm_import_rst.${nymdb}_${hhmmb}z.nc4
endif

# --- archive ---------------------------------------------------------------
cd iau
tar cf $FVWORK/$EXPID.jedi_agcmrst.${nymdb}_${hhb}z.tar $EXPID.agcm_import_rst.*
cd ../ana
tar cf $FVWORK/$EXPID.jedi_ana.${nymdb}_${hhb}z.tar $EXPID.jedi_ana*.nc4
cd ../inc
tar cf $FVWORK/$EXPID.jedi_inc.${nymdb}_${hhb}z.tar $EXPID.jedi_*.nc4
cd $JEDIWORK

touch $donefile
echo "${myname}: Complete"
exit 0
