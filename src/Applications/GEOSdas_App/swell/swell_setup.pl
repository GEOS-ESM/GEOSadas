#!/usr/bin/env perl
#
# swell_setup.pl - install the swell layer into a GEOS-ADAS experiment (called by fvsetup)
#
# usage: swell_setup.pl -fvhome DIR -fvroot DIR [-set KEY=VALUE ...]
#                       [-mkiau IM,JM,LM] [-rst4fcst ARCHIVE,EXPID]
#                       [-ebkgx EXPARCDIR,EXPID,YYYYMMDD,HH]
#
#   (always)            copy $FVROOT/etc/swell/swell_config.csh, unchanged, to $FVHOME/run/swell
#   -set KEY=VALUE      experiment setting written to $FVHOME/run/swell/swell_exp.csh
#                       (repeatable; a later call updates the same key)
#   -mkiau IM,JM,LM     $FVHOME/run/swell/mkiau.rc.tmpl from $FVROOT/etc/swell/mkiau.rc.tmpl,
#                       with @AGCM_IM, @AGCM_JM, @AGCM_LM filled in for the AGCM grid
#   -rst4fcst ARCH,EXP  in $FVHOME/fcst/rst4fcst.acq, replace the GSI IAU (agcm_import_rst)
#                       by the JEDI IAU archive (jedi_agcmrst); the restart line stays
#   -ebkgx ARC,EXP,D,H  cubed member backgrounds of the initial ensemble (read by
#                       swell_ana_atmens.csh on the first cycle): from the archive tar
#                       ARC/atmens/Y%Y/M%m/<src>.atmens_ebkgx.D_Hz.tar (<src> = basename
#                       of ARC) into $FVHOME/atmens/ensbkgx/memNNN, for the members
#                       installed in $FVHOME/atmens, file names renamed <src>. -> EXP.
#
# swell_exp.csh holds the experiment settings as "if ( ! $?KEY ) setenv KEY VALUE", so
# they can still be overridden from the environment at run time; swell_config.csh
# reads it ahead of its own defaults.
#=========================================================================================

use strict;
use warnings;
use File::Basename qw(basename);
use File::Compare qw(compare);
use File::Copy qw(copy);
use File::Path qw(make_path remove_tree);
use Getopt::Long;

my ($fvhome, $fvroot, @sets, $mkiau, $rst4fcst, $ebkgx);
GetOptions( "fvhome=s"   => \$fvhome,
            "fvroot=s"   => \$fvroot,
            "set=s"      => \@sets,
            "mkiau=s"    => \$mkiau,
            "rst4fcst=s" => \$rst4fcst,
            "ebkgx=s"    => \$ebkgx ) or usage();
usage() unless ( $fvhome and $fvroot );

my $etc    = "$fvroot/etc/swell";
my $rundir = "$fvhome/run/swell";
make_path($rundir);

install_config();
set_exp(@sets) if @sets;
install_mkiau($mkiau) if $mkiau;
add_rst4fcst($rst4fcst) if $rst4fcst;
restore_ebkgx($ebkgx) if $ebkgx;
exit 0;

#-----------------------------------------------------------------------------------------
sub install_config {
    my ($src, $dst) = ("$etc/swell_config.csh", "$rundir/swell_config.csh");

    copy($src, $dst) or die ">>> ERROR <<< cannot copy $src to $dst: $!\n";
    die ">>> ERROR <<< $dst differs from $src\n" unless ( compare($src, $dst) == 0 );
}

#-----------------------------------------------------------------------------------------
sub set_exp {
    my (@kv) = @_;
    my $exp = "$rundir/swell_exp.csh";
    my (%val, @order);

    # current settings (if any)
    if ( -e $exp ) {
        open(my $in, "<", $exp) or die ">>> ERROR <<< cannot read $exp: $!\n";
        while ( my $line = <$in> ) {
            next unless ( $line =~ /^\s*if\s*\(\s*!\s*\$\?(\w+)\s*\)\s*setenv\s+(\w+)\s+(.*?)\s*$/ );
            push @order, $1 unless exists $val{$1};
            $val{$1} = $3;
        }
        close($in);
    }

    foreach my $s (@kv) {
        my ($k, $v) = split(/=/, $s, 2);
        die ">>> ERROR <<< bad -set '$s' (expected KEY=VALUE)\n" unless ( defined $v and $k =~ /^\w+$/ );
        $v = "\"\"" if ( $v eq "" );
        push @order, $k unless exists $val{$k};
        $val{$k} = $v;
    }

    open(my $out, ">", $exp) or die ">>> ERROR <<< cannot write $exp: $!\n";
    print $out "#!/bin/csh\n"
        .      "#\n"
        .      "# swell_exp.csh - settings of this experiment for the swell layer (GEOSJEDI=2)\n"
        .      "#\n"
        .      "# Written by fvsetup (swell_setup.pl -set KEY=VALUE); read by swell_config.csh\n"
        .      "# ahead of its defaults. Environment variables of the same name take precedence.\n"
        .      "# ---------------------------------------------------------------------------\n";
    printf $out "if ( ! \$?%s ) setenv %s %s\n", $_, $_, $val{$_} foreach @order;
    close($out);
    print "swell_setup.pl: $exp: " . join(" ", map { "$_=$val{$_}" } @order) . "\n";
}

#-----------------------------------------------------------------------------------------
sub install_mkiau {
    my ($grid) = @_;
    my ($im, $jm, $lm) = split(/,/, $grid);
    die ">>> ERROR <<< bad -mkiau '$grid' (expected IM,JM,LM)\n" unless ( $im and $jm and $lm );
    my ($src, $dst) = ("$etc/mkiau.rc.tmpl", "$rundir/mkiau.rc.tmpl");
    open(my $in, "<", $src)  or die ">>> ERROR <<< cannot read $src: $!\n";
    open(my $out, ">", $dst) or die ">>> ERROR <<< cannot write $dst: $!\n";
    while ( my $line = <$in> ) {
        $line =~ s/\@AGCM_IM/$im/g;
        $line =~ s/\@AGCM_JM/$jm/g;
        $line =~ s/\@AGCM_LM/$lm/g;
        print $out $line;
    }
    close($in);
    close($out);
    print "swell_setup.pl: $dst for ${im}x${jm}x${lm}\n";
}

#-----------------------------------------------------------------------------------------
sub add_rst4fcst {
    my ($arg) = @_;
    my ($archive, $expid) = split(/,/, $arg);
    die ">>> ERROR <<< bad -rst4fcst '$arg' (expected ARCHIVE,EXPID)\n" unless ( $archive and $expid );
    $archive =~ s|/+$||;
    my $acq  = "$fvhome/fcst/rst4fcst.acq";
    my $line = "$archive/$expid/jedi/rs/Y%y4/M%m2/$expid.jedi_agcmrst.%y4%m2%d2_%h2z.tar";

    # the forecast restarts stay; the GSI IAU (agcm_import_rst) gives way to the JEDI one
    unless ( -e $acq ) {
        print "swell_setup.pl: no $acq, forecast acquire not changed\n";
        return;
    }
    open(my $in, "<", $acq) or die ">>> ERROR <<< cannot read $acq: $!\n";
    my @lines = grep { !/\.agcm_import_rst\./ and !/\.jedi_agcmrst\./ } <$in>;
    close($in);
    open(my $out, ">", $acq) or die ">>> ERROR <<< cannot write $acq: $!\n";
    print $out @lines, "$line\n";
    close($out);
    print "swell_setup.pl: $acq acquires the JEDI IAU forcing\n";
}

#-----------------------------------------------------------------------------------------
sub restore_ebkgx {
    my ($arg) = @_;
    my ($exparcdir, $newid, $ymd, $hh) = split(/,/, $arg);
    die ">>> ERROR <<< bad -ebkgx '$arg' (expected EXPARCDIR,EXPID,YYYYMMDD,HH)\n"
        unless ( $exparcdir and $newid and $ymd and defined($hh) );
    my ($yyyy, $mm) = ( $ymd =~ /^(\d{4})(\d{2})\d{2}$/ );
    die ">>> ERROR <<< bad date in -ebkgx '$arg'\n" unless ( $yyyy and $hh =~ /^\d{2}$/ );

    $exparcdir =~ s|/+$||;
    my $oldid  = basename($exparcdir);
    my $tag    = "${ymd}_${hh}z";
    my $tar    = "$exparcdir/atmens/Y$yyyy/M$mm/$oldid.atmens_ebkgx.$tag.tar";
    my $atmens = "$fvhome/atmens";

    unless ( -e $tar ) {
        print "swell_setup.pl: WARNING: no $tar;\n"
            . "swell_setup.pl: WARNING: provide $atmens/ensbkgx/memNNN before the first cycle\n";
        return;
    }
    die ">>> ERROR <<< no ensemble directory $atmens\n" unless ( -d $atmens );
    chdir($atmens) or die ">>> ERROR <<< cannot cd to $atmens: $!\n";

    my $untar = "$fvroot/bin/parallel-untar.py";
    my $cmd   = ( -x $untar ) ? "$untar $tar 16" : "tar -xf $tar";
    print "swell_setup.pl: $cmd\n";
    system($cmd) == 0 or die ">>> ERROR <<< failed: $cmd\n";

    my $src = "$oldid.atmens_ebkgx.$tag/ensbkgx";
    die ">>> ERROR <<< no $src in $tar\n" unless ( -d $src );
    make_path("ensbkgx");
    system("touch ensbkgx/.no_archiving");

    my $nmem = 0;
    foreach my $mem ( sort glob("mem[0-9][0-9][0-9]") ) {
        next unless ( -d $mem );
        unless ( -d "$src/$mem" ) {
            print "swell_setup.pl: WARNING: $mem has no cubed backgrounds in $tar\n";
            next;
        }
        make_path("ensbkgx/$mem");
        foreach my $f ( glob("$src/$mem/*") ) {
            (my $new = basename($f)) =~ s/^\Q$oldid\E\./$newid./;
            rename($f, "ensbkgx/$mem/$new") or die ">>> ERROR <<< cannot move $f: $!\n";
        }
        $nmem++;
    }
    remove_tree("$oldid.atmens_ebkgx.$tag");
    print "swell_setup.pl: $atmens/ensbkgx: cubed backgrounds of $nmem member(s) from $tar\n";
}

#-----------------------------------------------------------------------------------------
sub usage {
    print "usage: swell_setup.pl -fvhome DIR -fvroot DIR [-set KEY=VALUE ...]\n"
        . "                      [-mkiau IM,JM,LM] [-rst4fcst ARCHIVE,EXPID]\n"
        . "                      [-ebkgx EXPARCDIR,EXPID,YYYYMMDD,HH]\n";
    exit 1;
}
