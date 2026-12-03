#!/usr/bin/env perl
#
# swell_setup.pl - install the swell layer into a GEOS-ADAS experiment (called by fvsetup)
#
# usage: swell_setup.pl -fvhome DIR -fvroot DIR [-set KEY=VALUE ...]
#                       [-mkiau IM,JM,LM] [-rst4fcst ARCHIVE,EXPID]
#
#   (always)            copy $FVROOT/etc/swell/swell_config.csh, unchanged, to $FVHOME/run/swell
#   -set KEY=VALUE      experiment setting written to $FVHOME/run/swell/swell_exp.csh
#                       (repeatable; a later call updates the same key)
#   -mkiau IM,JM,LM     $FVHOME/run/swell/mkiau.rc.tmpl from $FVROOT/etc/swell/mkiau.rc.tmpl,
#                       with @AGCM_IM, @AGCM_JM, @AGCM_LM filled in for the AGCM grid
#   -rst4fcst ARCH,EXP  in $FVHOME/fcst/rst4fcst.acq, replace the GSI IAU (agcm_import_rst)
#                       by the JEDI IAU archive (jedi_agcmrst); the restart line stays
#
# swell_exp.csh holds the experiment settings as "if ( ! $?KEY ) setenv KEY VALUE", so
# they can still be overridden from the environment at run time; swell_config.csh
# reads it ahead of its own defaults.
#=========================================================================================

use strict;
use warnings;
use File::Compare qw(compare);
use File::Copy qw(copy);
use File::Path qw(make_path);
use Getopt::Long;

my ($fvhome, $fvroot, @sets, $mkiau, $rst4fcst);
GetOptions( "fvhome=s"   => \$fvhome,
            "fvroot=s"   => \$fvroot,
            "set=s"      => \@sets,
            "mkiau=s"    => \$mkiau,
            "rst4fcst=s" => \$rst4fcst ) or usage();
usage() unless ( $fvhome and $fvroot );

my $etc    = "$fvroot/etc/swell";
my $rundir = "$fvhome/run/swell";
make_path($rundir);

install_config();
set_exp(@sets) if @sets;
install_mkiau($mkiau) if $mkiau;
add_rst4fcst($rst4fcst) if $rst4fcst;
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
sub usage {
    print "usage: swell_setup.pl -fvhome DIR -fvroot DIR [-set KEY=VALUE ...]\n"
        . "                      [-mkiau IM,JM,LM] [-rst4fcst ARCHIVE,EXPID]\n";
    exit 1;
}
