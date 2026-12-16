#!/usr/bin/env tcsh

@global_parse `basename $0` "$*" ; if ($status) exit 0

# main variables
set web_data_root = 'https://afni.nimh.nih.gov/pub/dist/edu/data'
set progname      = `basename $0`

# user controlled variables
set CD_dir        = CD
set hash_prog     = sha256sum
set hash_file     = afni_boot_$hash_prog.txt
set topdir        = afni_boot_packages
set web_root      = $web_data_root # might change

set do_clean      = no        # remove downloaded files at the end?
set do_download   = yes       # try to download new files?
set do_install    = no        # extract the tgz packages?
set get_test_data = no        # get test data vs class data
set install_root  = "$HOME"   # where to put extracted tgz packages
set verbosity     = 1         # how much chit-chat

# processed variables
set toppath = afni_boot_packages # (eventual) full path to tgz files

# vars for downloading testing files
set T_web_root    = 'https://afni.nimh.nih.gov/pub/dist/data/testing'
set T_hash_file   = ART_$hash_prog.txt
set T_topdir      = test_data_packages
set T_CD_dir      = TGZ

# ===========================================================================
# help - can only reach via goto SHOW_HELP
goto SKIP_HELP
SHOW_HELP:
    cat << EOF

$progname    - install AFNI bootcamp data packages   ~1~

   An interface for installing the AFNI bootcamp data.  The install files
   will be based on the contents of the relevant hash file.

   1. create a new data directory to hold tgz files ($topdir)
      if it does not exist
      - $topdir can be deleted at the end using "-do_clean yes"

   2. download a list of data files needed for the bootcamp into:
         $topdir
      this list is contained in the downloaded hash file
      - use "-do_download no" to skip the download step

   3. for each needed package that does not exist or is not current :
         - download that (usually tgz) file into '$topdir'

   4. if requested, extract the tgz packages under the -install_root directory
      - use "-do_install yes" to extract the tgz packages
      - use -install_root to specify where to install the packages
        default: -install_root \$HOME

   5. if requested, remove the $topdir download directory tree
      - use "-do_clean yes" to remove the download directory

   ----------------------------------------------------------------------
   terminal options:                                                 ~1~

      -help                : show this help
      -hist                : show the program modification history
      -ver                 : show the program version

   main options:

      -do_download yes/no  : specify whether to download new packages

            default: -do_download $do_download
            example: -do_download no

         Use this option to control whether package (tgz) files are
         downloaded from the AFNI site.

      -do_install  yes/no  : specify whether to install new packages

            default: -do_install $do_install
            example: -do_install yes

         Use this option to control whether package (tgz) files are
         extracted into the install_root directory.

         See -install_root.

      -do_clean yes/no     : remove downloaded files afterward

            default: -do_clean $do_clean
            example: -do_clean yes

         Specify whether to remove the download directory tree:
            $topdir
         Any new execution would require downloading new packages.

      -echo                : set echo in the script

         Use this to become very verbose, as if the script were run (continued)
         with "tcsh -x".  Each shell command is output for it is executed.

      -get_test_data yes/no   : get testing data vs class data

            default: -get_test_data no
            example: -get_test_data yes

         Use this option to get testing data rather than class data.
         It sets:

            web_root  = $T_web_root
            hash_file = $T_hash_file
            topdir    = $T_topdir
            CD_dir    = $T_CD_dir

      -hash_file HFILE     : specify an alternate hash file

            default: -hash_file $hash_file
            example: -hash_file bootcamp_alternate_hash.txt

         Use this option to specify an alternate file with checksums.
         The file has 2 columns, check sums (hash values) and corresponding
         file names.  This hash file must exist under:

            $web_data_root

      -hash_prog PROG      : specify an alternate hash program

            default: -hash_prog $hash_prog
            example: -hash_prog sha1hmac

         Use this option to specify an alternate hashing program.

      -install_root  IDIR  : specify where to install the packages

            default: -install_root \$HOME
            example: -install_root ~/my_afni_data

         Use this option to control which directory packages are extracted
         into.  By default, it is the users \$HOME directory.

      -verb LEVEL          : specify a verbosity level

            default: -verb $verbosity
            example: -verb 2

         Use this option to specify an alternate hashing program.

   ----------------------------------------------------------------------
   generating and testing hash values (not needed to used this program):

      An shasum value or file can be generated by something like:

         # for just one file
         shasum -a 256 CD/afni_handouts.tgz

         # for many files
         shasum -a 256 `cat afni_boot_files.txt`

         # for many files, and save the output
         shasum -a 256 `cat afni_boot_files.txt` > afni_boot_sha256sum.txt

      Files can be tested against stored hash values via something like:

         # test just one file
         grep afni_handouts afni_boot_sha256sum.txt | shasum -c

         # test just one file - just get the status
         grep afni_handouts afni_boot_sha256sum.txt | shasum -c -s

         # test all files within a hash file
         sha256sum -c afni_boot_sha256sum.txt

   ----------------------------------------------------------------------
   examples:                                                         ~1~

      1. download and install (download packages and install them)
         ('-do_download yes' is set by default)

            install_bootcamp_data.tcsh -do_install yes

      2. ... and clean up afterwards (remove downloaded tgz files)

            install_bootcamp_data.tcsh -do_install yes -do_clean yes

      3. download and install, but install them under ~/my_data

            install_bootcamp_data.tcsh -do_install yes -install_root ~/my_data

      4. only download the packages (anything that is not already current)

            install_bootcamp_data.tcsh -do_download yes

      5. only install pre-downloaded packages

            install_bootcamp_data.tcsh -do_download no -do_install yes

      6. specify an alternate hash file

            install_bootcamp_data.tcsh -hash_file short_sha256sum.txt

      7. specify an alternate hash file and an alternate hash program

            install_bootcamp_data.tcsh             \\
               -hash_prog sha1hmac                 \\
               -hash_file boot_hash_sha1hmac.txt

   ----------------------------------------------------------------------
   R Reynolds, Jan, 2026

EOF
exit
SKIP_HELP:

# ===========================================================================
# hist - can only reach via goto SHOW_HIST
goto SKIP_HIST
SHOW_HIST:
  cat << EOF

  history:
     0.1   8 Jan 2026 - initial revision
     0.2  14 Jan 2026 - handle install_root as a relative path
     0.3  19 Oct 2026 - if no download, allow install from above root dir
     0.4  14 Dec 2026 - add -get_test_data, an alternate to class data

EOF
exit
SKIP_HIST:

# ----- corresponding version
set VERSION = "0.4 December 14, 2026"


# ===========================================================================
# begin main program

# ------------------------------------------------------------
# process options (controllable variables are initialized at the top)

# if no args, just show the help
if ( $#argv < 1 ) then
   goto SHOW_HELP
endif

set ac = 1
while ( $ac <= $#argv )
   set arg = "$argv[$ac]"

   # check terminal options, first
   if ( "$arg" == "-help" ) then
      goto SHOW_HELP
   else if ( "$arg" == "-hist" ) then
      goto SHOW_HIST
   else if ( "$arg" == "-ver" ) then
      echo $VERSION
      exit 0

   # main options

   else if ( "$arg" == "-hash_file" ) then
      if ( $ac >= $#argv ) then
         echo "** missing parameter for option '-hash_file'"
         exit 1
      endif

      @ ac += 1
      set hash_file = "$argv[$ac]"

   else if ( "$arg" == "-do_clean" ) then
      if ( $ac >= $#argv ) then
         echo "** missing parameter for option '-do_clean'"
         exit 1
      endif

      @ ac += 1
      set do_clean = "$argv[$ac]"
      if ( "$do_clean" != yes && "$do_clean" != no ) then
         echo "** -do_clean requires yes/no, have $argv[$ac]"
         exit 1
      endif

   else if ( "$arg" == "-do_download" ) then
      if ( $ac >= $#argv ) then
         echo "** missing parameter for option '-do_download'"
         exit 1
      endif

      @ ac += 1
      set do_download = "$argv[$ac]"
      if ( "$do_download" != yes && "$do_download" != no ) then
         echo "** -do_download requires yes/no, have $argv[$ac]"
         exit 1
      endif

   else if ( "$arg" == "-do_install" ) then
      if ( $ac >= $#argv ) then
         echo "** missing parameter for option '-do_install'"
         exit 1
      endif

      @ ac += 1
      set do_install = "$argv[$ac]"
      if ( "$do_install" != yes && "$do_install" != no ) then
         echo "** -do_install requires yes/no, have $argv[$ac]"
         exit 1
      endif

   else if ( "$arg" == "-get_test_data" ) then
      if ( $ac >= $#argv ) then
         echo "** missing parameter for option '-get_test_data'"
         exit 1
      endif

      @ ac += 1
      set get_test_data = "$argv[$ac]"
      if ( "$get_test_data" != yes && "$get_test_data" != no ) then
         echo "** -get_test_data requires yes/no, have $argv[$ac]"
         exit 1
      endif

      if ( "$get_test_data" == yes ) then
         set web_root  = $T_web_root
         set hash_file = $T_hash_file
         set topdir    = $T_topdir
         set CD_dir    = $T_CD_dir
      endif

   else if ( "$arg" == "-hash_prog" ) then
      if ( $ac >= $#argv ) then
         echo "** missing parameter for option '-hash_prog'"
         exit 1
      endif

      @ ac += 1
      set hash_prog = "$argv[$ac]"

   else if ( "$arg" == "-echo" ) then

      set echo

   else if ( "$arg" == "-install_root" ) then
      if ( $ac >= $#argv ) then
         echo "** missing parameter for option '-install_root'"
         exit 1
      endif

      @ ac += 1
      set install_root = "$argv[$ac]"
      if ( ! -d "$install_root" ) then
         echo "** -install_root does not seem to be a directory: $argv[$ac]"
         exit 1
      endif
      # force install_root to be absolute
      cd "$install_root"
      set install_root = `pwd`
      cd -

   else if ( "$arg" == "-verb" ) then
      if ( $ac >= $#argv ) then
         echo "** missing parameter for option '-verb'"
         exit 1
      endif

      @ ac += 1
      set verbosity = "$argv[$ac]"
      set vval = `ccalc -i "int($verbosity)"`
      if ( "$vval" <= 0 && "$verbosity" != 0 ) then
         echo "** -verb requires an integer argument, have $argv[$ac]"
         exit 1
      endif

   else
      echo "** unknown option $ac : '$argv[$ac]'"
      exit 1

   endif

   @ ac += 1
end


# ------------------------------------------------------------
# before anything else (since we might goto), note the full path
# of the download directory, either `pwd` or `pwd`/$topdir
if ( $PWD:t == $topdir ) then
   set toppath = `pwd`
else
   set toppath = `pwd`/$topdir
endif

if ( $verbosity > 1 ) then
   echo "-- have tgz path $toppath"
endif

# ------------------------------------------------------------
# install downloaded data where we are sitting, but look for
# previous installs

if ( $do_download != yes ) then
   echo "-- skipping package download at user request"
   echo ""
   goto DO_INSTALL
endif

# ------------------------------------------------------------
# make sure we have the hash program, or we will need an option
# for a different one
which $hash_prog >& /dev/null
if ( $status ) then
   echo "** missing hash program $hash_prog, cannot proceed"
   exit 1
endif

if ( $verbosity > 1 ) then
   echo "-- found hash program $hash_prog"
endif

# ------------------------------------------------------------
# create or enter $topdir, under which CD should be located
if ( -d $topdir ) then
   echo "-- entering $topdir"
   cd $topdir
else if ( $PWD:t == $topdir ) then
   echo "-- already in valid data root"
else
   echo "-- no $topdir directory yet, will create and work in one"
   \mkdir -p $topdir
   cd $topdir
endif

# make sure there is a CD directory
if ( ! -d $CD_dir ) then
   \mkdir -p $CD_dir
endif

# ------------------------------------------------------------
# get hash_file file and list to check

# note web root
echo "-- using download site, $web_root"

# always get the current shasum file
echo "-- getting hash file, $hash_file"
\rm -f $hash_file
curl -O $web_root/$hash_file >& /dev/null
# check whether this succeeded
if ( $status ) then
   echo "** failed to download $hash_file"
   exit 1
endif
if ( ! -f $hash_file ) then
   echo "** missing download file $hash_file"
   exit 1
endif
\grep '404 Not Found' $hash_file >& /dev/null
if ( ! $status ) then
   echo "** error: 404 Not Found"
   exit 1
endif

echo ""

#  get list of files to run the hash on
set flist = ( `awk '{print $2}' $hash_file` )
echo "-- will check $#flist files"
echo ""

# ------------------------------------------------------------
# first note what needs to be updated
set newfiles = ( )
foreach file ( $flist )
   # is the current file up to date?
   echo "   checking $file ..."

   # only check if file exists, just for visual cleanliness
   if ( -f $file ) then
      \grep $file $hash_file | $hash_prog --status -c -
      if ( ! $status ) then
         continue
      endif
   endif

   echo "++ need to get file: $file"
   set newfiles = ( $newfiles $file )
end

# are we already done?
if ( $#newfiles == 0 ) then
   echo ""
   echo "-- all files are current, yay!"
   echo ""

   # installation might still be requested
   goto DO_INSTALL
endif

# ------------------------------------------------------------
# actually download the files

echo ""
echo "------------------------------------------------------------"
echo "++ need to download $#newfiles package files:"
foreach file ( $newfiles )
   echo "   $file"
end
echo ""

foreach  file ( $newfiles )
   # remove any old one and try to download
   # note any directory and trailing file name
   set fdir = `dirname $file`
   set dfile = $file:t
   if ( -f $file ) \rm -f $file
   if ( -f $dfile ) \rm -f $dfile

   # and try to download, terminating script on failure
   echo "-- downloading $file ..."
   curl -O $web_root/$file >& /dev/null
   if ( $status ) then
      echo "** failed to download $file"
      exit 1
   endif

   # success! just make sure the file is in the correct directory
   if ( $fdir != '.' ) then
      \mv $dfile $fdir
   endif
end


# ------------------------------------------------------------
# actually install everything, if requested...
DO_INSTALL:

if ( $do_install != yes ) then
   echo "------------------------------------------------------------"
   echo "-- no actual install of downloaded tgz packages requested"
   echo ""
   goto DO_CLEAN
endif

echo "-- installing all data packages under:"
echo "   $install_root"
echo ""

# allow for being in the parent dir, if downloading is not requested
if ( -d $topdir ) then
   echo "-- entering $topdir"
   cd $topdir
endif

# just verify that we have the hash file
if ( ! -f $hash_file ) then
   echo "** missing $hash_file, consider '-do_download yes'"
   echo ""
   exit 1
endif

# note the packages - we will install only tgz packages
# (if $get_test_data, only install new packages - ponder: check dest for dir?)
if ( 0 && $get_test_data == "yes" ) then
   # for test data, assemble from any tgz files in $newfiles
   set packlist = ( )
   foreach file ( $newfiles )
      if ( $file =~ *.tgz ) then
         set packlist = ( $packlist $file )
      endif
   end
else
   # for class data, install all tgz package (to clean old data)
   set packlist = ( `awk '/tgz/ {print $2}' $hash_file` )
endif

# note the directory root for all tgz packages
set packagedir = `pwd`

# then go to the install_root and get to work
cd "$install_root"

# first remove existing directories
set remove_dirs = ()
foreach tgzfile ( $packlist )
   set tfile = $tgzfile:t
   set tdir = $tfile:r
   if ( -d $tdir ) then
      set remove_dirs = ( $remove_dirs $tdir )
   endif
end

# delete the old results
if ( $#remove_dirs > 0 ) then
   echo "-- removing old directories..."
   foreach rdir ( $remove_dirs )
      echo "   removing $rdir ..."
      \rm -fr $rdir
   end
   echo ""
else
   echo "-- no old directories to remove"
   echo ""
endif

# install the packages
echo "++ installing $#packlist packages..."
foreach tgzfile ( $packlist )
   echo "   extracting $tgzfile ..."
   tar xfz $packagedir/$tgzfile
end
echo ""


# ------------------------------------------------------------
# clean up after ourselves
DO_CLEAN:

if ( $do_clean != yes ) then
   echo "------------------------------------------------------------"
   echo "-- no cleanup of tgz packages requested"
   echo ""
   goto DO_EXIT
endif

if ( $do_install != yes ) then
   echo "-- cleaning but not installing, as you wish..."
   echo ""
endif

echo "-- will remove install directory:"
echo "   $toppath"
echo ""

\rm -fr $toppath

DO_EXIT:
if ( $do_clean != yes ) then
   echo "-- tgz packages are under $topdir"
   echo ""
endif

