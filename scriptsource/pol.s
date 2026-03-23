#! /bin/csh
#  pol is a csh script to format a Fortran program using ISTPL.
#    (via the combined tool fragment ISTLP = ISTLX/ISTPL)
#
#
#  Invocation:
#
#  pol Polish_option_file Fortran_source_file
#
#  Polish_option_file is the name of a file containing Polish options used in
#  reconstructing the transformed Fortran.  If Polish_option_file is "-"
#  then default Polish options will be used.
#
#  Check command line validity.
if ( $#argv < 2 ) then
TOOLPACKPATH/util/echoerr \
Invocation:
TOOLPACKPATH/util/echoerr ""
TOOLPACKPATH/util/echoerr \
pol Polish_option_file Fortran_source_file
TOOLPACKPATH/util/echoerr ""
TOOLPACKPATH/util/echoerr \
'Polish_option_file is created by using script "polx".'
TOOLPACKPATH/util/echoerr \
'Note: "-" as Polish_option_file gives default options.'
TOOLPACKPATH/util/echoerr ""
TOOLPACKPATH/util/echoerr \
Transformed code is sent to standard output and may be redirected to a file.
TOOLPACKPATH/util/echoerr ""
   exit
endif
#  "-" as Polish_option_file gives default options.
if ( $1 != - ) then
#  Check that Polish_option_file exists.
   if ( -e $1 == 0 ) then
TOOLPACKPATH/util/echoerr \
"'$1' does not exist. '-' as the first argument gives default Polish options."
      exit
   endif
endif
#  Check that Fortran_source_file exists.
if ( -e $2 == 0 ) then
TOOLPACKPATH/util/echoerr \
"'$2' does not exist."
   exit
endif
#
#  Create PFS.  If PFS already exists, exit with an advisory message.
#
if ( -e _.TOOLPACK == 0 ) then
   mkdir _.TOOLPACK
else
TOOLPACKPATH/util/echoerr \
Toolpack-created directory '"_.TOOLPACK"' exists. \
Remove with script '"discard"'.
   exit
endif
#  Make a tab-free copy of the Fortran source and use it as source.
set src = lp.src$$
expand $2 > _.TOOLPACK/$src
#  Create the interprocess file IST.CMD and append parameters for ISTLP.
if ( $1 == - ) then
TOOLPACKPATH/util/mkipf \
$src \#1 -
else
TOOLPACKPATH/util/mkipf \
$src \#1 \#$1
endif
#
#  Invoke ISTLP.
#
TOOLPACKPATH/exec/istlp.u
#
#  If tool terminated with errors, advise user to obtain listing.
if ( `cat _.TOOLPACK/_.info` == -1 ) then
TOOLPACKPATH/util/echoerr ""
TOOLPACKPATH/util/echoerr \
'Errors detected.  Invoke script "getlst" to obtain a listing showing'
TOOLPACKPATH/util/echoerr \
statement and token numbers.
TOOLPACKPATH/util/echoerr ""
endif
#
/bin/rm -r _.TOOLPACK
#
