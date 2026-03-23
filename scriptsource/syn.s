#! /bin/csh
#  syn is a csh script to perform syntactic analysis of a Fortran program
#  using ISTLY.
#
#
#  Invocation:
#
#  syn Fortran_source_file
#
#  Check command line validity.
if ( $#argv == '0' ) then
TOOLPACKPATH/util/echoerr \
Invocation:
TOOLPACKPATH/util/echoerr ""
TOOLPACKPATH/util/echoerr \
syn Fortran_source_file
TOOLPACKPATH/util/echoerr ""
TOOLPACKPATH/util/echoerr \
Error/Warning messages sent to standard output and may be redirected to a file.
TOOLPACKPATH/util/echoerr ""
   exit
endif
#  Check that Fortran_source_file exists.
if ( -e $1 == 0 ) then
TOOLPACKPATH/util/echoerr \
"'$1' does not exist."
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
set src = ly.src$$
expand $1 > _.TOOLPACK/$src
#  Comment file name.
set cmt = _.lycmt
#  Parse tree file name.
set tree = _.lytree
#  Symbol table file name.
set symb = _.ypsymb
#  Comment index file name.
set indx = _.lyindx
#  Create the interprocess file IST.CMD and append parameters for ISTLY.
TOOLPACKPATH/util/mkipf \
$src $cmt $tree $symb $indx
#
#  Invoke ISTLY.
#
TOOLPACKPATH/exec/istly.u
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
