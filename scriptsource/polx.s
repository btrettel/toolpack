#! /bin/csh
#  polx is a csh script to edit a file of Polish options using ISTPO.
#
#
#  Invocation:
#
#  polx Polish_option_file
#
#  Check command line validity.
if ( $#argv < 1 ) then
TOOLPACKPATH/util/echoerr \
Invocation:
TOOLPACKPATH/util/echoerr ""
TOOLPACKPATH/util/echoerr \
polx Polish_option_file
TOOLPACKPATH/util/echoerr ""
TOOLPACKPATH/util/echoerr \
Polish_option_file is a file of formatting options used by tools
TOOLPACKPATH/util/echoerr \
that reconstruct Fortran text from a token/comment stream.  If
TOOLPACKPATH/util/echoerr \
the file exists, it will be read into the editor.  If it does not
TOOLPACKPATH/util/echoerr \
exist, it will be created with default options and read into the editor.
TOOLPACKPATH/util/echoerr ""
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
#  Option file name.
set opts = $1
#  Create the interprocess file IST.CMD and append parameters for ISTPO.
TOOLPACKPATH/util/mkipf \
\#$opts
#
#  Invoke ISTPO.
#
TOOLPACKPATH/util/echoerr \
Entering Polish Options Editor
TOOLPACKPATH/exec/istpo.u
#
/bin/rm -r _.TOOLPACK
#
