# SYNOPSIS
#
#   AFIDS_SEARCH_DIRS([system directories])
#
# DESCRIPTION
# Set the directories we search for libraries and programs.
#
# In a conda package build (conda-build and rattler-build both set
# CONDA_BUILD) the libraries we build against are in the host environment
# $PREFIX. CONDA_PREFIX is the build environment there (compilers and tools)
# for rattler-build, so it is the wrong place to look. We also don't want to
# pick up anything outside of the conda environment, e.g. /opt/afids_support
# or /usr, because that then leaks into the package. So for a conda package
# build we search only $prefix and $PREFIX.
#
# Otherwise we search $prefix, $CONDA_PREFIX, $THIRDPARTY and the
# given system directories.
#
# This sets afids_conda_prefix to the conda environment we build against
# ($PREFIX in a conda package build, $CONDA_PREFIX otherwise, possibly
# empty) and afids_search_dirs to the list of directories to search.

AC_DEFUN([AFIDS_SEARCH_DIRS],
[
  if test "x$CONDA_BUILD" != x && test "x$PREFIX" != x; then
     afids_conda_prefix="$PREFIX"
     afids_search_dirs="$prefix $PREFIX"
  else
     afids_conda_prefix="$CONDA_PREFIX"
     afids_search_dirs="$prefix $CONDA_PREFIX $THIRDPARTY $1"
  fi
])
