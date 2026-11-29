# SYNOPSIS
#
#   AC_SEARCH_LIB([BASE], [pkgcfg name], [header_path], [header], 
#                 [lib_path], [lib], [link])
#
# DESCRIPTION
# This searchs for a library. We do this by first looking looking for a
# pkgcfg file, and then by searching for a given header and library.
# If found, we set BASE_CFLAGS, BASE_LIBS, and BASE_PREFIX (useful to pass
# down to other thirdparty library builds.
#
# A static library is accepted too (conda-forge's hdfeos5 only has a
# static library). The directories searched come from AFIDS_SEARCH_DIRS.

AC_DEFUN([AC_SEARCH_LIB],
[
  PKG_CHECK_MODULES([$1], [$2], [succeeded=yes], [succeeded=no])
  if test "$succeeded" = "yes"; then
     if test -z "$[$1][_PREFIX]"; then
        # The first module's prefix ($2 can list several modules).
        [$1][_PREFIX]=`$PKG_CONFIG --variable=prefix "$2" 2>/dev/null | cut -d' ' -f1`
     fi
     # pkg-config files shouldn't have an rpath (it would be copied into
     # everything linked downstream), so add one ourselves for each -L
     # directory that isn't a system one. Not in a conda package build,
     # where the conda compilers add -Wl,-rpath,$PREFIX/lib already.
     if test "x$CONDA_BUILD" = x; then
        for ac_flag_tmp in $[$1][_LIBS]; do
           case "$ac_flag_tmp" in
              -L/usr/lib|-L/usr/lib64|-L/lib|-L/lib64) ;;
              -L*)
                 ac_dir_tmp=`echo "$ac_flag_tmp" | sed 's/^-L//'`
                 case " $[$1][_LIBS] " in
                    *" -Wl,-rpath,$ac_dir_tmp "*) ;;
                    *) [$1][_LIBS]="$[$1][_LIBS] -Wl,-rpath,$ac_dir_tmp" ;;
                 esac
                 ;;
           esac
        done
     fi
  fi
  if test "$succeeded" = "no"; then
     AFIDS_SEARCH_DIRS([/opt/afids_support /opt/afids /usr /usr/local /opt /opt/local /opt/local/lib/hdfeos5 /sw])
     for ac_path_tmp in $afids_search_dirs ; do
       if test -e "$ac_path_tmp/include/$3$4" && test -r "$ac_path_tmp/include/$3$4"; then
          [$1][_PREFIX]=$ac_path_tmp
          [$1][_CFLAGS]="-I$ac_path_tmp/include/$3"
          if test -e "$ac_path_tmp/lib/$5$6.so"; then
             [$1][_LIBS]="-Wl,-rpath,$ac_path_tmp/lib/$5 -L$ac_path_tmp/lib/$5 $7"
             succeeded=yes
             break;
          elif test -e "$ac_path_tmp/lib/$5$6.dylib"; then
             [$1][_LIBS]="-Wl,-rpath,$ac_path_tmp/lib/$5 -L$ac_path_tmp/lib/$5 $7"
             succeeded=yes
             break;
          elif test -e "$ac_path_tmp/lib/$5$6.a"; then
             [$1][_LIBS]="-L$ac_path_tmp/lib/$5 $7"
             succeeded=yes
             break;
          elif test -e "$ac_path_tmp/lib64/$5$6.so"; then
             [$1][_LIBS]="-Wl,-rpath,$ac_path_tmp/lib64/$5 -L$ac_path_tmp/lib64/$5 $7"
             succeeded=yes
             break;
          elif test -e "$ac_path_tmp/lib64/$5$6.dylib"; then
             [$1][_LIBS]="-Wl,-rpath,$ac_path_tmp/lib64/$5 -L$ac_path_tmp/lib64/$5 $7"
             succeeded=yes
             break;
          elif test -e "$ac_path_tmp/lib64/$5$6.a"; then
             [$1][_LIBS]="-L$ac_path_tmp/lib64/$5 $7"
             succeeded=yes
             break;
          fi
       fi
     done
  fi
])

