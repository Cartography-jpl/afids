# configure finds things outside the conda build environment (2026-11-28)

Found while building the afids conda package in
`/ldata/smyth/afids-conda-package` (recipe `afids/`, built from the `1.27`
tag). Notes there: `claude_notes/linux-build.md`. The recipe works around
this for now, so nothing is urgent. It is a note for the next release.

## Background: the conda build environment

conda-build and rattler-build both set `CONDA_BUILD=1`. The libraries being
built against are in the host env, `$PREFIX`. `CONDA_PREFIX` is set too, but
by rattler-build to the *build* env (compilers and tools), not `$PREFIX`.
So `$CONDA_PREFIX` is right in an activated environment, but in a package
build it isn't where the libraries are.

The build machines also have `/opt/afids_support`, MacPorts (`/opt/local`)
and system libraries in `/usr`, which configure can pick up.

## 1. tirpc: the system headers in 1.27 (fixed on master)

The conda compilers' linux sysroot (glibc 2.28) has no `rpc/rpc.h`, so
configure goes on to the tirpc check. At the `1.27` tag it sets
`RPC_CPPFLAGS="-I/usr/include/tirpc"`, and `-I` is searched before conda's
`-isystem $PREFIX/include`. So all of `vdev` (318 compile lines) was built
against the system `/usr/include/tirpc` headers, not the conda libtirpc in
the host env.

The commits on master after 1.27 (4b286b1ac, c76576ee3, 5bfa43a6c) put
`-I$CONDA_PREFIX/include/tirpc -I$PREFIX/include/tirpc` ahead of
`-I/usr/include/tirpc`. That fixes the package build, because `$PREFIX` is
searched before `/usr`.

What is left, if it is worth doing:
- `/usr/include/tirpc` stays on the list. If libtirpc is ever left out of the
  recipe's host requirements, the build quietly uses the system headers
  instead of failing. When `CONDA_BUILD` is set, leave it out.
- Outside a conda build `$PREFIX` is usually empty, giving `-I/include/tirpc`
  (harmless).

Recipe workaround now (in `afids/recipe.yaml`, linux only): `make all` and
`make install` get `RPC_CPPFLAGS=-I$PREFIX/include/tirpc` on the make
command line. When the recipe moves to a tag after these commits, remove the
workaround, rebuild, and check that no compile line has
`-I/usr/include/tirpc`.

## 2. Hard-coded search paths (same as geocal's m4 files)

These don't affect the current package (nothing was found there), but they
can pick up something from outside the conda env whenever a library is
missing from it:

- `afids_common.m4` always adds `/opt/afids_support/lib/pkgconfig` to
  `PKG_CONFIG_PATH`, and adds `$CONDA_PREFIX/lib/pkgconfig` (the build env in
  a package build) rather than `$PREFIX/lib/pkgconfig`.
- `AC_SEARCH_LIB` (`ac_search_lib.m4`), `ac_tcl.m4`, `ac_jpeg.m4`,
  `ac_vicar.m4` and `ac_vicar_gdalplugin.m4` search `/opt/afids_support`,
  `/opt/afids`, `/usr`, `/usr/local`, `/opt`, `/opt/local` and `/sw`.
  `AC_SEARCH_LIB` also accepts only `.so`/`.dylib`, so it skips a library
  conda has only as `.a` (hdfeos5 on conda-forge) and moves on to the system
  directories.

Suggested fix: when `CONDA_BUILD` is set, use `$PREFIX` and leave out the
system directories. geocal-repo has the same m4 files. See
`geocal-repo/claude_notes/conda_build_configure_leaks.md`, so it may be worth
fixing both the same way.

## Checking a fix

In `/ldata/smyth/afids-conda-package`, build afids with `--keep-build` and
run `claude_notes/leak-scan.sh` (see `claude_notes/linux-build.md` there),
and grep the build output for `-I/usr` and `-L/usr`.

## Fixed on master (2026-11-28)

New macro `AFIDS_SEARCH_DIRS([system dirs])` (`config/m4/afids_search_dirs.m4`).
When `CONDA_BUILD` and `PREFIX` are set it sets `afids_search_dirs` to
`$prefix $PREFIX` and `afids_conda_prefix` to `$PREFIX`. Otherwise it gives the
old list (`$prefix $CONDA_PREFIX $THIRDPARTY` plus the system directories)
and sets `afids_conda_prefix` to `$CONDA_PREFIX`.

- `AC_SEARCH_LIB`, `ac_tcl`, `ac_itcl`, `ac_jpeg`, `ac_vicar`,
  `ac_vicar_gdalplugin`, `ac_afids`, `ac_afids_data`, `ac_afids_python` and
  `ac_afids_xvd` search `$afids_search_dirs`.
- `AC_SEARCH_LIB` also accepts a static `lib<name>.a`.
- The conda special case in `ac_hdfeos.m4`/`ac_hdfeos5.m4` uses
  `$afids_conda_prefix`.
- `afids_common.m4`: in a conda build, `PKG_CONFIG_PATH` gets only
  `${prefix}/lib/pkgconfig:$PREFIX/lib/pkgconfig`. No `/opt/afids_support`,
  `$THIRDPARTY` or `$CONDA_PREFIX`.
- tirpc (`configure.ac`): `-I$afids_conda_prefix/include/tirpc`, plus
  `-I/usr/include/tirpc` only outside a conda build.
- Program searches (python, swig, doxygen in `$CONDA_PREFIX/bin`) are left
  as they are, since the tools are in the build env.

Checked by a configure with `CONDA_BUILD=1`, `PREFIX` set to the pixi env and
`CONDA_PREFIX` set to an empty directory. Everything was found in `$PREFIX`,
`RPC_CPPFLAGS` had no `/usr`, and nothing mentioned `/opt/afids_support`.
The recipe workaround (`RPC_CPPFLAGS=` on the make line) can be removed once
the recipe builds a tag that has this. Then do the leak scan above.
geocal-repo is taking the same files (session geocal-repo-8a).
