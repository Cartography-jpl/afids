This is a small amount of support for creating a pixi environment for building afids.
We have this separate, because this is needed *before* we can do the normal configure/make
for the rest of the system (e.g., we don't have the compilers installed yet).

This is old code that we are only maintaining so it can still be built, so the environment
is locked (`linux/pixi.lock`, `osx/pixi.lock`) to a set of packages known to work.

The pixi environment has a simple "configure" task that can be used after the environment
is created. This is just a convenience, you can also just directly run configure.

There is a small Makefile to handle creating this environment. You can create a
Makefile.local file to override any of the Makefile content (e.g., `ENV_DIR`,
`CONDA_PACKAGE_DIR`, `AFIDS_TEST_DATA`).

You should already have [pixi installed](https://pixi.sh/latest/#installation), the makefile
assumes this is available.

To create the environment and build:

    make -C env create-env        # Environment in ../../afids-only-build/build-pixi by default
    cd ../afids-only-build/build-pixi
    pixi run configure
    pixi shell
    make -j 20 all && make install

The lock files use "fake-afids-conda-channel" in place of the local path of the afids conda
channel (afids-conda-package/afids-conda-channel), the Makefile substitutes `CONDA_PACKAGE_DIR`.
`make update-lock` copies the lock back from an existing environment.

The linux lock reproduces the environment of the original afids-only-build/build-pixi (gcc 15.1,
boost 1.84, gdal 3.11.4). The afids channel packages in that original lock have since been rebuilt,
so the lock was updated (2026-11-28) to the current builds of just those packages (`pixi update
afids-carto itcl tix vicar vicar-gdalplugin vicar-rtl afids-data tkheader`). That also moved the
gcc runtime libraries (libgcc, libstdcxx, libgfortran) to 16.2 and xorg-libx11 to 1.8.14; the
compilers and everything else are unchanged.

The osx files came from the earlier pixi-env/osx, and haven't been checked against the current
afids channel. Note that on the Mac there are lots of failed unit tests, with sigsegv.
