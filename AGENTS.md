# afids-only

Old code: maintain it so it still builds, don't modify the source.

## Build environment

The pixi build environment is set up from `env/` (see `env/README.md`), like geocal-repo's `env/`:

    make -C env create-env        # ../afids-only-build/build-pixi by default (Makefile.local to override)
    cd ../afids-only-build/build-pixi
    pixi run configure
    pixi run make -j 20 all && pixi run make install
    pixi run make -j 20 check     # 136 tests

`Test/asterlog.diff` fails ("SDattrinfo failed on coremetadata") if the afids-test-data git-lfs files
haven't been pulled (`git lfs pull` in afids-test-data).
