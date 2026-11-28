# Install conda environment
# --------------------------------------
# Things the user can change. Note you can change this by creating a Makefile.local
# to set these variables, or just set it on the make line.

# Should we install the latest conda packages, or the "pixi.lock" set known to
# work. This is old code that we are just maintaining so it can still be
# built, so normally we want the locked set.
# ---------------------------------------------------------------------------
PIXI_LOCKED=yes
# pixi reads its own PIXI_LOCKED environment variable (true/false), and make
# exports a variable given on its command line, so "make PIXI_LOCKED=no"
# would make pixi fail. Keep ours out of pixi's environment.
unexport PIXI_LOCKED

mkfile_dir := $(dir $(abspath $(lastword $(MAKEFILE_LIST))))

# Location of environment we create
# ---------------------------------------------------------------------------
ENV_DIR=$(abspath $(mkfile_dir)../../afids-only-build/build-pixi)

# Location of afids conda packages (you can check this out from
# git@github.jpl.nasa.gov:Cartography/afids-conda-package.git
# ---------------------------------------------------------------------------
CONDA_PACKAGE_DIR=$(abspath $(mkfile_dir)../../afids-conda-package/afids-conda-channel)

# Location of the afids test data
# ---------------------------------------------------------------------------
AFIDS_TEST_DATA=$(abspath $(mkfile_dir)../../afids-test-data)

# Include a Makefile.local to override things, if found
# ---------------------------------------------------------------------------

-include Makefile.local

# ---------------------------------------------------------------------------
# Past this point are the rules, shouldn't need to modify these
# ---------------------------------------------------------------------------

OS := $(shell uname -s)

ifeq ($(OS),Darwin)
  PIXI_LOCK_DIR:=$(mkfile_dir)/osx
  EXTRA_CONFIG=--with-spice=\$$CONDA_PREFIX
else
  PIXI_LOCK_DIR:=$(mkfile_dir)/linux
  EXTRA_CONFIG=
endif

$(ENV_DIR)/pixi.toml: $(PIXI_LOCK_DIR)/pixi.toml
	sed s"|fake-afids-conda-channel|$(CONDA_PACKAGE_DIR)|"g $< > $@

$(ENV_DIR)/pixi.lock: $(PIXI_LOCK_DIR)/pixi.lock
	sed s"|fake-afids-conda-channel|$(CONDA_PACKAGE_DIR)|"g $< > $@

ifeq '$(PIXI_LOCKED)' 'yes'
PIXI_FILE_INSTALL= $(ENV_DIR)/pixi.toml $(ENV_DIR)/pixi.lock

PIXI_FILE_DEPEND=$(PIXI_LOCK_DIR)/pixi.toml $(PIXI_LOCK_DIR)/pixi.lock

PIXI_INSTALL_COMMAND= pixi install --frozen --manifest-path $(ENV_DIR)
else
# Unlocked: use pixi.toml (which pins only what we need to), but solve
# for the latest packages rather than using pixi.lock.

PIXI_FILE_INSTALL= $(ENV_DIR)/pixi.toml

PIXI_FILE_DEPEND=$(PIXI_LOCK_DIR)/pixi.toml

PIXI_INSTALL_COMMAND= pixi install --manifest-path $(ENV_DIR)

endif

# Add the "configure" pixi task. This depends on the local machine (source
# path, test data), so it isn't kept in the committed pixi.toml.
PIXI_TASK_COMMAND= (pixi task rm configure --manifest-path $(ENV_DIR) || true) && \
  pixi task add configure "$(abspath $(mkfile_dir)/../configure) --prefix=\$$CONDA_PREFIX \"CPPFLAGS=-I \$$CONDA_PREFIX/include/tirpc \$$CPPFLAGS\" --with-afids-test-data=$(AFIDS_TEST_DATA) $(EXTRA_CONFIG)" --manifest-path $(ENV_DIR)

$(ENV_DIR): $(PIXI_FILE_DEPEND)
	-rm -rf $(ENV_DIR)
	pixi init -c conda-forge -c $(CONDA_PACKAGE_DIR) $(ENV_DIR)
	rm $(ENV_DIR)/pixi.toml
	$(MAKE) $(PIXI_FILE_INSTALL)
	pixi config set --local run-post-link-scripts insecure --manifest-path $(ENV_DIR)
	$(PIXI_INSTALL_COMMAND)
	$(PIXI_TASK_COMMAND)

.PHONY: recreate-env update-env create-env update-lock

# Recreate the environment, deleting if already there
# ------------------------------------------------------------
recreate-env:
	-rm -rf $(ENV_DIR)
	$(MAKE) create-env

# Update the environment in place
# ------------------------------------------------------------
update-env:
	-rm -f $(ENV_DIR)/pixi.toml $(ENV_DIR)/pixi.lock
	$(MAKE) $(PIXI_FILE_INSTALL)
	$(PIXI_INSTALL_COMMAND)
	$(PIXI_TASK_COMMAND)

# Build the conda envirornment, if needed or out of date.
# ------------------------------------------------------------
create-env: $(ENV_DIR)

# Update lock files, from existing environment
# --------------------------------------------
update-lock:
	sed -e "s|$(CONDA_PACKAGE_DIR)|fake-afids-conda-channel|"g -e '/^configure = /d' $(ENV_DIR)/pixi.toml > $(PIXI_LOCK_DIR)/pixi.toml
	sed "s|$(CONDA_PACKAGE_DIR)|fake-afids-conda-channel|"g $(ENV_DIR)/pixi.lock > $(PIXI_LOCK_DIR)/pixi.lock
