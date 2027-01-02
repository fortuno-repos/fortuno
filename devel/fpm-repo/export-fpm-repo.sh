#!/bin/bash
# This file is part of Fortuno
# SPDX-FileCopyrightText: The Fortuno authors
# SPDX-License-Identifier: BSD-2-Clause-Patent

SCRIPT_DIR="$(readlink -f $(dirname ${BASH_SOURCE[0]}))"

configdir=$1
destdir=$2

if [[ $# != 2 ]]; then
  echo "Need two arguments." >&2
  exit 1
fi

rsync \
  -av \
  --exclude-from=${SCRIPT_DIR}/${configdir}/repo.ignore \
  --include-from=${SCRIPT_DIR}/${configdir}/repo.include \
  --exclude='*' \
  ${SCRIPT_DIR}/../../ ${destdir}
rsync -av ${SCRIPT_DIR}/common/addons/ ${destdir}
rsync -av ${SCRIPT_DIR}/${configdir}/addons/ ${destdir}

# The exported repositories do not have any features (the interface is always enabled), so that they
# can also be used with fpm versions not supporting features (fpm < 0.13)
# Note: BSD sed (macOS) needs a backup suffix for in-place editing
manifest="${destdir}/test/export/${configdir}/fpm.toml"
sed -i.bak 's/, features = \[[^]]*\]//' "${manifest}"
rm "${manifest}.bak"
