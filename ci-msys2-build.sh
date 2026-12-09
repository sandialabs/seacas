#!/bin/bash
set -e
pwd

echo $HOME
mkdir build
cd build

: "${MINGW_PREFIX:?MINGW_PREFIX must be set by the MSYS2 environment}"
X11=NO NETCDF_PATH="$MINGW_PREFIX" HDF5_PATH="$MINGW_PREFIX" CGNS_PATH="$MINGW_PREFIX" MPI=NO bash ../cmake-config
make -k -j4
make install
#ctest -j 4 --output-on-failure
