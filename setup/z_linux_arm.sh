#!/bin/sh
./unix_common.sh linux gtk2 aarch64 ~/cudatext_build
./unix_common.sh linux gtk3 aarch64 ~/cudatext_build
./unix_common.sh linux qt5 aarch64 ~/cudatext_build

./unix_common.sh linux gtk2 arm ~/cudatext_build
./unix_common.sh linux qt5 arm ~/cudatext_build