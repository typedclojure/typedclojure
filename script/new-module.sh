#!/usr/bin/env bash

set -e

cd dev
bb -m typed.dev.new-module "$@"
cd ..
./script/regen-selmer.sh
./script/gen-dev-project
