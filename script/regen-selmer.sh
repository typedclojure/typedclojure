#!/usr/bin/env bash

set -e

cd "$(dirname "$0")/../dev"
bb -m typed.dev.selmer
