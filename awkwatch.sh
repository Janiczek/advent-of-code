#!/usr/bin/env bash

YEAR="${1}"
DAY="${2}"

./awkrun.sh "${1}" "${2}";
chokidar '**/*.awk' | while read WHATEVER; do
  ./awkrun.sh "${1}" "${2}";
done;
