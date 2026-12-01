#!/usr/bin/env bash

YEAR="${1}"
DAY="${2}"
DAY_NO_ZEROS="$(echo $DAY | gsed 's/^0*//')"
INPUT="Template.elm"
OUTPUT="src/Year${YEAR}/Day${DAY}.elm"
PUZZLE_URL="https://adventofcode.com/${YEAR}/day/${DAY_NO_ZEROS}/input"
PUZZLE_FILE="input${YEAR}${DAY}.txt"

curl "${PUZZLE_URL}" -H "cookie: session=${AOC_COOKIE}" -o "${PUZZLE_FILE}" 2>/dev/null
mkdir -p "$(dirname ${OUTPUT})"
cp "${INPUT}" "${OUTPUT}"
gsed -i "s/YearXXX/Year${YEAR}/g" "${OUTPUT}"
gsed -i "s/DayXXX/Day${DAY}/g" "${OUTPUT}"
gsed -i -e "/InputXXX/r ${PUZZLE_FILE}" -e "/InputXXX/d" "${OUTPUT}"
rm "${PUZZLE_FILE}"

./watch.sh "${YEAR}" "${DAY}"
