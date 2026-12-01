#!/bin/bash
set -eo pipefail

function compute() {
  file="$1"
  shift
  options=("$@")

  cat "$file" \
    | sort | uniq -c \
    | sort "${options[@]}" | head -3 \
    | awk '{print $2}' \
    | cat - <(printf "*\n*\np\n") \
    | dc
}

function problem1() {
  file="$1"
  compute "$file" "-r"
}

function problem2() {
  file="$1"
  compute "$file"
}

problem1 "1.test.txt"
problem1 "1.txt"
problem2 "1.test.txt"
problem2 "1.txt"
