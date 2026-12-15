#!/usr/bin/env bash

function run() {
    clear
    elm-format --yes -- **/*.elm
    elm-test
}

run;
chokidar '**/*.elm' | while read -r _WHATEVER; do
    run;
done;
