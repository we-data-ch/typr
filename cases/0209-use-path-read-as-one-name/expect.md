# use-path-read-as-one-name

## What should happen

`use Geo::circle_ratio;` and `use Geo::{sides as corners};` import the members. The program
prints `3.25` and `4`.

## What happened

`variable_recognizer` accepts `pkg::name` as a single name, and the `use` directive read its
path with it. `use Geo::circle_ratio` no longer had a `::` to split on, so nothing was imported.

## Fix

`use` reads each path segment with `path_segment`, which stops at `::`.
