## Release info

This is a minor release adding a few new functions and features to existing functions.
All changes are documented in the `News.md` file.

## Test environments

* local Windows installation, R 4.6.2
* win-builder (devel, oldrelease, release) 

## R CMD check results

There were no ERRORs or WARNINGs. 

There was 2 NOTEs:
```
❯ checking HTML version of manual ... NOTE
  Skipping checking math rendering: package 'V8' unavailable
```
This note seems to appear from time to time only when V8 package is not available.
```
❯ checking for detritus in the temp directory ... NOTE
  Found the following files/directories:
    'lastMiKTeXException'
```
This seems to be related to the test environment and can be ignored.

## Reverse dependencies

There are currently no reverse dependencies for this package
