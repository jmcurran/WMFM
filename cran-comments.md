DRAFT: complete from the checks of the final WMFM_1.2.0.tar.gz before submitting. Remove this line.

## Submission

This is an update from WMFM 1.1.4 to 1.2.0. The changes are listed in NEWS.md.

## Test environments

Checks of the submitted tarball, WMFM_1.2.0.tar.gz (to be completed):

* Local Windows 11, R 4.6.x (release): ...
* Local Windows 11, R 4.5.3 (oldrel): ...
* win-builder, R-devel and R-release: ...
* mac-builder, macOS arm64, R-release: ...
* GitHub Actions, Ubuntu (R CMD check), and tests on Windows and macOS: ...

Development builds before the version number was set to 1.2.0 (1.1.6.58 and 1.1.6.63) also gave Status: OK on local Windows (R 4.6.1 and 4.5.3), win-builder (R-devel and R 4.6.2) and mac-builder (R 4.6.1, arm64).

## R CMD check results

...

## Reverse dependencies

There are no reverse dependencies on CRAN.

## Notes

* The package's tests do not call any language-model service. The app and the command-line functions that generate explanations need a provider that the user configures; examples and tests use offline fixtures and do not need one.
* Tests that drive the whole Shiny server are skipped on CRAN with skip_on_cran() to keep the check time down. They run on every commit on GitHub Actions.
