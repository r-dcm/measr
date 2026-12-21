## Release summary

This is a patch release that adds compatibility with cmdstanr 1.0.0 and fixes a compilation error when installing from source with RcppEigen 0.5.0.1-1 and AVX instructions enabled.

## R CMD check results

0 errors | 0 warnings | 1 note

* cmdstanr and stanli are suggested packages that are not on CRAN. Their availability is indicated in the Additional_repositories field in the DESCRIPTION. The cmdstanr and stanli packages are completely optional, and are alternatives to rstan (also imported) for estimating models. The default behavior is to use rstan, but cmdstanr and stanli functionality is provided for users who may prefer those interfaces to the 'Stan' language.
