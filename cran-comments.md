## Release summary

This is a minor release that includes compatibility with S7 1.0.0 and a few new features.

## R CMD check results

0 errors | 0 warnings | 1 note

* cmdstanr and stanli are a suggested packages not on CRAN. Their availability is indicated in the Additional_repositories field in the DESCRIPTION. The cmdstanr and stanli packages is completely optional, and are an alternative to rstan (also imported) for estimating models. The default behavior is to use rstan, but cmdstanr and stanli functionality is provided for users who may prefer that interface to the 'Stan' language.
