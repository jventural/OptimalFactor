## Submission summary

Bug-fix update of OptimalFactor from 1.8.0 to 1.8.1:

* efa_boosting() and efa_optimizer() stopped with an error under the maximum
  likelihood estimators, because the items were always declared as ordinal.
* efa_optimizer() stopped when 'thresholds' or 'model_config' was incomplete.

No function was added or removed.

## Test environments

* Local: Windows 11 Pro (x86_64), R 4.6.2
  (R CMD check --as-cran, including \donttest examples)

## R CMD check results

0 errors | 0 warnings | 0 notes

## Notes for the reviewer

* No example, test or vignette calls an external service. The examples that need an
  API key are wrapped in \dontrun{}.
* No function sets a seed unless the user supplies one, changes options(), par()
  or the working directory, or writes files unless a path is given.

## Downstream dependencies

There are currently no downstream dependencies.
