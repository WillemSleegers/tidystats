## Submission

This patch release prepares tidystats for lavaan 2.0, at the request of the
lavaan maintainer.

* Fitted lavaan objects are now only accessed via lavaan's public functions
  instead of their internal slots.
* Fixed several bugs in the support for lavaan models and added tests for them.
* Fixed the support for nlme models, which returned errors, and added tests for
  them.
* Removed `methods` from Imports, as it is no longer used.

## R CMD check results

0 errors | 0 warnings | 0 notes
