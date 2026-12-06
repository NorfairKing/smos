## Changed

* Improved auto-completion for all commands
* An event edited with "this event only" is no longer imported twice.
* Deleting a single occurrence of a recurring event now removes that
  occurrence, instead of leaving the original one in place.
* Tentative events are now imported as free rather than busy.
* `smos` now accepts a list of sorters for `work.sorter`, like `smos-query`
  already did, so a configuration that works for one works for both.
