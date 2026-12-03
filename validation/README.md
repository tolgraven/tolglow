# Local checks

The launcher was exercised from outside a Tolglow checkout on Linux x86-64 with OpenJDK 21.0.13. It fetched the pinned public sources and used an existing Maven dependency cache.

`linux-batch-jfr.log` shows `batch natural control` finishing with status 0. The natural retarget replay passed 56 assertions. The deliberate blocked job produced one typed worker timeout. The probe reopened the JFR recording and reported overlaps, and the optional local JFR output was created. The launcher preserved a test JVM's status 17 when invoked from an unrelated working directory with a space in the package path.

`shared-load-deadline-master.log` and `shared-load-deadline-integrated.log` captured two first-pass checks while other jobs ran on the host. The baseline natural trial passed all 31 assertions. The integrated natural trial had a distinct unforced worker timeout at 55,750 ms on take B. Both injected trials held the previous DMX frame at 51,000 ms and also encountered other worker timeouts. Both commands exited 1. This demonstrates that two expected assertion failures alone cannot make the injected control pass.

`reference-controls.log` checks the stricter acceptance logic against the exact original deadline receipts in `reference/`. `injected-verdict.log` checks that nine changes to a valid receipt are rejected. `clock-window.log` verifies that the JFR time window retains the monotonic duration when the wall-clock sample is delayed. `cli.log` checks help, invalid inputs and existing-file protection.
