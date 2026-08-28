## Resubmission

This version of 'accelEE' is being submitted to address an earlier failure on Fedora GCC. The failure was tied to a dependency (EE.Data, v0.1.1), which has since been fixed and re-released (v0.2.0). Thus, the main change in this resubmission of 'accelEE' is to explicitly require 'EE.Data' >=0.2.0.


## Test environments

* Local Windows 11 install, R 4.5.3
* win-builder (devel and release)
* Windows Server 2022 x64, R-devel (on R-hub)
* macOS Sequoia 15.7.9, R-devel (on R-hub)
* Ubuntu Linux 24.04.4 LTS, R-devel (on R-hub)
* Fedora Linux 42 (Container Image), R-devel (on R-hub)


## R CMD check results

0 errors | 0 warnings | 1 note


* checking CRAN incoming feasibility ... NOTE
  Maintainer: 'Paul R. Hibbing <paulhibbing@gmail.com>'
  
  New submission
  
  Package was archived on CRAN
  
  Possibly misspelled words in DESCRIPTION:
    Accelerometry (3:40)
    Ellingson (14:30)
    al (13:19, 14:43)
    et (13:16, 14:40)
  
  CRAN repository db overrides: X-CRAN-Comment: Archived on 2026-06-29 as issues were not corrected in time.


## Responses/notes:  

* This is a resubmission of the previously-archived package, as described above.
* The possibly-misspelled words are false positives.
