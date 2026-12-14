# "The Savings of Corporate Giants"

### See more on our [website](https://nicklithan.github.io/savings-of-corporate-giants/)!

This repository contains the compressed replication code of Darmouni and Mota (2024). This is the structure of the repository:


    savings-of-corporate-giants
    ├── extensions
    │   ├── output                  # directory with tex files of result tables
    │   ├── balanced.Rmd            # extension 1: balanced panel vs complete dataset
    │   ├── event_study.Rmd         # extension 2: event study (dynamic DiD)
    │   └── placebo_test.Rmd        # extension 3: placebo test
    ├── replication
    │   ├── README.md
    │   ├── optional_diagnostics.R  # diagnostics of dataset reproduction
    │   ├── run_replication.R       # the main replication script
    │   └── ...
    ├── website                     # the website files
    └── README.md

Software: R >= 4.4
Packages Info: see session_info.txt

Master Script: `replication/run_replication.R`. More info: `replication/README.md`

****

Source:

> Olivier Darmouni, Lira Mota, The Savings of Corporate Giants, The Review of Financial Studies, Volume 37, Issue 10, October 2024, Pages 3024–3049, https://doi.org/10.1093/rfs/hhae030