# psychdsish: Keep Data, R Code, and Outputs Organized and Reproducible

Creates a standardised project skeleton for research projects in R that
is loosely inspired by the 'psych-DS' data standard
(<https://psych-ds.github.io/>) for psychological data, and checks
whether an existing project follows the same conventions. The layout is
not fully 'psych-DS' compliant – most notably the
'dataset_description.json' metadata file is optional rather than
required, and can be generated from the codebook files – hence
'psych-DS-ish'. Single- and multi-study projects are supported.
Alongside the directory structure it generates 'Quarto' templates for
processing and analysis code (including a codebook for the processed
data), a README, a licence, a citation file, a '.gitignore' with
sensible defaults, and a 'Quarto' project file that renders the code in
order. A validator function reports whether a project follows the
conventions, including whether raw data have changed since they were
first committed to 'Git' and whether rendered reports are up to date,
and, where it does not, how to fix it. 'RStudio' users can create
projects from the New Project wizard and validate them from the Addins
menu. See Hussey (2026)
[doi:10.5281/zenodo.21441984](https://doi.org/10.5281/zenodo.21441984)
for the archived software record.

## See also

Useful links:

- <https://github.com/ianhussey/psychdsish>

- Report bugs at <https://github.com/ianhussey/psychdsish/issues>

## Author

**Maintainer**: Ian Hussey <ian.hussey@unibe.ch>
([ORCID](https://orcid.org/0000-0001-8906-7559)) \[copyright holder\]
