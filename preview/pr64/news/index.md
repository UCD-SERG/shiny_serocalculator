# Changelog

## shiny.serocalculator (development version)

- Fix a crash when running an estimate: the app now calls
  [`serocalculator::est_seroincidence()`](https://rdrr.io/pkg/serocalculator/man/est_seroincidence.html)
  and `est_seroincidence_by()`.

- Link directly to the cited articles and package website instead of
  `bit.ly` short links.

- Load curve data with
  [`serocalculator::load_sr_params()`](https://rdrr.io/pkg/serocalculator/man/load_sr_params.html)
  and `as_sr_params()` instead of the deprecated names.

- Initial CRAN submission.

### User-facing changes

- Add confirmation to Clear Environment button \#47

- Consistent naming for import and download options \#46

- Curve data to have file upload and OSF link options \#45

- On import noise data, replace “do you want to manually enter data?” to
  a drop down with options Upload, OSF, Manually Enter \#42

- Implement input validation \#41

- Add “step \#” to tab headers in shiny app \#40

- Add “next” and “back” buttons to switch tabs \#39

- remove antigen types on Inspect Data UI when pop_data is selected \#58

- Change ‘Curve Data’ to ‘Seroresponse Data’ \#53

- use renamed estimate.incidence with new names \#59

### Internal changes

- Re-configured codecov (#52)

- Copied Github Actions workflows over from
  [serocalculator](https://ucd-serg.github.io/serocalculator/) (#44)

- Add Build ignore for app.R
