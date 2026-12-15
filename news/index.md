# Changelog

## datamods 1.5.4

- Rename CSS class `show` to `show-block` (used internally).
- [`select_group_server()`](https://dreamrs.github.io/datamods/reference/select-group.md):
  added argument `selected_r =` to set selected values.
- [`filter_data_server()`](https://dreamrs.github.io/datamods/reference/filter-data.md):
  fixed NA handling with dates, blank values filtered out by default,
  `defaults` matched on variable names, data no longer empty before
  filters are initialized, `code` / `expr` no longer depend on
  `filtered()`.
- [`edit_data_server()`](https://dreamrs.github.io/datamods/reference/edit-data.md):
  fixed adding a row when `update` / `delete` are reactive or data is
  empty, no warning with `only_callback = TRUE` when callback succeeded,
  CSV export without row names and with UTF-8 BOM.
- Import modules: no longer crash when imported data has 0 row, `reset`
  also clears returned data, `name()` set for Google Sheets.
- [`import_file_server()`](https://dreamrs.github.io/datamods/reference/import-file.md):
  keep selected sheet when retrying import, case-insensitive file
  extensions.
- [`import_url_server()`](https://dreamrs.github.io/datamods/reference/import-url.md):
  only remote URLs are imported (no local files), R serialized formats
  refused by default, link is debounced.
- [`import_globalenv_server()`](https://dreamrs.github.io/datamods/reference/import-globalenv.md):
  package datasets take precedence over objects with the same name in
  global environment.
- [`create_column_server()`](https://dreamrs.github.io/datamods/reference/create-column.md):
  expressions are evaluated in an environment containing only allowed
  functions, removed dependency to {esquisse}.
- [`cut_variable_server()`](https://dreamrs.github.io/datamods/reference/cut-variable.md)
  /
  [`update_factor_server()`](https://dreamrs.github.io/datamods/reference/update-factor.md):
  keep previous changes, fixed duplicated breaks, sort levels
  alphabetically.
- [`update_variables_server()`](https://dreamrs.github.io/datamods/reference/update-variables.md):
  generated code matches conversion applied (factor to numeric, decimal
  separator, date format).
- [`select_group_server()`](https://dreamrs.github.io/datamods/reference/select-group.md):
  observers are destroyed when variables change.
- Validation in import modal uses the Bootstrap version of the current
  theme.
- [`get_data_packages()`](https://dreamrs.github.io/datamods/reference/get_data_packages.md):
  result is cached for the R session (new argument `use_cache`),
  dimensions of package datasets are also cached in
  [`import_globalenv_server()`](https://dreamrs.github.io/datamods/reference/import-globalenv.md).
- Columns summary in datagrid: faster computation of most common value,
  quotes are escaped in labels.
- Translations: remaining hard-coded labels are translated, missing
  labels added to all languages, fixed Japanese translation file that
  couldn’t be read.
- [`sample_server()`](https://dreamrs.github.io/datamods/reference/module-sample.md):
  fixed error when number of rows selected is greater than number of
  rows in data.

## datamods 1.5.3

CRAN release: 2024-10-02

- `update_variables_server`: change of data update management after
  clicking on the validate button, fixed a problem when input data are
  the same as output data.

## datamods 1.5.2

CRAN release: 2024-09-05

- `import_file_ui`: back to old parameters layout inside a dropdown
  button and new argument to switch to inline layout.
- `edit_data_server`: allow to use reactive function for
  reactable_options.
- cut variable module (`cut_variable_ui`/`cut_variable_server`): allow
  to select fixed breaks.

## datamods 1.5.1

CRAN release: 2024-05-16

- New module
  [`update_factor_ui()`](https://dreamrs.github.io/datamods/reference/update-factor.md)
  /
  [`update_factor_server()`](https://dreamrs.github.io/datamods/reference/update-factor.md)
  to reorder levels of a factor.
- i18n: Updated translations files with new labels, which are
  automatically translated, if you see incorrect translations, please
  open an issue or PR : <https://github.com/dreamRs/datamods>

## datamods 1.5.0

CRAN release: 2024-04-04

- New module
  [`create_column_ui()`](https://dreamrs.github.io/datamods/reference/create-column.md)
  /
  [`create_column_server()`](https://dreamrs.github.io/datamods/reference/create-column.md)
  to add new column based on an expression to a `data.frame`.
- New module
  [`cut_variable_ui()`](https://dreamrs.github.io/datamods/reference/cut-variable.md)
  /
  [`cut_variable_server()`](https://dreamrs.github.io/datamods/reference/cut-variable.md)
  to cut a numeric factor into several interval.

## datamods 1.4.5

CRAN release: 2024-02-28

- [`edit_data_server()`](https://dreamrs.github.io/datamods/reference/edit-data.md)
  : fixed default variable labels when `var_labels = NULL`.

## datamods 1.4.4

CRAN release: 2024-02-08

- [`edit_data_server()`](https://dreamrs.github.io/datamods/reference/edit-data.md)
  : added argument `add_default_values = list(...)` to specify default
  value for input widget when adding a new entry in the table.

## datamods 1.4.3

CRAN release: 2024-01-10

- [`edit_data_server()`](https://dreamrs.github.io/datamods/reference/edit-data.md)
  : added the ability to specify callbacks functions to be executed
  before performing an action on the table (add, update or delete).
- [`edit_data_server()`](https://dreamrs.github.io/datamods/reference/edit-data.md)
  : pass reactable option + selection to the table
  [\#82](https://github.com/dreamRs/datamods/pull/82)
- `edit-data` module : use factor levels and sort theme in edit input
  form for factors (sorting also applies for characters), thanks to
  [@Felixmil](https://github.com/Felixmil).
- `import-file` module : allow to specify string used to identify `NA`,
  thanks to [@DrFabach](https://github.com/DrFabach).
- [`filter_data_server()`](https://dreamrs.github.io/datamods/reference/filter-data.md)
  : argument `drop_ids` can now be set via option
  `datamods.filter.drop_ids` and can be a list like
  `list(p = 0.9, n = 50)` to specify threshold values to remove IDs
  columns.

## datamods 1.4.2

CRAN release: 2023-09-26

- i18n: japanese translations added, thanks to
  [@nissinbo](https://github.com/nissinbo).
- [`select_group_server()`](https://dreamrs.github.io/datamods/reference/select-group.md)
  : output value now have an `inputs` attribute with a named list of
  selected inputs values.

## datamods 1.4.1

CRAN release: 2023-06-19

- i18n: polish translations added, thanks to
  [@jakub-jedrusiak](https://github.com/jakub-jedrusiak).

#### Bug fixes

- Fixed displaying variable class in View tab (fix
  [\#64](https://github.com/dreamRs/datamods/issues/64)).
- [`select_group_server()`](https://dreamrs.github.io/datamods/reference/select-group.md)
  : fix update inputs when `multiple = FALSE`.
- [`filter_data_server()`](https://dreamrs.github.io/datamods/reference/filter-data.md)
  : sorting choices in select menus (select, picker and virtual) (fix
  [\#66](https://github.com/dreamRs/datamods/issues/64))).
- [`filter_data_server()`](https://dreamrs.github.io/datamods/reference/filter-data.md)
  : don’t use `<`/`>` for empty field to not confuse to an HTML tag (fix
  [\#65](https://github.com/dreamRs/datamods/issues/65))).

## datamods 1.4.0

CRAN release: 2022-11-24

- New module :
  [`edit_data_ui()`](https://dreamrs.github.io/datamods/reference/edit-data.md)
  /
  [`edit_data_server()`](https://dreamrs.github.io/datamods/reference/edit-data.md)
  to interactively edit a `data.frame`, thanks to
  [@ggsamra](https://github.com/ggsamra).
- New module :
  [`sample_ui()`](https://dreamrs.github.io/datamods/reference/module-sample.md)
  /
  [`sample_server()`](https://dreamrs.github.io/datamods/reference/module-sample.md)
  to take a sample from a table, thanks to
  [@ggsamra](https://github.com/ggsamra).

## datamods 1.3.4

CRAN release: 2022-09-01

- i18n: korean translations added, thanks to
  [@ChangwooLim](https://github.com/ChangwooLim) (migrated from esquisse
  package).
- [`import_ui()`](https://dreamrs.github.io/datamods/reference/import-modal.md)
  /
  [`import_modal()`](https://dreamrs.github.io/datamods/reference/import-modal.md):
  added `file_extensions` argument passed to
  [`import_file_ui()`](https://dreamrs.github.io/datamods/reference/import-file.md)
  (fix [\#51](https://github.com/dreamRs/datamods/issues/51)).

## datamods 1.3.3

CRAN release: 2022-07-13

- i18n: turkish translations added, thanks to
  [@sbalci](https://github.com/sbalci).
- `filter_data` module now support getting and setting filter values,
  thanks to [@bellma-lilly](https://github.com/bellma-lilly).

## datamods 1.3.2

CRAN release: 2022-05-06

- Fix bad link in NEWS.

## datamods 1.3.1

- Fixed a bug in `update_variables` module.

## datamods 1.3.0

CRAN release: 2022-04-25

- New module to read flat data from URLs `import_url_*()`.
- Error messages displayed to the user are more informative on the
  actual error.
- [`filter_data_server()`](https://dreamrs.github.io/datamods/reference/filter-data.md):
  new argument `value_na` to set default value for NA’s filters widgets.
- [`import_copypaste_ui()`](https://dreamrs.github.io/datamods/reference/import-copypaste.md):
  new argument `name_field` to show or not name field.
- [`import_copypaste_server()`](https://dreamrs.github.io/datamods/reference/import-copypaste.md):
  new argument `fread_args` to pass arguments to
  [`data.table::fread`](https://rdrr.io/pkg/data.table/man/fread.html).
- i18n: chinese translations added, thanks to
  [@xmusphlkg](https://github.com/xmusphlkg).
- i18n: spanish translations added, thanks to
  [@dnldelarosa](https://github.com/dnldelarosa).
- i18n: german translations added, thanks to
  [@SteEcker](https://github.com/SteEcker) and joerghenkebuero.

## datamods 1.2.0

CRAN release: 2021-11-23

- Switch to [{phosphoricons}](https://github.com/dreamRs/phosphoricons)
  for icons.
- [`import_file_ui()`](https://dreamrs.github.io/datamods/reference/import-file.md)
  has a new argument `file_extensions` to select the files that the user
  can import.
- [`import_file_server()`](https://dreamrs.github.io/datamods/reference/import-file.md)
  has a new argument `read_fns` to define custom function(s) to read
  data.

#### Translations

- i18n: 🇲🇰 macedonian translations added, thanks to
  [@novica](https://github.com/novica).
- i18n: 🇦🇱 albanian translations added, thanks to
  [@novica](https://github.com/novica).
- i18n: 🇵🇹 🇧🇷 brazilian portuguese translations added, thanks to
  [@gabrielteotonio](https://github.com/gabrielteotonio).

## datamods 1.1.5

CRAN release: 2021-07-02

- `import_*_server()` added reset argument to clear the data.
- [`import_copypaste_server()`](https://dreamrs.github.io/datamods/reference/import-copypaste.md)
  also return a `reactive` function “name” like the others.
- New function
  [`i18n()`](https://dreamrs.github.io/datamods/reference/i18n.md) to
  add internationalization in shiny apps.

## datamods 1.1.4

CRAN release: 2021-04-20

- `filter_data_server`: convert data to `data.frame` (fix
  [esquisse](https://github.com/dreamRs/esquisse/issues/149)
  [\#149](https://github.com/dreamRs/datamods/issues/149)).
- `filter_data_server`: fixed bug with timezone if POSIXct.
- Import data from package: use `pkg::data` notation for data’s name.

## datamods 1.1.3

CRAN release: 2021-04-13

- Preserve class `sf` in output.

## datamods 1.1.2

CRAN release: 2021-03-27

- Fixed a bug when retrieving data from package with parenthesis in
  name.
- Fixed test on R-oldrel

## datamods 1.1.0

CRAN release: 2021-02-23

- Added internationalization to translate labels used in modules, see
  corresponding vignette.

## datamods 1.0.1

CRAN release: 2021-02-16

- First release on CRAN: Shiny modules import, to update, validate and
  filter data in interactive applications
- Added a `NEWS.md` file to track changes to the package.
