# datamods

> Shiny modules to import and manipulate data into an application or
> addin.

### Overview

This package provides custom shiny modules to import data from various
sources, select, rename and convert variables in a dataset and validate
content with [validate](https://github.com/data-cleaning/validate)
package.  
The modules can be used in any standard shiny application or RStudio
add-in.

### Internationalization

Currently you can use {datamods} in the following language:
![](reference/figures/i18n/gb.svg) english (default),
![](reference/figures/i18n/fr.svg) french,
![](reference/figures/i18n/mk.svg) macedonian,
![](reference/figures/i18n/br.svg)![](reference/figures/i18n/pt.svg)
brazilian portuguese, ![](reference/figures/i18n/al.svg) albanian,
![](reference/figures/i18n/cn.svg) chinese,
![](reference/figures/i18n/es.svg) spanish,
![](reference/figures/i18n/de.svg) german,
![](reference/figures/i18n/tr.svg) turkish,
![](reference/figures/i18n/kr.svg) korean,
![](reference/figures/i18n/pl.svg) polish,
![](reference/figures/i18n/ja.svg) japanese.

If you want another language to be supported, you can submit a Pull
Request to add a CSV file like the one used for french (file is located
in `inst/i18n` folder in the package, you can see it [here on
GitHub](https://github.com/dreamRs/datamods/blob/master/inst/i18n/fr.csv)).

See the [online
vignette](https://dreamrs.github.io/datamods/articles/i18n.html) for
more on this topic.

### Installation

Install from [CRAN](https://CRAN.R-project.org/package=datamods) with:

``` r

install.packages("datamods")
```

You can install the development version of datamods from
[GitHub](https://github.com/dreamRs/datamods) with:

``` r

remotes::install_github("dreamRs/datamods")
```

### Import

Import data from:

- **environment**: such as Global environment or from a package
- **file**: text files, Excel, SAS or SPSS format… anything that package
  [rio](https://github.com/gesistsa/rio#supported-file-formats) can
  handle
- **copy/paste**: paste data from an other source like Excel or text
  file
- **Google Sheet**: use the URL to import the Googlesheet
- **URL**: use a URL to import from a flat table

Each module is available in the form
[`import_file_ui()`](https://dreamrs.github.io/datamods/reference/import-file.md)
/
[`import_file_server()`](https://dreamrs.github.io/datamods/reference/import-file.md)
and can be use independently.

Or all modules can be launched together in a modal window via
[`import_modal()`](https://dreamrs.github.io/datamods/reference/import-modal.md)
/
[`import_server()`](https://dreamrs.github.io/datamods/reference/import-modal.md):

![](reference/figures/datamods-modal.png)

This module also allow to view imported data and to update variables.

### Update

Module
[`update_variables_ui()`](https://dreamrs.github.io/datamods/reference/update-variables.md)
/
[`update_variables_server()`](https://dreamrs.github.io/datamods/reference/update-variables.md)
allow to:

- **select** variables of interest in a dataset
- **rename** variables to be used in application after that
- **convert** variables to change their class, from character to numeric
  for example

![](reference/figures/datamods-update.png)

### Validate

Define some validation rules with package
[validate](https://github.com/data-cleaning/validate) and check whether
data lives up to those expectations.

![](reference/figures/datamods-validation.png)

### Filter

Interactively filter a `data.frame`, this module also generates the code
to reproduce the filters.

![](reference/figures/datamods-filter.png)

### Sample

This module extracts a sample from a `data.frame`, based either on a
fixed number of rows or on a percentage of total rows.

![](reference/figures/datamods-sample.png)

### Edit

This module makes a `data.frame` editable, allowing the user to add,
modify or delete rows.

![](reference/figures/datamods-edit-data.png)

### Create column

This module allow to enter an expression to create a new column in a
`data.frame`.

![](reference/figures/create_column.png)

### Cut numeric variable

This module contain an interface to cut a numeric into several
intervals.

![](reference/figures/cut_variable.png)

### Update factor

This module contain an interface to reorder the levels of a factor
variable.

![](reference/figures/update_factor.png)
