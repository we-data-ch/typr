# typr_runner

![](img/rtypr.png)

## Info

RStudio addins for [TypR](https://github.com/we-data-ch/typr).

This package does not contain the TypR compiler: it uses the one installed on your system.

## Tutorial

There is a short presentation [video](https://youtu.be/GMo20g__nOc) about this package.

## Installation

1. [Install TypR](https://github.com/we-data-ch/typr#install).
2. Download `typr.runner_<version>.tar.gz` from the
   [latest release](https://github.com/we-data-ch/typr/releases/latest), then install it from RStudio
   (it needs the `rstudioapi` package):

```r
install.packages("path/to/typr.runner_<version>.tar.gz", repos = NULL, type = "source")
```

3. Check that TypR is found:

```r
typr.runner::typr_path()
typr.runner::typr_version()
```

The TypR commands are now in your Addins menu.

### TypR is not found

The executable is searched in the R option `typr.path`, then in the `PATH`, then in the usual
installation folders. RStudio does not always see the same `PATH` as your terminal. If TypR is
installed somewhere else, add its location to your `.Rprofile`:

```r
options(typr.path = "/path/to/typr")
```

Upgrading TypR (`typr upgrade`) does not require reinstalling this package.

# Usage

TypR projects manage their R packages with [uvr](https://github.com/nbafrank/uvr). Its companion
R package `uvr-r` (not on CRAN) is optional: it only adds RStudio conveniences.

You can create a new project in a specific place with:

```r
typr.runner::new("/path/of/your/project/folder/project_name")
```

You just have to open your project like any normal RStudio project.

To run a single file, open a saved `.ty` file and click on the `Run TypR file` addin.

# Project's actions

These actions apply to the project of the file open in the editor or, failing that, of the working
directory. Save your files first: TypR reads them from the disk.

## Running

You can click on the `Run TypR project` addin or use

```r
typr.runner::run()
```

## Building

You can click on the `Build TypR project` addin or use

```r
typr.runner::build()
```

## Checking

You can click on the `Check TypR project` addin or use

```r
typr.runner::check()
```

## Testing

You can click on the `Test TypR project` addin or use

```r
typr.runner::test()
```
