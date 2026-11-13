# Information on the installed 3D-CMCC-FEM executable

`model_info` tells which executable is used by
[`run_3DCMCCFEM`](https://vangielia.github.io/R3DFEM/reference/run_3DCMCCFEM.md):
its path, checksum, the build it corresponds to and the compilation date
written in the binary. The executables of the versions 5.6 and 5.7 both
report the internal version string "v.5.606" (also in the name of the
output folders and in the outputs): the checksum and the compilation
date tell them apart. The executable of the version 5.6 does not write
the output of the management (annual_man) and does not read the
parameter CONV_VOL_FACTOR: if these are missing, check the executable
used.

## Usage

``` r
model_info(path = model_path())
```

## Arguments

- path:

  Character: path of the executable. Default to the one used by the
  package
  ([`model_path`](https://vangielia.github.io/R3DFEM/reference/install_model.md)).

## Value

Invisibly, a list with `path`, `md5`, `size` (bytes), `build` (the known
build matching the checksum, or "unknown"), `version_string` and
`compiled` (as written in the binary) and `conv_vol_factor` (TRUE if the
executable reads the parameter CONV_VOL_FACTOR, required from the
version 5.7). The information is also printed.

## See also

[`install_model`](https://vangielia.github.io/R3DFEM/reference/install_model.md)

## Examples

``` r
if (FALSE) { # \dontrun{
model_info()
} # }
```
