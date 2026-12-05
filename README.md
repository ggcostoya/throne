# `throne`: Using aerial thermography to map terrestrial thermal environments in unprecedented detail <img src="man/figures/throne_hex_logo.png" width="200" align="right" alt="throne hex logo" />

Accurately quantifying and mapping thermal environments is crucial to predict 
how environmental change will impact organisms. However, describing thermal
environments is challenging due to the mismatch between the resolution of available data 
and the scale at which organisms experience thermal variation. Here, we present
the `throne` package, which provides tools to combine spatially discrete but temporally
complete measurements from temperature loggers with spatially complete but temporally 
discrete thermal maps obtained via thermal infrared (TIR) drone photogrammetry to produce spatio-temporally
complete thermal landscapes. 

## Getting started

Install the released version of `throne` from CRAN with:

```R
install.packages("throne")
```

or the development version from GitHub with:

```R
# install.packages("remotes")
remotes::install_github("ggcostoya/throne")
```

For an overview of how `throne` works, please visit [this page](https://ggcostoya.github.io/throne/articles/overview.html).

## How to cite the package

This package accompanies a [study in *Methods in Ecology & Evolution*](https://doi.org/10.1111/2041-210X.70096):

  Alujević, K., Garcia-Costoya, G., Ratia, N., Schmitz, E., Godkin, R. S., Gopal, A. C., 
  Bujan, J., & Logan, M. L. (2025). Using aerial thermography to map terrestrial thermal 
  environments in unprecedented detail. Methods in Ecology and Evolution, 
  16, 1688–1702. https://doi.org/10.1111/2041-210X.70096

If you use `throne` in your work, please also cite the package. Run
`citation("throne")` in `R` for both references, including the version of
`throne` you used.

## Contact 

For questions, suggestions, or bug reports, please open an issue on GitHub or contact

  - [Guillermo Garcia Costoya](mailto:ggarciacosto@gmail.com)
