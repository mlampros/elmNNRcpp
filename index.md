## elmNNRcpp ( Extreme Learning Machine )

  

The *elmNNRcpp* package is a reimplementation of *elmNN* using
*RcppArmadillo* after the [*elmNN* package was
archived](https://CRAN.R-project.org/package=elmNN). Based on the
documentation of the *elmNN* it consists of, *“Training and predict
functions for SLFN ( Single Hidden-layer Feedforward Neural Networks )
using the ELM algorithm. The ELM algorithm differs from the traditional
gradient-based algorithms for very short training times ( it doesn’t
need any iterative tuning, this makes learning time very fast ) and
there is no need to set any other parameters like learning rate,
momentum, epochs, etc.”*. More details can be found in the package
Documentation, Vignette and
[blog-post](http://mlampros.github.io/2018/07/05/the_extreme_learning_machine_package/).  
  

To install the package from CRAN use,

``` r


install.packages("elmNNRcpp")
```

  

or download the latest version from Github using the *pak* package,

  

``` r


pak::pak('mlampros/elmNNRcpp')
```

  

Use the following link to report bugs/issues,  
  

<https://github.com/mlampros/elmNNRcpp/issues>

  

### **Citation:**

If you use the code of this repository in your paper or research please
cite both **elmNNRcpp** and the **original articles / software**
`https://CRAN.R-project.org/package=elmNNRcpp`:

  

``` r
@Manual{,
  title = {{elmNNRcpp}: The Extreme Learning Machine Algorithm},
  author = {Lampros Mouselimis},
  year = {2026},
  note = {R package version 1.0.6},
  url = {https://CRAN.R-project.org/package=elmNNRcpp},
}
```

  
