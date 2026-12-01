# Installation and Stan backends

The `hmetad` package is a wrapper for the
[brms](https://paulbuerkner.com/brms/) package, which by default uses
the [rstan](https://mc-stan.org/rstan/) interface to the probabilistic
programming language [Stan](https://mc-stan.org). Until recently, this
meant that users were required to set up a working C++ compiler.
Although this process is usually straightforward (see [the Stan
installation guide](https://mc-stan.org/install/)), one can encounter
various problems that are specific to one’s operating system and other
settings. For instance, Windows users must install an appropriate
version of [Rtools](https://cran.r-project.org/bin/windows/Rtools/), and
sometimes different versions can conflict (see [this GitHub
issue](https://github.com/stan-dev/rstan/issues/1197) for an example).

However, Stan has many interfaces with different benefits. For example,
users that prefer to work in programming languages other than R can use
the function `stancode(model)` on any model fitted with the `hmetad`
package to output Stan code which can be used directly in Python, Julia,
or MATLAB via the appropriate interface. As another example, the
[cmdstanr](https://mc-stan.org/cmdstanr/) interface also works in R
(with the optional argument `fit_metad(..., backend = "cmdstanr")`) and
tends to provide more efficient code than `rstan`.

Most recently, the [stanli](https://github.com/seantalts/stanli)
interface has been released, which uses pre-compiled C++ libraries. By
interpreting Stan code directly, the `stanli` backend removes the
requirement for a C++ installation and eliminates the time spent
compiling models. Moreover, the resulting models tend to fit
significantly faster than with other backends. Although the `stanli`
backend to `brms` is not yet on CRAN, it is available through the
development version of `brms`.

To use the `stanli` backend, first install the development version of
`brms`:

``` r

pak::pak("paul-buerkner/brms")
```

Next, install the `stanli` package:

``` r

install.packages("stanli", repos = c("https://seantalts.r-universe.dev"))
stanli::stanli_install()
```

Finally, simply add the argument `backend = "stanli"` to any calls to
`fit_metad`:

``` r

m <- fit_metad(bf(...), data = d, ..., backend = "stanli")
```
