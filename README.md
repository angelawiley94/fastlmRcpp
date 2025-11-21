# fastlmRcpp

`fastlmRcpp` provides a fast implementation of linear regression using a C++ backend via Rcpp. The goal of this package is to replicate the functionality of `stats::lm()` while improving computational efficiency, especially for moderately large datasets.

This package was developed as part of **Biostat 625 Homework #4** (University of Michigan), which required:
- An R package with documentation, examples, and help pages  
- A vignette demonstrating usage  
- Comparison with the base `lm()` function  
- Rcpp integration for performance  
- Unit testing via `testthat`

---

## Installation

Install the package from GitHub using:

# install.packages("remotes")
remotes::install_github("angelawiley94/fastlmRcpp")

Features

✔ Fast Linear Regression

Implements ordinary least squares using a custom C++ solver.

✔ Formula Interface

Works just like lm():
fit <- fastlm(y ~ x1 + x2, data = mydata)
summary(fit)

✔ C++ Backend via Rcpp

The core computation is delegated to high-performance compiled C++.

✔ Unit Testing

Includes automated tests using testthat.

✔ Vignette Demonstration

Contains:
	•	Data simulation
	•	Comparison to lm()
	•	all.equal() correctness checks
	•	Benchmarking using bench::mark()

Open the vignette with:

vignette("fastlmRcpp-intro")

Example

library(fastlmRcpp)

set.seed(123)
n <- 200
x1 <- rnorm(n)
x2 <- rnorm(n)
y  <- 1 + 2*x1 - 3*x2 + rnorm(n, sd = 1)

dat <- data.frame(y, x1, x2)

fit_fast <- fastlm(y ~ x1 + x2, data = dat)
fit_lm   <- lm(y ~ x1 + x2, data = dat)

coef(fit_fast)
coef(fit_lm)

# correctness check
all.equal(
  unname(coef(fit_fast)),
  unname(coef(fit_lm)),
  tolerance = 1e-6
)

Benchmarking

The vignette includes performance benchmarking:

bench::mark(
  fastlm = fastlm(y ~ x1 + x2, data = dat),
  lm     = lm(y ~ x1 + x2, data = dat),
  check  = FALSE
)
This demonstrates the runtime improvement from the C++ backend.

License

This package is licensed under the GPL-3 license.

Author

Angela Wiley
University of Michigan
amwiley@umich.edu