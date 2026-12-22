\name{bars_adaptive_grid}
\alias{bars_adaptive_grid}
\title{Fit a beta prior using prepared histories}
\description{Maximize a sequential Bernoulli log likelihood using a positive
adaptive grid and verify the solution with a separate optimizer.}
\usage{
bars_adaptive_grid(y, n1, n0, start = NULL, max_iter = 50L,
                   log_tol = 1e-6, ll_tol = 1e-6)
}
\arguments{
\item{y}{Binary outcome vector, with both values present and no missingness.}
\item{n1, n0}{Nonnegative integer vectors of affected and unaffected counts
strictly before each outcome. Use complete raw histories. The caller must
ensure counts are consistent for each person.}
\item{start}{Optional positive alpha and beta starting values. Default uses
the observed fraction and total concentration two.}
\item{max_iter}{Maximum number of grids to evaluate.}
\item{log_tol}{Stopping threshold for grid spacing in log coordinates.}
\item{ll_tol}{Absolute likelihood tolerance for consistency and boundary checks.}
}
\details{For each observation the probability is
\eqn{(a+n_1)/(a+b+n_1+n_0)}. Identical histories are grouped for speed.
A 41 by 41 log grid expands on an edge and otherwise refines. An intercept-free
offset model verifies the likelihood. An independent profile search solves
the score equation in the prior mean at fixed concentration, then maximizes
the resulting likelihood over log concentration. Fits require an improvement
above \code{ll_tol} over the constant-risk limit, log likelihood agreement to
within \code{ll_tol}, and agreement within 0.001 on each log parameter.
Failure to identify a finite solution or agreement failure raises an error.
Numerical agreement does not guarantee a global optimum.}
\value{List with alpha, beta, logLik, a one-row summary of checks and an
iteration trace. Parameters refer to the population prior.}
\examples{
h <- bars_adaptive_grid(c(0,0,0,0,0,0,0,1,1,0,1,1),
                        c(0,0,0,0,0,0,0,0,0,1,0,1),
                        c(0,1,0,1,0,1,0,1,0,0,0,0))
h$summary
}
