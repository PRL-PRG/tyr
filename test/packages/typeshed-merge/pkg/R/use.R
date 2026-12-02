# a: the same signature in both directories.
use_a <- function(x) a(x)
# b: the hand-written signature, not intersected with the cache's.
use_b <- function(x) b(x)
# c: only in the cache.
use_c <- function(x) c(x)
# d: the hand-written signature; the cache's has two lines.
use_d <- function(x) d(x)
# e: the same up to the names of the variables.
use_e <- function(x) e(x)
# f: the cache's is more general.
use_f <- function(x) foo::f(x)
