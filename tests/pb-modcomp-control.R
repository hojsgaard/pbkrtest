library(pbkrtest)

full <- lm(dist ~ speed + I(speed^2), data = cars)
reduced <- update(full, . ~ . - I(speed^2))

set.seed(8712)
default <- pbkrtest:::pb_modcomp(full, reduced)
set.seed(8712)
explicit <- pbkrtest:::pb_modcomp(full, reduced, control = list(nsim = 1000))
stopifnot(identical(default, explicit))

set.seed(8712)
serial <- pbkrtest:::pb_modcomp(full, reduced, control = list(cl = 1))
stopifnot(identical(default, serial))
