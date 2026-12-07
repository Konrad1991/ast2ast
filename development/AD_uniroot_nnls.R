# Aim: tsf (~/Documents/Thermosimfit/) models
# use nuts to estimate the uncertainty for the
# algebraic systems. This is an alternative to
# estimate the uncertainty instead of using the
# bootstrapped approaches of pso single run,
# pso batch run, and vapro.
# My idea is that one identifies start values of
# the parameters using either pso and vapro.
# Afterwards, the multiple measurements are taken
# into account as random effect in the nuts run.
# Thereby, the uncertainty of the parameters is
# estimated by nuts.
#
