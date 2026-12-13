# renv will replace this file with its own line when renv::init() runs.
# The file.exists() test avoids an error at R startup while renv is not
# initialised yet: without it, opening the project before renv::init()
# fails on every launch.
#
# Only the guarded call is kept. An unguarded source() above it, which
# renv::init() leaves behind, loads activate.R twice and errors before the
# test can protect anything.
if (file.exists("renv/activate.R")) source("renv/activate.R")
