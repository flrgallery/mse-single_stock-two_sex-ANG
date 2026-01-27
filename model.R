# model.R - Running mse with 
# single_stock-two_sex/model.R

# Copyright Iago MOSQUEIRA (WMR), 2021
# Author: Iago MOSQUEIRA (WMR) <iago.mosqueira@wur.nl>
#
# Distributed under the terms of the EUPL-1.2


library(mse)
library(msemodules)

source("utilities.R")

# LOAD data (om ,oem)

load('data/om.Rdata')

# SET intermediate year, start of runs
iy <- 2021

# SET parallel

plan(multicore, workers=4)

handlers(global=TRUE)

# --- RUN perfect.sa + hockeystick.hcr

control <- mpCtrl(list(
  # perfect.sa
  est = mseCtrl(method=perfect.sa),
  # hockey-stick (catch ~ ssb)
  hcr = mseCtrl(method=hockeystick.hcr,
    args=list(lim=4000, trigger=24000, target=12000, min=1000,
      metric="ssb", output="catch"))
))

# PLOT HCR
plot_hockeystick.hcr(control$hcr) +
  xlab("SSB (t)") + ylab("TAC (t)")

# RUN mp
hckstk <- mp(om, oem=oem, ctrl=control, args=list(iy = iy))

# PLOT BUG: FIX need for list()
plot(om, list(HS=hckstk), metrics=mets)

# INSPECT
inspect(tracking(hckstk))

# RUN with frq=3
hckstk3 <- mp(om, oem=oem, ctrl=control, args=list(iy = iy, frq = 3))

# PLOT mps runs
plot(om, list(HS=hckstk, HS3=hckstk3), metrics=mets)

# INSPECT
inspect(tracking(hckstk3))


# --- RUN sca.sa + hockeystick.hcr

library(FLa4a)

# SET UP sca submodels
fmod <- ~s(year, k=15) + s(age, k=18)
qmod <- list(~s(age, k=18), ~s(age, k=18))
srmod <- ~s(year, k=15)

control <- mpCtrl(list(
  # sca.sa
  est = mseCtrl(method=sca.sa, args=list(fmodel=fmod, qmodel=qmod,
    srmodel=srmod)),
  # hockey-stick (catch ~ ssb)
  hcr = mseCtrl(method=hockeystick.hcr,
    args=list(lim=3000, trigger=12000, target=24000, min=1000,
      metric="ssb", output="catch"))
))

# RUN mp
scamp <- mp(om, oem=oem, ctrl=control, args=list(iy=iy))

# PLOT mp
plot(om, list(SCA=scamp), metrics=mets)

# --- RUNS

runs <- list(HSTK=hckstk, HSTK3=hckstk3, SCA=scamp)

# PLOT mp runs
plot(om, runs)

save(om, runs, file="model/flomruns.Rdata", compress="xz")
