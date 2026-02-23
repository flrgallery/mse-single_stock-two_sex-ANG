# model.R - Running mse with 
# mse-single_stock-two_sex-ICES_ANF.27.3a46/model.R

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
run11 <- mp(om, oem=oem, ctrl=control, args=list(iy = iy))

# PLOT BUG: FIX need for list()
plot(om, HS=run11, metrics=mets)

# INSPECT
inspect(tracking(run11))

# RUN with frq=3
run13 <- mp(om, oem=oem, ctrl=control, args=list(iy = iy, frq = 3))

# PLOT mps runs
plot(om, HS=run11, HS3=run13, metrics=mets)

# INSPECT
inspect(tracking(run13))


# --- RUN ICES advice rule (shprtcut.sa + hockeystick.hcr + tac.is)

sdevs <- shortcut_devs(om, SSBcv=0.2, Fcv=0.2, Fphi=0)

# SETUP standard ICES advice rule
arule <- mpCtrl(

  # (est)imation method: shortcut.sa + SSB deviances
  est = mseCtrl(method=shortcut.sa,
    args=list(SSBdevs=sdevs$SSB)),

  # hcr: hockeystick (fbar ~ ssb | lim, trigger, target, min)
  hcr = mseCtrl(method=hockeystick.hcr,
    args=list(lim=0, trigger=refpts(om)$SBMSY, target=refpts(om)$FMSY, min=0,
    metric="ssb", output="fbar")),

  # (i)mplementation (sys)tem: tac.is (C ~ F)
  isys = mseCtrl(method=tac.is, args=list(recyrs=-2, Fdevs=sdevs$F))
)

# PLOT HCR
plot_hockeystick.hcr(control$hcr) +
  xlab("SSB (t)") + ylab("F")

# RUN mp
run21 <- mp(om, oem=oem, ctrl=arule, args=list(iy = iy))

# PLOT
plot(om, ICES=run21, metrics=mets)

# INSPECT
inspect(tracking(run21))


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
run31 <- mp(om, oem=oem, ctrl=control, args=list(iy=iy))

# PLOT mp
plot(om, SCA=run31, metrics=mets)

# --- RUNS

runs <- list(HSTK=run11, ICES=run21, SCA=run31)

# PLOT mp runs
plot(om, runs)

save(om, runs, file="model/runs.rda", compress="xz")
