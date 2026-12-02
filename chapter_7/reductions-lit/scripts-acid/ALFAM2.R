# Make ALFAM2 predictions

# Set inputs for cattle slurry
# Untreated pH is 7.3
# Duration is 7 d
# Application method is broadcast
dat <- data.table(ct = 168, man.dm = 6, man.ph = 40:73 / 10, 
                  app.mthd = 'Broadcast',
                  air.temp = 13, wind.sqrt = 1.38, rain.rate = 0.,
                  TAN.app = 1)
dat[, dph := 7.3 - man.ph]

pred <- alfam2(dat, group = 'dph', conf.int = 'all')
pred3 <- alfam2(dat, group = 'dph')

setDT(pred)
setDT(pred3)

# Get reductions for each parameter set
pred[, red := 100 * (1 - er / max(er)), by = .(par.id)]
pred3[, red := 100 * (1 - er / max(er))]

# And then confident intervals
predci <- pred[, .(red.lwr = quantile(red, 0.025), red.upr = quantile(red, 0.975)), by = .(dph)]
