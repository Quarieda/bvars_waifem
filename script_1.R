library(bvars)
library(bvars)
data("USMonPol")
sample.xts11<- as.xts(bvar3, descr='my new xts object')

prior_bvar_s<- set_prior_uninformative(mydata = sample.xts,nolags = 6, intercept = TRUE)
my_bvar_s<-bvar(sample.xts, priorObj=prior_bvar_s, stabletest = FALSE, nreps = 15000,
     burnin = 5000, nthin = 1)
prior_bvar<- set_prior_uninformative(mydata = USMonPol,nolags = 6, intercept = TRUE)
my_bvar<-bvar(USMonPol, priorObj=prior_bvar, stabletest = FALSE, nreps = 15000,
                burnin = 5000, nthin = 1)
prior_bvar10<- set_prior_uninformative(mydata = sample_matrix,nolags = 6, intercept = TRUE)
my_bvar10<-bvar(sample_matrix, priorObj=prior_bvar10, stabletest = FALSE, nreps = 15000,
              burnin = 5000, nthin = 1)
prior_bvar11<- set_prior_uninformative(mydata = sample.xts11,nolags = 6, intercept = TRUE)
my_bvar11<-bvar(sample.xts11, priorObj=prior_bvar11, stabletest = FALSE, nreps = 15000,
                burnin = 5000, nthin = 1)
##...........................................................
                  ##mydata 	
##the time series used for estimating the VAR model

                 ##priorObj 	
##a S3-object containing information about the prior
              ##stabletest 	
##logical, flag to test whether a draw is stable or not
                 ##nreps 	
##number of draws for the mcmc sampler
                ##burnin 	
##number of burnin-draws
               ##nthin 	
##thinning parameter
##.........................................................
forecastHorizon<-24
id_obj <- set_identification_cholesky()
cfconds<-conditional forecast conditions
cforecast(my, forecastHorizon, id_obj, cfconds, interval = c(0.05,
                                                              0.95))
##...............................................................
my_forecast_bvar<-forecast(my, forecastHorizon = 16, interval = c(0.95, 0.05))
##...............................................................
id <- set_identification_cholesky()
id2<-set_identification_sign(restrictions)
bvirf <- bvars::irf(my,id,nhor=24)
plot(bvirf)
##...................................................
plot_density(my, lag = 1, hpd = NULL)
##...................................................
plot(my_forecast)
##......................................
hd(my)
##........................................
my_msvar<-msvar(USMonPol, priorObj=my_minn, stabletest = FALSE, noregimes = 2,
      nreps = 15000, burnin = 10000, nthin = 1)
##..............................................
msvar_irf<-irf(my_msvar, id_obj=id, nhor = 12, ncores = 1, irfquantiles = c(0.05, 0.95))
plot(msvar_irf)
##.................................
my_tvar<-tvar(USMonPol, priorObj=prior, thMax = 2, thVar = 1, nreps = 1100,
     burnin = 100, nthin = 1, stabletest = TRUE)
##................................................
tvar_irf1<-irf(my_tvar, id_obj=id, nhor = 12, ncores = 1, irfquantiles = c(0.05, 0.95))
tvar_irf<-irf(my_tvar, id_obj=id, nhor = 12, ncores = 1, irfquantiles = c(0.05, 0.95), bootrep = 50)
plot(tvar_irf)
