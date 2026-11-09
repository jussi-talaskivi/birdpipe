#' calibrate_classifier
#'
#' Calibrates AI-based detections to the probability scale
#' @param BirdPipe.data A BirdPipe data object
#' @param BirdPipe.folder The BirdPipe data folder
#' @param audio_folder The name of the audio folder within the  BirdPipe data folder
#' @param n The number of expert validations to perform
#' @param species The species for which calibration is to be performed
#' @param play.sound Whether the sound is played for user validations
#' @param calibrated.classifier Earlier output from this function, used to update calibration
#' @return NULL
#' @return A named list that contains calibrated classifier and the calibration data
#' @examples
#' BirdPipe.folder = "BirdPipe_demo_data";
#' BirdPipe.data = load_data(BirdPipe.folder = BirdPipe.folder);
#' calibrated.classifier = calibrate_classifier(BirdPipe.data = BirdPipe.data,
#' BirdPipe.folder = BirdPipe.folder,species = "Eurasian Bullfinch")
#' @export
calibrate_classifier = function(BirdPipe.data = NULL,
                                BirdPipe.folder,
                                audio_folder = NULL,
                                n = 30,
                                species = NULL,
                                play.sound = TRUE,
                                calibrated.classifier = NULL){
  if(is.null(audio_folder)) audio_folder = "audio"
  if(is.null(calibrated.classifier)){
    if(is.null(species)){
      stop("Species name not given, cannot perform calibration.")
    }
    da = BirdPipe.data$detections[BirdPipe.data$detections$species_name==species,]
    x = da$classification_score
    y = rep(NA,length(x))
  } else {
    species = calibrated.classifier$species
    x = calibrated.classifier$x
    y = calibrated.classifier$y
    xx = calibrated.classifier$xx
    yy = calibrated.classifier$yy
    da = calibrated.classifier$data
  }
  print(paste0("number of validated AI-based detections for ",species,": ",nrow(da)))

  mi = min(x)
  ma = max(x)

  cont = TRUE

  y0 = sum(y==0,na.rm = T)
  y1 = sum(y==1,na.rm = T)
  m = y0+y1
  fit.model = FALSE
  if(y0+y1>=10 & y0>1 & y1>1) fit.model = TRUE
  if(m>=n) cont = FALSE
  if(sum(is.na(y))==0) cont = FALSE
  while(cont){
    print(paste0("number of validated presences: ",y1))
    print(paste0("number of validated absences: ",y0))
    print(paste0("number of validations still to do: ",n-m))

    target = NA
    if(m<=19){
      target=runif(n=1, min = mi, max = ma)
      print(paste0("initial phase, target classification score = ",target))
    }
    if(fit.model & m>=20){
      if(runif(n=1)<=2/3){
        target = xx[which.min(abs(yy-runif(n=1)))]
        target = max(min(target,ma),mi)
      } else {
        target=runif(n=1, min = mi, max = ma)
      }
      print(paste0("refinement phase, target classification score = ",target))
    }
    if(is.na(target)){
      target = ma
      if(y0<y1) targe = mi
      print(paste0("initial phase, target classification score = ",target))
    }
    na = which(is.na(y))
    i = na[which.min(abs(target-x[na]))]
    print(paste0("actual classification score = ",da$classification_score[i]))
    if(play.sound){
      BirdPipe::play_sound(BirdPipe.folder = BirdPipe.folder,
                           audio_folder = audio_folder,
                           audio_filename = da$audio_filename[i],
                           offset = da$offset_s[i])
    }

    xnew = da$classification_score[i]
    ynew = 0
    print("Enter one of the following:")
    print("1: target species presence:")
    print("0: target species absence:")
    print("a: omit recording (target species presence unclear)")
    print("q: quit calibration")
    var="2"
    while(!(var %in% c("0","1","a","q"))){
      var = readline()
      if(var=="1") ynew=1
      if(var=="a") ynew=-1
      if(var=="q") cont = FALSE
      if(!(var %in% c("0","1","a","q"))) print("Invalid input, please enter 1, 0, a, or q")

    }
    x[i] = xnew
    y[i] = ynew
    y0 = sum(y==0,na.rm = T)
    y1 = sum(y==1,na.rm = T)
    m = y0+y1
    fit.model = FALSE
    if(y0+y1>=10 & y0>1 & y1>1) fit.model = TRUE
    if(m>0){
      plot(NULL,xlim=c(0,1),ylim=c(0,1),
           xlab = "Classification score",ylab = "Detection probability",
           main = species)
      points(x[which(y==0)],0.1*runif(n=y0),cex=1,col="blue",pch=16)
      points(x[which(y==1)],1-0.1*runif(n=y1),cex=1,col="red",pch=16)
      if(fit.model){
        yz = y
        yz[!(y%in% c(0,1))] = NA
        my.glm = glm(yz~x,family = "binomial")
        xx = (0:100)/100
        new_data = data.frame(x=xx)
        L = predict(my.glm,newdata = new_data,type = "link", se.fit = TRUE)
        crit_val = qnorm(0.975)  # ~1.96
        link_lwr = L$fit - (crit_val * L$se.fit)
        link_upr = L$fit + (crit_val * L$se.fit)
        inv_link = my.glm$family$linkinv
        new_data$fitted = inv_link(L$fit)
        new_data$lwr = inv_link(link_lwr)
        new_data$upr = inv_link(link_upr)
        lines(xx,new_data$fitted,col="black")
        lines(xx,new_data$lwr,col="gray")
        lines(xx,new_data$upr,col="gray")
        yy = new_data$fitted
      }
    }
    if(m>=n){
      cont = FALSE
      print("Target amount of audio annotated, stopping calibration.")
    }
    if(sum(is.na(y))==0){
      print("All audio annotated, stopping calibration.")
      cont = FALSE
    }
  }

  if(!fit.model){
    xx = (0:100)/100
    my.glm = NULL
    if(m>0){
      yy = rep(y1/(y0+y1),length(xx))
    } else {
      yy = rep(0.5,length(xx))
    }
  }

  calibrated.classifier = list()
  calibrated.classifier$x = x
  calibrated.classifier$y = y
  calibrated.classifier$model = my.glm
  calibrated.classifier$xx = xx
  calibrated.classifier$yy = yy
  calibrated.classifier$data = da
  calibrated.classifier$species = species

  return(calibrated.classifier)
}
