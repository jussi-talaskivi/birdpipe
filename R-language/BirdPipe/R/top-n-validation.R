#' top_n_classifications
#'
#' Finds the n vocalization with highest classification probabilities for each species and sampling event
#' @param BirdPipe.data A BirdPipe data object
#' @param n Number of highest classifications to extract
#' @param threshold Classification threshold to be used to filter the data
#' @param manual.validation.file Name of excel file where manual validation results will be written (without the .xlsx extension)
#' @return A list of length n. The i:th item is a named list where the locations of i:th highest classifications are given for each species
#' @examples
#' BirdPipe.data = load_data(BirdPipe.folder = "BirdPipe_demo_data");
#' top_n_classifications(BirdPipe.data = BirdPipe.data);
#' @importFrom writexl write_xlsx
#' @export
top_n_classifications = function(BirdPipe.data,
                                 n = 1,
                                 threshold = 0.5,
                                 manual.validation.file = NULL){
  detections = droplevels(BirdPipe.data$detections[BirdPipe.data$detections$classification_score>=threshold,])
  spp = levels(detections$species_name)
  ns = length(spp)
  highest.classifications.all = list()
  for(top.i in 1:n){
    highest.classifications = list()
    for(sp in spp){
      sel = which(detections$species_name==sp)
      da = detections[sel,c("audio_filename","classification_score","offset_s")]
      for(top.j in seq_len(top.i-1)){
        da = da[!da$audio_filename %in% highest.classifications.all[[top.j]][[sp]]$audio_filename,]
      }
      sel = match(da$audio_filename,rownames(BirdPipe.data$recordings))
      da = cbind(da,as.character(BirdPipe.data$recordings[sel,"sampling_event"]))
      colnames(da)[4] = "sampling_event"
      sampling_events = sort(unique(da$sampling_event))
      ny = length(sampling_events)
      res.id = rep(NA,ny)
      res.pr = rep(NA,ny)
      res.os = rep(NA,ny)
      for(i in 1:ny){
        seg = sampling_events[i]
        sel = which(da$sampling_event==seg)
        if(length(sel)>0){
          sel = sel[which.max(da$classification_score[sel])]
          res.id[i] = da[sel,"audio_filename"]
          res.pr[i] = da[sel,"classification_score"]
          res.os[i] = da[sel,"offset_s"]
        }
      }
      res = data.frame(sampling_event = sampling_events, audio_filename = res.id, classification_score = res.pr, offset_s = res.os)
      if(nrow(res)>0){
        highest.classifications[[sp]] = res
      }
    }

    if(!is.null(manual.validation.file) & length(highest.classifications)>0){
      tmp = highest.classifications
      for(j in 1:length(tmp)){
        tmp[[j]]$manual_validation = "NA"
      }
      filename = paste0(manual.validation.file,"-",top.i,".xlsx")
      writexl::write_xlsx(x = tmp,
                       path = filename,
                       format_headers = F)
    }
    highest.classifications.all[[top.i]] = highest.classifications
  }
  return(highest.classifications.all)
}
