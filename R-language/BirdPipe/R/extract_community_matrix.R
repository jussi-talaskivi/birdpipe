#' extract_community_matrix
#'
#' Extracts a community matrix from BirdPipe data
#' @param BirdPipe.data A BirdPipe data object
#' @param threshold Classification score threshold to be used to filter the data (influences number of detected species)
#' @param name.to.use Which names to use for the species
#' @return A community matrix, i.e. sampling events times species matrix
#' @examples
#' BirdPipe.data = load_data(BirdPipe.folder = "BirdPipe_demo_data");
#' extract_community_matrix(BirdPipe.data = BirdPipe.data);
#' @export
extract_community_matrix = function(BirdPipe.data = BirdPipe.data,
                            threshold = 0,
                            name.to.use = "species_name"){
  detections = droplevels(BirdPipe.data$detections[BirdPipe.data$detections$classification_score>=threshold,])
  detections$name = detections[,name.to.use]
  spp = levels(detections$name)
  sampling_events = levels(BirdPipe.data$recordings$sampling_event)
  Y = matrix(nrow=length(sampling_events), ncol=length(spp))
  rownames(Y) = sampling_events
  colnames(Y) = spp
  for(sampling_event in sampling_events){
    sel = detections$audio_filename %in% rownames(BirdPipe.data$recordings)[BirdPipe.data$recordings$sampling_event==sampling_event]
    ta = table(detections$name[sel])
    Y[sampling_event,names(ta)] = ta
  }
  return(Y)
}
