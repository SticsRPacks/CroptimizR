# Give an observation list the class set by SticsRFiles::get_obs(), so that
# tests can check functions behave the same with and without this class.
as_cropr_obs <- function(obs_list) {
  structure(obs_list, class = "cropr_observation")
}
