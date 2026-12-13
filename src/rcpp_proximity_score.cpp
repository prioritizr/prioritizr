#include "rcpp_ferrier_score.h"

// [[Rcpp::export]]
Rcpp::List rcpp_proximity_score(
  Rcpp::List rij_list,
  Rcpp::NumericVector feature_maximums,
  Rcpp::List targets_list,
  Rcpp::NumericMatrix status
) {
  // initialization
  Rcout << "here1" << std::endl;
  /// prepare inputs
  std::vector<arma::sp_mat> rij;
  import_rij(rij_list, rij, false);
  Rcpp::NumericVector targets_value = targets_list["value"];
  Rcpp::List targets_zone = targets_list["zone"];
  Rcpp::IntegerVector targets_feature =
      Rcpp::clone<Rcpp::IntegerVector>(targets_list["feature"]) - 1;
  /// calculate constants
  const std::size_t n_pu = status.nrow();
  const std::size_t n_z = status.ncol();
  const std::size_t n_f = rij[0].n_rows;
  const std::size_t n_t = targets_value.size();
  /// prepare data structures
  std::vector<arma::mat> score(n_z);
  for (std::size_t z = 0; z < n_z; ++z) {
    score[z].resize(n_f, n_pu);
    score[z].zeros();
  }
  Rcpp::NumericMatrix alpha(n_pu, n_t);
  Rcpp::NumericMatrix beta(n_pu, n_z);

  // preliminary calculations
  Rcout << "here2" << std::endl;
  // create a matrix to indicate if each target pertains to each zone
  Rcpp::IntegerVector curr_targets_zone;
  Rcpp::LogicalMatrix targets_zone_matrix(n_t, n_z);
  for (std::size_t z = 0; z < n_z; ++z) {
    for (std::size_t i = 0; i < n_t; ++i) {
      curr_targets_zone = targets_zone[i];
      targets_zone_matrix(i, z) =
        std::find(curr_targets_zone.begin(), curr_targets_zone.end(), z + 1) !=
        curr_targets_zone.end();
    }
  }

  // calculate zone-specific alpha scores
  Rcout << "here3" << std::endl;
  std::size_t f;
  for (std::size_t z = 0; z < n_z; ++z) {
    for (std::size_t j = 0; j < n_pu; ++j) {
      // if status allocates planning unit j to planning unit i
      if (status(j, z) > 1.0e-6) {
        for (std::size_t i = 0; i < n_t; ++i) {
          f = targets_feature[i];
          if (targets_zone_matrix(i, z)) {
            if (targets_value[i] < 1.0e-6) {
              // if target is 0, then set score to 0
              score[z](i, j) = 0.0;
            } else if (
              (targets_value[i] > feature_maximums[f]) &&
              (rij[z](f, j) < 1.0e-6)
            ) {
              // if target is larger than maximum and rij is zero,
              // then set score to 0
              score[z](i, j) = 0.0;
            } else if (
              (targets_value[i] > feature_maximums[f]) &&
              (rij[z](f, j) > 1.0e-6)
            ) {
              // if target is larger than maximum and rij is non-zero,
              // then set score to 1
              score[z](i, j) = 1.0;
            } else {
              // otherwise, then set score based on rij as a proportion
              // of the difference between the maximum and the target
              score[z](i, j) = std::min(
                (status(j, z) * rij[z](f, j)) /
                  (feature_maximums[f] - targets_value[i]),
                1.0
              );
              score[z](i, j) =
                std::isnan(score[z](i, j)) ? 0.0 : score[z](i, j);
            }
          }
        }
      }
    }
  }

  // calculate alpha scores
  Rcout << "here4" << std::endl;
  for (std::size_t z = 0; z < n_z; ++z) {
    for (std::size_t j = 0; j < n_pu; ++j) {
      for (std::size_t i = 0; i < n_t; ++i) {
        alpha(j, i) += score[z](i, j);
      }
    }
  }

  // calculate beta scores
  Rcout << "here5" << std::endl;
  double v;
  for (std::size_t z = 0; z < n_z; ++z) {
    for (std::size_t j = 0; j < n_pu; ++j) {
      v = 1.0;
      for (std::size_t i = 0; i < n_t; ++i) {
        v *= (1.0 - score[z](i, j));
      }
      beta(j, z) = 1.0 - v;
    }
  }

  // return result
  Rcout << "here6" << std::endl;
  return Rcpp::List::create(
    Rcpp::Named("alpha") = Rcpp::wrap(alpha),
    Rcpp::Named("beta") = Rcpp::wrap(beta)
  );
}
