#include "package.h"
#include "functions.h"

// [[Rcpp::export]]
Rcpp::NumericVector rcpp_target_maximums_in_planning_units(
  Rcpp::List rij_list, Rcpp::List targets_list, Rcpp::NumericMatrix costs,
  const bool has_mandatory_allocation_constraints = false
) {
  // initialization
  std::vector<arma::sp_mat> rij;
  import_rij(rij_list, rij);
  Rcpp::List targets_zone = targets_list["zone"];
  Rcpp::IntegerVector targets_feature =
    Rcpp::clone<Rcpp::IntegerVector>(targets_list["feature"]) - 1;
  Rcpp::NumericVector out(targets_feature.size());
  const std::size_t n_t = targets_feature.size();
  const std::size_t n_z = rij.size();
  // main processing
  boost::unordered_map<std::size_t, double, boost::hash<std::size_t>> map;
  auto it2 = map.begin();
  double curr_sum;
  std::size_t n_preallocate;
  for (std::size_t i = 0; i < n_t; ++i) {
    // determine pre-allocation size
    n_preallocate = 0;
    for (std::size_t z = 0; z < rij.size(); ++z) {
      n_preallocate += rij[z].col(targets_feature[i]).n_nonzero;
    }
    // create a map to store maximum value for each planning unit for the
    // feature across all zones
    for (std::size_t z = 0; z < n_z; ++z) {
      for (
        auto it = rij[z].begin_col(targets_feature[i]);
        it != rij[z].end_col(targets_feature[i]);
        ++it
      ) {
        // note that values in planning units with NA cost values are excluded /
        // from calculations
        if (!Rcpp::NumericMatrix::is_na(costs(it.row(), z))) {
          it2 = map.find(it.row());
          if (it2 != map.end()) {
            it2->second = std::max(static_cast<double>(*it), it2->second);
          } else if (!has_mandatory_allocation_constraints || (*it > 0.0)) {
            map[it.row()] = *it;
          }
        }
      }
    }
    // calculate total and store in output
    curr_sum = 0.0;
    for (const auto& item : map) {
      curr_sum += item.second;
    }
    out[i] = curr_sum;
    // reset map
    map.clear();
    map.reserve(n_preallocate);
  }
  // return result
  return out;
}
