#include "package.h"
#include "functions.h"
#include <boost/container_hash/hash.hpp>

// [[Rcpp::export]]
arma::sp_mat rcpp_feature_max_rij_values(
  Rcpp::List rij_list, Rcpp::NumericMatrix costs
) {
  // initialization
  std::vector<arma::sp_mat> rij;
  import_rij(rij_list, rij, false);
  // determine preallocation length
  std::size_t n_preallocate = 0;
  for (std::size_t i = 0; i < rij.size(); ++i) {
    n_preallocate += rij[i].n_nonzero;
  }
  // create map to store maximum values
  using SizePair = std::pair<std::size_t, std::size_t>;
  boost::unordered_map<SizePair, double, boost::hash<SizePair>> map;
  map.reserve(n_preallocate);
  auto it2 = map.begin();
  std::pair<std::size_t, std::size_t> curr_pair;
  for (std::size_t z = 0; z < rij.size(); ++z) {
    for (auto it = rij[z].begin(); it != rij[z].end(); ++it) {
      // note that values in planning units with NA cost values are excluded /
      // from calculations
      if (!Rcpp::NumericMatrix::is_na(costs(it.col(), z))) {
        curr_pair = std::make_pair(it.row(), it.col());
        it2 = map.find(curr_pair);
        if ((it2 == map.end()) && (*it > 0.0)) {
          map[curr_pair] = *it;
        } else {
          it2->second = std::max(static_cast<double>(*it), it2->second);
        }
      }
    }
  }
  // create matrix
  arma::uword nnz = map.size();
  arma::umat locations(2, nnz);
  arma::vec values(nnz);
  arma::uword i = 0;
  for (const auto& items : map) {
    locations(0, i) = items.first.first;
    locations(1, i) = items.first.second;
    values(i) = items.second;
    ++i;
  }
  arma::sp_mat out(locations, values, rij[0].n_rows, rij[0].n_cols, true);
  // return result
  return out;
}
