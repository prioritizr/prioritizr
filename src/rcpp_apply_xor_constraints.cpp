#include "package.h"
#include "optimization_problem.h"
#include "functions.h"

// [[Rcpp::export]]
bool rcpp_apply_xor_constraints(SEXP x, const Rcpp::List cliques) {

  // initialization
  Rcpp::XPtr<OPTIMIZATIONPROBLEM> ptr = Rcpp::as<Rcpp::XPtr<OPTIMIZATIONPROBLEM>>(x);
  std::size_t A_original_nrow = ptr->_rhs.size();
  const std::size_t n_z = ptr->_number_of_zones;
  const std::size_t n_pu = ptr->_number_of_planning_units;

  // define variables
  std::size_t r = A_original_nrow;
  std::size_t n_cliques = cliques.size();
  Rcpp::IntegerVector curr_clique;
  std::size_t curr_clique_size;
  std::size_t planning_unit_for_first_dv_in_clique;
  bool clique_is_all_same_planning_unit;

  // add constraints based on cliques
  for (std::size_t j = 0; j < n_cliques; ++j) {
    // extract y'th zone clique
    curr_clique = cliques[j];
    curr_clique_size = static_cast<std::size_t>(curr_clique.size());
    // if more than one zone in problem,
    // then determine if clique contains only decision variables for the
    // same planning unit in multiple zones
    if (n_z > 1) {
      planning_unit_for_first_dv_in_clique = curr_clique[0] % n_pu;
      clique_is_all_same_planning_unit = true;
      for (
        std::size_t i = 1;
        i < curr_clique_size && clique_is_all_same_planning_unit;
        ++i
      ) {
        clique_is_all_same_planning_unit =
          planning_unit_for_first_dv_in_clique ==
          static_cast<std::size_t>(curr_clique[i] % n_pu);
      }
    } else {
      clique_is_all_same_planning_unit = false;
    }
    // if clique does contain decision variables that are for different
    // planning units, then add a constraint based on the clique
    if (!clique_is_all_same_planning_unit) {
      // add row numbers for constraint matrix values
      for (std::size_t i = 0; i < curr_clique_size; ++i) {
        ptr->_A_i.push_back(r);
      }
      // add column numbers for constraint matrix values
      for (std::size_t i = 0; i < curr_clique_size; ++i) {
        ptr->_A_j.push_back(curr_clique[i] - 1);
      }
      // add coefficients for constraint matrix values
      for (std::size_t i = 0; i < curr_clique_size; ++i) {
        ptr->_A_x.push_back(1.0);
      }
      // add remaining constraint information
      ptr->_sense.push_back("<=");
      ptr->_rhs.push_back(1.0);
      ptr->_row_ids.push_back("x");
      // increment row counter
      ++r;
    }
  }

  // return result
  return true;
}
