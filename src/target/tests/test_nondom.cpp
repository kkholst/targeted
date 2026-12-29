/*!
  @file test_nondom.cpp
  @author Klaus Kähler Holst
  @copyright 2023-2026, Klaus Kähler Holst

  @brief Unit tests for non-dominated sets algorithm

*/
#include <doctest/doctest.h>
#include <spdlog/spdlog.h>
#include <target/target.hpp>
#include <target/nondom.hpp>
#include <algorithm>
#include <cstddef>
#include <random>
#include <vector>

using namespace arma;
using namespace target;

namespace {

using PointRow = std::vector<double>;

std::vector<PointRow> to_sorted_rows(const arma::mat &m) {
  std::vector<PointRow> rows(m.n_rows, PointRow(m.n_cols));
  for (std::size_t i = 0; i < m.n_rows; ++i) {
    for (std::size_t k = 0; k < m.n_cols; ++k) {
      rows[i][k] = m(i, k);
    }
  }
  std::sort(rows.begin(), rows.end());
  return rows;
}

std::vector<PointRow> brute_force_nondom(const arma::mat &x) {
  std::vector<PointRow> pts = to_sorted_rows(x);
  pts.erase(std::unique(pts.begin(), pts.end()), pts.end());

  const std::size_t p = x.n_cols;
  std::vector<PointRow> out;
  for (std::size_t i = 0; i < pts.size(); ++i) {
    bool dominated = false;
    for (std::size_t j = 0; j < pts.size(); ++j) {
      if (i == j) continue;
      bool le_all = true;
      bool lt_any = false;
      for (std::size_t k = 0; k < p; ++k) {
        if (pts[j][k] > pts[i][k]) {
          le_all = false;
          break;
        }
        if (pts[j][k] < pts[i][k]) {
          lt_any = true;
        }
      }
      if (le_all && lt_any) {
        dominated = true;
        break;
      }
    }
    if (!dominated) {
      out.push_back(pts[i]);
    }
  }
  return out;
}

}  // namespace

TEST_CASE("nondom basic and edge cases") {
  spdlog::info("Testing nondom:");

  arma::mat x = {
      {1.0, 0.5},
      {0.0, 1.0},
      {1.0, 0.0},
      {0.5, 1.0},
      {1.0, 1.0},
      {0.8, 0.8}
  };

  arma::mat res = target::nondominated(x);
  REQUIRE(res.n_rows == 3);
  REQUIRE(res.n_cols == 2);
  std::vector<PointRow> expected = {
      {0.0, 1.0},
      {0.8, 0.8},
      {1.0, 0.0}
  };
  REQUIRE(to_sorted_rows(res) == expected);

  // Empty and single-row inputs
  arma::mat empty(0, 3);
  arma::mat res_empty = target::nondominated(empty);
  REQUIRE(res_empty.n_rows == 0);
  REQUIRE(res_empty.n_cols == 3);

  arma::mat single = {{3.0, -2.0, 1.0}};
  arma::mat res_single = target::nondominated(single);
  REQUIRE(res_single.n_rows == 1);
  REQUIRE(to_sorted_rows(res_single) == to_sorted_rows(single));

  // 1D with duplicates and negative values
  arma::mat x1d = {{2.0}, {-1.5}, {0.0}, {-1.5}, {3.0}};
  arma::mat res1d = target::nondominated(x1d);
  REQUIRE(res1d.n_rows == 1);
  REQUIRE(res1d.n_cols == 1);
  REQUIRE(res1d(0, 0) == -1.5);

  // Identical rows are deduplicated across dimensions
  for (std::size_t p = 1; p <= 5; ++p) {
    arma::mat same(10, p);
    for (std::size_t i = 0; i < 10; ++i) {
      for (std::size_t k = 0; k < p; ++k) {
        same(i, k) = -2.5 + static_cast<double>(k);
      }
    }
    arma::mat res_same = target::nondominated(same);
    REQUIRE(res_same.n_rows == 1);
    REQUIRE(res_same.n_cols == p);
  }
}

TEST_CASE("nondom matches brute-force oracle across dimensions") {
  std::mt19937_64 rng(42);
  std::uniform_real_distribution<double> udist(-5.0, 5.0);
  std::uniform_int_distribution<int> idist(-2, 2);

  for (std::size_t p = 1; p <= 6; ++p) {
    // Random continuous points
    arma::mat cont(120, p);
    for (std::size_t i = 0; i < cont.n_rows; ++i) {
      for (std::size_t k = 0; k < p; ++k) {
        cont(i, k) = udist(rng);
      }
    }
    REQUIRE(to_sorted_rows(target::nondominated(cont)) ==
            brute_force_nondom(cont));

    // Discrete grid points with heavy ties and duplicates
    arma::mat disc(150, p);
    for (std::size_t i = 0; i < disc.n_rows; ++i) {
      for (std::size_t k = 0; k < p; ++k) {
        disc(i, k) = static_cast<double>(idist(rng));
      }
    }
    REQUIRE(to_sorted_rows(target::nondominated(disc)) ==
            brute_force_nondom(disc));
  }

  // Constant-column ties in 4D and 5D
  for (std::size_t p = 4; p <= 5; ++p) {
    for (std::size_t fixed_col = 0; fixed_col < p; ++fixed_col) {
      arma::mat tied(100, p);
      for (std::size_t i = 0; i < tied.n_rows; ++i) {
        for (std::size_t k = 0; k < p; ++k) {
          tied(i, k) = (k == fixed_col) ? 1.0 : udist(rng);
        }
      }
      REQUIRE(to_sorted_rows(target::nondominated(tied)) ==
              brute_force_nondom(tied));
    }
  }
}
