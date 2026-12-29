/*!
  @file nondom.cpp
  @author Klaus Kähler Holst
  @copyright 2023-2026, Klaus Kähler Holst

  @brief Non-dominated sets (Kung, Luccio & Preparata 1975)

*/
#include <target/nondom.hpp>
#include <algorithm>
#include <cstddef>
#include <iterator>
#include <map>
#include <numeric>
#include <vector>


namespace target {

namespace {

constexpr std::size_t kDirectCutoff = 16;

struct Point2D {
  double x0;
  double x1;
};

struct Point3D {
  double x0;
  double x1;
  double x2;
};

struct SweepPointA {
  double c0;
  double c1;
  double c2;
};

struct SweepPointB {
  double c0;
  double c1;
  double c2;
  std::size_t idx;
};

// Maintain a 2D Pareto staircase (strictly increasing y, strictly decreasing
// z). Returns true if (y, z) is not weakly dominated by any point currently in
// front (in which case it is inserted and dominated entries are removed).
bool insert_if_nondominated_2d(std::map<double, double> &front,
                               double y, double z) {
  auto it = front.upper_bound(y);
  if (it != front.begin()) {
    auto prev = std::prev(it);
    if (prev->second <= z) {
      return false;
    }
    if (prev->first == y) {
      prev->second = z;
    } else {
      front.emplace_hint(it, y, z);
    }
  } else {
    front.emplace_hint(it, y, z);
  }
  while (it != front.end() && it->second >= z) {
    it = front.erase(it);
  }
  return true;
}

arma::mat nondominated_1d(const arma::mat &x) {
  const std::size_t n = x.n_rows;
  const double *col0 = x.colptr(0);
  double min_val = col0[0];
  for (std::size_t i = 1; i < n; ++i) {
    if (col0[i] < min_val) {
      min_val = col0[i];
    }
  }
  arma::mat out(1, 1);
  out(0, 0) = min_val;
  return out;
}

arma::mat nondominated_2d(const arma::mat &x) {
  const std::size_t n = x.n_rows;
  const double *col0 = x.colptr(0);
  const double *col1 = x.colptr(1);

  std::vector<Point2D> pts(n);
  for (std::size_t i = 0; i < n; ++i) {
    pts[i] = {col0[i], col1[i]};
  }
  std::sort(pts.begin(), pts.end(),
            [](const Point2D &a, const Point2D &b) {
              if (a.x0 != b.x0) return a.x0 < b.x0;
              return a.x1 < b.x1;
            });

  std::vector<std::size_t> keep;
  keep.reserve(n);
  keep.push_back(0);
  double min_y = pts[0].x1;
  for (std::size_t i = 1; i < n; ++i) {
    if (pts[i].x1 < min_y) {
      min_y = pts[i].x1;
      keep.push_back(i);
    }
  }

  const std::size_t m = keep.size();
  arma::mat out(m, 2);
  double *out0 = out.colptr(0);
  double *out1 = out.colptr(1);
  for (std::size_t i = 0; i < m; ++i) {
    out0[i] = pts[keep[i]].x0;
    out1[i] = pts[keep[i]].x1;
  }
  return out;
}

arma::mat nondominated_3d(const arma::mat &x) {
  const std::size_t n = x.n_rows;
  const double *col0 = x.colptr(0);
  const double *col1 = x.colptr(1);
  const double *col2 = x.colptr(2);

  std::vector<Point3D> pts(n);
  for (std::size_t i = 0; i < n; ++i) {
    pts[i] = {col0[i], col1[i], col2[i]};
  }
  std::sort(pts.begin(), pts.end(),
            [](const Point3D &a, const Point3D &b) {
              if (a.x0 != b.x0) return a.x0 < b.x0;
              if (a.x1 != b.x1) return a.x1 < b.x1;
              return a.x2 < b.x2;
            });

  std::map<double, double> front;
  std::vector<std::size_t> keep;
  keep.reserve(n);
  for (std::size_t i = 0; i < n; ++i) {
    if (insert_if_nondominated_2d(front, pts[i].x1, pts[i].x2)) {
      keep.push_back(i);
    }
  }

  const std::size_t m = keep.size();
  arma::mat out(m, 3);
  double *out0 = out.colptr(0);
  double *out1 = out.colptr(1);
  double *out2 = out.colptr(2);
  for (std::size_t i = 0; i < m; ++i) {
    const Point3D &pt = pts[keep[i]];
    out0[i] = pt.x0;
    out1[i] = pt.x1;
    out2[i] = pt.x2;
  }
  return out;
}

// Kung, Luccio & Preparata (1975) divide-and-conquer algorithm for d >= 4.
// Points are stored row-major in strictly ascending lexicographic order with
// exact duplicates removed, so an earlier point can never be dominated by a
// later point and a dominates b (a < b) iff a[k] <= b[k] for all k >= 1.
class KungSolver {
 public:
  explicit KungSolver(const arma::mat &x)
      : p_(x.n_cols), m_(0) {
    const std::size_t n = x.n_rows;
    std::vector<double> raw(n * p_);
    for (std::size_t k = 0; k < p_; ++k) {
      const double *col = x.colptr(k);
      for (std::size_t i = 0; i < n; ++i) {
        raw[i * p_ + k] = col[i];
      }
    }

    std::vector<std::size_t> order(n);
    std::iota(order.begin(), order.end(), static_cast<std::size_t>(0));
    std::sort(order.begin(), order.end(),
              [&](std::size_t a, std::size_t b) {
                const double *pa = &raw[a * p_];
                const double *pb = &raw[b * p_];
                for (std::size_t k = 0; k < p_; ++k) {
                  if (pa[k] != pb[k]) return pa[k] < pb[k];
                }
                return false;
              });

    pts_.reserve(n * p_);
    for (std::size_t i = 0; i < n; ++i) {
      const double *cur = &raw[order[i] * p_];
      if (m_ > 0) {
        const double *prev = &pts_[(m_ - 1) * p_];
        bool equal = true;
        for (std::size_t k = 0; k < p_; ++k) {
          if (cur[k] != prev[k]) {
            equal = false;
            break;
          }
        }
        if (equal) continue;
      }
      pts_.insert(pts_.end(), cur, cur + p_);
      ++m_;
    }
  }

  arma::mat solve() const {
    std::vector<std::size_t> nd = minima(0, m_);
    std::sort(nd.begin(), nd.end());

    const std::size_t out_n = nd.size();
    arma::mat out(out_n, p_);
    for (std::size_t k = 0; k < p_; ++k) {
      double *col = out.colptr(k);
      for (std::size_t i = 0; i < out_n; ++i) {
        col[i] = pts_[nd[i] * p_ + k];
      }
    }
    return out;
  }

 private:
  std::size_t p_;
  std::size_t m_;
  std::vector<double> pts_;

  bool weakly_dominates(std::size_t a, std::size_t b, std::size_t c) const {
    const double *pa = &pts_[a * p_];
    const double *pb = &pts_[b * p_];
    for (std::size_t k = c; k < p_; ++k) {
      if (pa[k] > pb[k]) return false;
    }
    return true;
  }

  std::vector<std::size_t> filter_direct(
      const std::vector<std::size_t> &a,
      const std::vector<std::size_t> &b,
      std::size_t c) const {
    std::vector<std::size_t> res;
    res.reserve(b.size());
    for (std::size_t bi : b) {
      bool dominated = false;
      for (std::size_t ai : a) {
        if (weakly_dominates(ai, bi, c)) {
          dominated = true;
          break;
        }
      }
      if (!dominated) {
        res.push_back(bi);
      }
    }
    return res;
  }

  // O((|a| + |b|) log(|a| + |b|)) 3D base case (Algorithm 5.1 in Kung et al.)
  std::vector<std::size_t> filter_3d(
      const std::vector<std::size_t> &a,
      const std::vector<std::size_t> &b,
      std::size_t c) const {
    std::vector<SweepPointA> a_pts(a.size());
    for (std::size_t i = 0; i < a.size(); ++i) {
      const double *pa = &pts_[a[i] * p_ + c];
      a_pts[i] = {pa[0], pa[1], pa[2]};
    }
    std::sort(a_pts.begin(), a_pts.end(),
              [](const SweepPointA &u, const SweepPointA &v) {
                return u.c0 < v.c0;
              });

    std::vector<SweepPointB> b_pts(b.size());
    for (std::size_t i = 0; i < b.size(); ++i) {
      const double *pb = &pts_[b[i] * p_ + c];
      b_pts[i] = {pb[0], pb[1], pb[2], b[i]};
    }
    std::sort(b_pts.begin(), b_pts.end(),
              [](const SweepPointB &u, const SweepPointB &v) {
                return u.c0 < v.c0;
              });

    std::map<double, double> front;
    std::vector<std::size_t> res;
    res.reserve(b.size());

    std::size_t ia = 0;
    for (const SweepPointB &bp : b_pts) {
      while (ia < a_pts.size() && a_pts[ia].c0 <= bp.c0) {
        insert_if_nondominated_2d(front, a_pts[ia].c1, a_pts[ia].c2);
        ++ia;
      }
      auto it = front.upper_bound(bp.c1);
      if (it == front.begin() || std::prev(it)->second > bp.c2) {
        res.push_back(bp.idx);
      }
    }
    return res;
  }

  // Return all b in B not weakly dominated by any a in A on coords [c, p_).
  std::vector<std::size_t> filter_dominated(
      const std::vector<std::size_t> &a,
      const std::vector<std::size_t> &b,
      std::size_t c) const {
    if (b.empty()) return {};
    if (a.empty()) return b;
    if (a.size() <= kDirectCutoff || b.size() <= kDirectCutoff) {
      return filter_direct(a, b, c);
    }
    if (p_ - c == 3) {
      return filter_3d(a, b, c);
    }

    double min_a = pts_[a[0] * p_ + c];
    double max_a = min_a;
    for (std::size_t i = 1; i < a.size(); ++i) {
      double v = pts_[a[i] * p_ + c];
      if (v < min_a) min_a = v;
      if (v > max_a) max_a = v;
    }
    double min_b = pts_[b[0] * p_ + c];
    double max_b = min_b;
    for (std::size_t i = 1; i < b.size(); ++i) {
      double v = pts_[b[i] * p_ + c];
      if (v < min_b) min_b = v;
      if (v > max_b) max_b = v;
    }
    if (min_a > max_b) return b;
    if (max_a <= min_b) return filter_dominated(a, b, c + 1);

    std::vector<double> vals;
    vals.reserve(a.size() + b.size());
    for (std::size_t ai : a) vals.push_back(pts_[ai * p_ + c]);
    for (std::size_t bi : b) vals.push_back(pts_[bi * p_ + c]);
    const std::size_t mid_pos = vals.size() / 2;
    std::nth_element(vals.begin(), vals.begin() + mid_pos, vals.end());
    const double mu = vals[mid_pos];

    // Partition A and B around median mu (handles coordinate ties without
    // losing balance: |A_<| + |B_<| <= N/2 and |A_>| + |B_>| <= N/2).
    std::vector<std::size_t> a_lt, a_le, a_gt;
    a_lt.reserve(a.size());
    a_le.reserve(a.size());
    a_gt.reserve(a.size());
    for (std::size_t ai : a) {
      double v = pts_[ai * p_ + c];
      if (v < mu) {
        a_lt.push_back(ai);
        a_le.push_back(ai);
      } else if (v == mu) {
        a_le.push_back(ai);
      } else {
        a_gt.push_back(ai);
      }
    }

    std::vector<std::size_t> b_lt, b_eq, b_gt;
    b_lt.reserve(b.size());
    b_gt.reserve(b.size());
    for (std::size_t bi : b) {
      double v = pts_[bi * p_ + c];
      if (v < mu) {
        b_lt.push_back(bi);
      } else if (v == mu) {
        b_eq.push_back(bi);
      } else {
        b_gt.push_back(bi);
      }
    }

    std::vector<std::size_t> res = filter_dominated(a_lt, b_lt, c);
    std::vector<std::size_t> b_gt_surv = filter_dominated(a_gt, b_gt, c);
    b_eq.insert(b_eq.end(), b_gt_surv.begin(), b_gt_surv.end());
    std::vector<std::size_t> b_ge_surv = filter_dominated(a_le, b_eq, c + 1);
    res.insert(res.end(), b_ge_surv.begin(), b_ge_surv.end());
    return res;
  }

  std::vector<std::size_t> minima(std::size_t l, std::size_t r) const {
    const std::size_t len = r - l;
    if (len == 0) return {};
    if (len == 1) return {l};
    if (len <= kDirectCutoff) {
      std::vector<std::size_t> front;
      front.reserve(len);
      front.push_back(l);
      for (std::size_t i = l + 1; i < r; ++i) {
        bool dominated = false;
        for (std::size_t j : front) {
          if (weakly_dominates(j, i, 1)) {
            dominated = true;
            break;
          }
        }
        if (!dominated) {
          front.push_back(i);
        }
      }
      return front;
    }

    const std::size_t mid = l + len / 2;
    std::vector<std::size_t> top = minima(l, mid);
    std::vector<std::size_t> bottom = minima(mid, r);
    std::vector<std::size_t> kept = filter_dominated(top, bottom, 1);
    top.insert(top.end(), kept.begin(), kept.end());
    return top;
  }
};

}  // namespace

  /*!
    Non-dominated set (Kung, Luccio & Preparata 1975)

    @param x matrix with objective values (n x p matrix with p the dimension
             of the objective)

  */
  arma::mat nondominated(const arma::mat &x) {
    if (x.n_rows <= 1 || x.n_cols == 0) {
      return x;
    }
    if (x.n_cols == 1) {
      return nondominated_1d(x);
    }
    if (x.n_cols == 2) {
      return nondominated_2d(x);
    }
    if (x.n_cols == 3) {
      return nondominated_3d(x);
    }
    KungSolver solver(x);
    return solver.solve();
  }

}  // namespace target
