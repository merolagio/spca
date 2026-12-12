#include <RcppEigen.h>
#include <algorithm>
#include <cmath>
#include <stdexcept>

#include "support_shared.h"
#include "support_fat.h"

using namespace Rcpp;
using namespace Eigen;
using namespace std;

// [[Rcpp::depends(RcppEigen)]]

using Eigen::MatrixXd;
using Eigen::VectorXd;
using Eigen::VectorXi;
using Eigen::SelfAdjointEigenSolver;
using Eigen::GeneralizedSelfAdjointEigenSolver;

// Compute the first ncomps PCA eigenpairs for a fat data matrix.
// The power method is applied in row space and weights are mapped back to columns.
Rcpp::List PMnEigenpairs_fat(const Eigen::Ref<const Eigen::MatrixXd>& X,
                          int ncomps,
                          double epsPM,
                          int maxiterPM)
{
  const int n = X.rows();
  const int p = X.cols();
  Eigen::MatrixXd K = X * X.transpose();
  Eigen::MatrixXd weights(p, ncomps);
  Eigen::MatrixXd scores(n, ncomps);
  Eigen::VectorXd eigval(ncomps);

  for (int j = 0; j < ncomps; ++j) {
    double val = 0.0;
    Eigen::VectorXd u_scaled = eigvecPMC(K, val, epsPM, maxiterPM);
    if (!std::isfinite(val) || val <= 0.0)
      Rcpp::stop("PMnEigenpairs: non-positive eigenvalue in fat backend");

    Eigen::VectorXd u = u_scaled / std::sqrt(val);
    Eigen::VectorXd a = X.transpose() * u / std::sqrt(val);
    const double anrm = a.norm();
    if (!std::isfinite(anrm) || anrm <= 0.0)
      Rcpp::stop("PMnEigenpairs: zero or non-finite weight norm in fat backend");
    a /= anrm;

    if (a(0) < 0.0) {
      a = -a;
      u = -u;
    }

    double defl_vexp = 0.0;
    deflT_rank1(u, K, defl_vexp);

    weights.col(j) = a;
    scores.col(j) = std::sqrt(val) * u;
    eigval(j) = val;
  }

  return Rcpp::List::create(
    Rcpp::Named("vec") = weights,
    Rcpp::Named("scores") = scores,
    Rcpp::Named("val") = eigval
  );
}

// deflT_rank1
//
// Computed via rank-1 Woodbury update (O(n^2) instead of O(n^3)):
// Kx = K * x
// K -= (Kx x' + x Kx') / (x'x) - x (x'Kx) x' / (x'x)^2
// P = I_n - x x' / (x'x)
//   K <- P K P
//   vexp = trace_before - trace_after
//
// @param x vector of weights size p
// @param K covariance matrix, typically already deflated of previous components
// @param vexp scalar (output)
// 
// @returns 
// K (by reference) the deflated matrix
// vexp the variance expalined by the component

void deflT_rank1(const Eigen::Ref<const Eigen::VectorXd>& x,
                        Eigen::MatrixXd& K,
                        double& vexp)
{
  double traceK = K.trace();
  double xnorm2 = x.squaredNorm();
  
  Eigen::VectorXd Kx = K * x;
  double xKx = x.dot(Kx);
  
  // K -= (Kx x' + x Kx') / (x'x) - x (x'Kx) x' / (x'x)^2
  K.noalias() -= (Kx * x.transpose() + x * Kx.transpose()) / xnorm2;
  K.noalias() += (xKx / (xnorm2 * xnorm2)) * (x * x.transpose());
  
  vexp = traceK - K.trace();
}


// =============================================================================
// deflT_F
//
// Deflates a cross-product matrix K = Q Q' by the score matrix PC.
//
// Input:
//   PC      - n x m matrix of score vectors.
//   K       - n x n cross-product matrix, Q Q', modified in place.
//   curvexp - trace(K) before deflation.
//   vexp    - output variance explained, curvexp - trace(K) after deflation.
//
// What it does:
//   Forms the orthogonal projector
//     P = I - PC (PC' PC)^(-1) PC',
//   and updates
//     K <- P K P.
//
// How it is used:
//   - with one score column, it deflates the Q Q' matrix of the new
//     component extracted;
//   - with several score columns, it computes exact cumulative variance
//     explained.
// =============================================================================
void deflT_F(Eigen::MatrixXd PC, Eigen::MatrixXd& K, double curvexp, double& vexp) {
  try {
    const int n = K.cols();
    
    if (PC.rows() != n)
      Rcpp::stop("deflT_F: incompatible dimensions of PC and K");
    if (!PC.allFinite() || !K.allFinite())
      Rcpp::stop("deflT_F: PC and K must contain only finite values");
    
    Eigen::MatrixXd G = PC.transpose() * PC;
    Eigen::LDLT<Eigen::MatrixXd> ldltG(G);
    if (ldltG.info() != Eigen::Success || !ldltG.isPositive())
      Rcpp::stop("deflT_F: PC' PC is singular or not positive definite");
    
    Eigen::MatrixXd Pt = PC.transpose();
    Eigen::MatrixXd GP = ldltG.solve(Pt);
    if (!GP.allFinite())
      Rcpp::stop("deflT_F: solve failed; PC' PC is singular");
    
    Eigen::MatrixXd P = Eigen::MatrixXd::Identity(n, n) - PC * GP;
    
    K = P * K * P;
    vexp = curvexp - K.trace();
  }
  catch (std::exception& ex) {
    Rcpp::stop("deflT_F failed: " + std::string(ex.what()));
  }
  catch (...) {
    Rcpp::stop("deflT_F failed: unknown C++ error");
  }
}

void cspcaTC(const Eigen::Ref<const Eigen::MatrixXd>& X,
             const Eigen::Ref<const Eigen::MatrixXd>& K,
             double& eigval,
             const Eigen::VectorXi& indj,
             int cardt,
             Eigen::VectorXd& a,
             Eigen::MatrixXd& scores,
             bool& singular,
             int comp_number,
             bool PM,
             double epsPM,
             int maxiterPM) {
  singular = false;
  eigval = 0.0;
  
  try {
    const int n = X.rows();
    
    Eigen::MatrixXd Xd(n, cardt);
    Eigen::VectorXi indt = indj.head(cardt);
    makeXdC(X, indt, Xd);
    
    Eigen::MatrixXd Sd = Xd.transpose() * Xd;
    Eigen::MatrixXd P = Xd.transpose() * K * Xd;
    
    Eigen::VectorXd vec(cardt);
    if (PM) {
      vec = GeigvecPMC(P, Sd, eigval, epsPM, maxiterPM);
    } else {
      Eigen::GeneralizedSelfAdjointEigenSolver<Eigen::MatrixXd> es(P, Sd);
      if (es.info() != Eigen::Success)
        throw std::runtime_error("generalized eigen solver failed in cspcaTC");
      vec = es.eigenvectors().col(cardt - 1);
      eigval = es.eigenvalues()(cardt - 1);
    }
    
    const double nv = vec.norm();
    if (!std::isfinite(eigval) || !std::isfinite(nv) || nv <= 0.0)
      throw std::runtime_error("invalid generalized eigen solution in cspcaTC");
    
    a.head(cardt) = vec.array() / nv;
    scores.col(comp_number) = Xd * a.head(cardt);
  }
  catch (...) {
    singular = true;
    eigval = 0.0;
    a.head(cardt).setZero();
    scores.col(comp_number).setZero();
  }
}


//====================================
// uncorrelated components
//====================================
// computes CSPCA for fat matrices    

// extra input
// B is marix of previous components XA[, j-1]
void uspcaTC(
    const Eigen::Ref<const Eigen::MatrixXd>& X,
    const Eigen::Ref<const Eigen::MatrixXd>& T,
    double& eigval,
    const Eigen::VectorXi& indj,
    int cardt,
    Eigen::VectorXd& a,
    Eigen::MatrixXd& scores,
    bool& singular,
    int comp_number,
    bool PM,
    double epsPM,
    int maxiterPM) {
  if (cardt < comp_number + 1) {
    Rcpp::Rcout << "uspca, component " << comp_number + 1 << std::endl;
    throw Rcpp::exception(" must pass cardt > comp_number + 1");
  }
  
  singular = false;
  eigval = 0.0;
  
  try {
    const int n = X.rows();
    
    Eigen::MatrixXd Xd(n, cardt);
    makeXdC(X, indj.head(cardt), Xd);
    
    Eigen::MatrixXd Sd = Xd.transpose() * Xd;
    Eigen::MatrixXd C(cardt, cardt);
    Eigen::MatrixXd P(cardt, cardt);
    Eigen::VectorXd vec(cardt);
    
    if (comp_number > 0) {
      Eigen::LDLT<Eigen::MatrixXd> ldltSd(Sd);
      if (ldltSd.info() != Eigen::Success || !ldltSd.isPositive())
        throw std::runtime_error("selected crossproduct submatrix is singular in uspcaTC");
      
      Eigen::MatrixXd R = Xd.transpose() * scores.leftCols(comp_number);
      Eigen::MatrixXd K = ldltSd.solve(R);
      if (!K.allFinite())
        throw std::runtime_error("solve with selected crossproduct submatrix failed in uspcaTC");
      
      Eigen::MatrixXd M = R.transpose() * K;
      
      if (comp_number == 1) {
        if (!std::isfinite(M(0, 0)) || std::abs(M(0, 0)) <= 0.0)
          throw std::runtime_error("constraint denominator is zero in uspcaTC");
        
        C = Eigen::MatrixXd::Identity(cardt, cardt) -
          ((R * K.transpose()).array() / M(0, 0)).matrix();
      } else {
        Eigen::LDLT<Eigen::MatrixXd> ldltM(M);
        if (ldltM.info() != Eigen::Success)
          throw std::runtime_error("constraint matrix factorization failed in uspcaTC");
        
        Eigen::MatrixXd RK = ldltM.solve(K.transpose());
        if (!RK.allFinite())
          throw std::runtime_error("constraint matrix solve failed in uspcaTC");
        
        C = Eigen::MatrixXd::Identity(cardt, cardt) - R * RK;
      }
      
      P = C * Xd.transpose() * T * Xd * C.transpose();
    } else {
      P = Xd.transpose() * T * Xd;
    }
    
    if (PM) {
      vec = GeigvecPMC(P, Sd, eigval, epsPM, maxiterPM);
    } else {
      Eigen::GeneralizedSelfAdjointEigenSolver<Eigen::MatrixXd> es(P, Sd);
      if (es.info() != Eigen::Success)
        throw std::runtime_error("generalized eigen solver failed in uspcaTC");
      vec = es.eigenvectors().col(cardt - 1);
      eigval = es.eigenvalues()(cardt - 1);
    }
    
    const double nv = vec.norm();
    if (!std::isfinite(eigval) || !std::isfinite(nv) || nv <= 0.0)
      throw std::runtime_error("invalid generalized eigen solution in uspcaTC");
    
    a.head(cardt) = vec.array() / nv;
    scores.col(comp_number) = Xd * a.head(cardt);
  }
  catch (...) {
    singular = true;
    eigval = 0.0;
    a.head(cardt).setZero();
    scores.col(comp_number).setZero();
  }
}


// projected components
// inputs 
// original data matrix
// r current PC to fit
// others are output as above 
void pspcaTC(
    const Eigen::Ref<const Eigen::MatrixXd>& X,
    const Eigen::VectorXd& r,
    const Eigen::VectorXi& indj,
    int cardt,
    Eigen::VectorXd& a,
    Eigen::MatrixXd& scores,
    bool& singular,
    int comp_number) {
  singular = false;
  
  try {
    const int n = X.rows();
    
    Eigen::MatrixXd Xd(n, cardt);
    makeXdC(X, indj.head(cardt), Xd);
    
    Eigen::MatrixXd Sd = Xd.transpose() * Xd;
    Eigen::LDLT<Eigen::MatrixXd> ldltSd(Sd);
    if (ldltSd.info() != Eigen::Success || !ldltSd.isPositive())
      throw std::runtime_error("selected crossproduct submatrix is singular in pspcaTC");
    
    Eigen::VectorXd rhs = Xd.transpose() * r;
    Eigen::VectorXd vec = ldltSd.solve(rhs);
    if (!vec.allFinite())
      throw std::runtime_error("solve with selected crossproduct submatrix failed in pspcaTC");
    
    const double nv = vec.norm();
    if (!std::isfinite(nv) || nv <= 0.0)
      throw std::runtime_error("invalid solution in pspcaTC");
    
    a.head(cardt) = vec.array() / nv;
    scores.col(comp_number) = Xd * a.head(cardt);
  }
  catch (...) {
    singular = true;
    a.head(cardt).setZero();
    scores.col(comp_number).setZero();
  }
}

double compute_r2_subset_T(const Eigen::Ref<const Eigen::MatrixXd>& X,
                                  const VectorXd& u,
                                  const VectorXi& indj,
                                  int cardt)
{
  if (cardt <= 0) return 0.0;

  MatrixXd Xd(X.rows(), cardt);
  VectorXi indt = indj.head(cardt);
  makeXdC(X, indt, Xd);

  MatrixXd XtX = Xd.transpose() * Xd;
  VectorXd Xtu = Xd.transpose() * u;
  VectorXd beta(cardt);

  LLT<MatrixXd> llt(XtX);
  if (llt.info() == Eigen::Success) beta = llt.solve(Xtu);
  else beta = LDLT<MatrixXd>(XtX).solve(Xtu);

  // u is unit norm so ||u||^2 = 1; no division needed
  double r2 = u.dot(Xd * beta);
  if (r2 < 0.0) r2 = 0.0;
  if (r2 > 1.0) r2 = 1.0;
  return r2;
}

double compute_cvexp_T(const MatrixXd& scores_all,
                              int ncomps,
                              const MatrixXd& D_orig,
                              double totvexp)
{
  double cvexp_val = 0.0;
  MatrixXd D_work = D_orig;
  deflT_F(scores_all.leftCols(ncomps), D_work, totvexp, cvexp_val);
  return cvexp_val;
}

void compute_vexp_cvexp_T_exact(const MatrixXd& scores,
                                       int nc,
                                       const MatrixXd& D_orig,
                                       double totvexp,
                                       VectorXd& vexp,
                                       VectorXd& cvexp)
{
  vexp = VectorXd::Zero(nc);
  cvexp = VectorXd::Zero(nc);

  for (int j = 0; j < nc; j++) {
    MatrixXd Dtmp = D_orig;
    double cv = 0.0;
    deflT_F(scores.leftCols(j + 1), Dtmp, totvexp, cv);
    cvexp(j) = cv;
    vexp(j) = (j == 0) ? cv : (cv - cvexp(j - 1));
  }
}

// cspcaTQ
//
// Correlated LS-SPCA eigensolve for fat matrices.
// Same math as cspcaTC but:
//   - does not write scores
//   - does not take comp_number
//
// Used when only eigval and weights are needed during variable selection.
// =============================================================================
static void cspcaTQ(const Eigen::Ref<const Eigen::MatrixXd>& X,
             const MatrixXd& K,
             double& eigval,
             const VectorXi& indj,
             int cardt,
             Eigen::VectorXd& a,
             bool PM,
             double epsPM, //1e-5,
             int maxiterPM) // 100)
{
  const int n = X.rows();

  Eigen::MatrixXd Xd(n, cardt);
  VectorXi indt = indj.head(cardt);
  makeXdC(X, indt, Xd);

  Eigen::MatrixXd Sd = Xd.transpose() * Xd;
  Eigen::MatrixXd P = Xd.transpose() * K * Xd;

  Eigen::VectorXd vec(cardt);
  if (PM) {
    vec = GeigvecPMC(P, Sd, eigval, epsPM, maxiterPM);
  } else {
    GeneralizedSelfAdjointEigenSolver<Eigen::MatrixXd> es(P, Sd);
    vec = es.eigenvectors().col(cardt - 1);
    eigval = es.eigenvalues()(cardt - 1);
  }

  a.head(cardt) = vec.array() / vec.norm();
}


// Variable selection for fat matrices.
//
// Tests forward T-based variable selection on the first component. When
// stop_rule = 0, screening is based on partial \eqn{r^2} and the target is
// checked via \eqn{\|u_w\|^2 \le 1 - \alpha}. When stop_rule = 1, cvexp is
// checked after each forward step. The T-functions use the row-space /
// inverse-SVD approach based on the PC of
// \eqn{X_{\mathrm{def}} X_{\mathrm{def}}'} (\eqn{n \times n}), which is more
// efficient than working with \eqn{X_{\mathrm{def}}' X_{\mathrm{def}}}
// (\eqn{p \times p}) when \eqn{p > n}.
//
// @param X Data matrix (\eqn{n \times p}), centered, with \eqn{n < p}.
// @param alpha Target proportion of PC variance (default 0.95).
// @param mincard Minimum cardinality (default 1).
// @param varsel_method Variable-selection method. For fat matrices only
//   \code{0} (forward) is supported.
// @param stop_rule Stopping rule: \code{0} = \eqn{r^2},
//   \code{1} = CVEXP (default 1).
// @param exact_cvexp If TRUE, compute exact cumulative variance (default FALSE).
// @param PM Use power method (default TRUE).
// @param epsPM Power-method tolerance (default 1e-5).
// @param maxiterPM Power-method max iterations (default 150).
// @return A list with selected indices, cardinality, weights, vexp, cvexp,
//   and r2.
bool fwd_selectT(const Eigen::Ref<const Eigen::MatrixXd>& X,
                  const Eigen::MatrixXd& D,
                  const Eigen::MatrixXd& D_orig,
                  double totvexp,
                  const Eigen::VectorXd& u,
                  double oldcvexp,
                  double maxcvexp,
                  double alpha,
                  int mincard,
                  int stop_rule,
                  Eigen::VectorXd& a,
                  Eigen::VectorXi& ind,
                  int& cardt,
                  double& vexp,
                  double& cvexp,
                  double& r2,
                  Eigen::MatrixXd& scores,
                  int comp_number,
                  bool exact_cvexp,
                  bool PM,
                  double epsPM, // 1e-5,
                  int maxiterPM, //100
                  int fixed_card) // 0 = stop by alpha; > 0 = stop at fixed_card
{
  const int p = X.cols();
  
  if (stop_rule != 0 && stop_rule != 1)
    Rcpp::stop("fwd_selectT: stop_rule must be 0 (r2) or 1 (cvexp)");
  
  Eigen::VectorXi indnot = VectorXi::Constant(p, -2);
  double eigval = 0.0;
  double cur_cvexp = oldcvexp;
  double cur_r2 = 0.0;
  
  Eigen::MatrixXd K_rank;
  if (stop_rule == 1)
    K_rank = D;
  
  Eigen::MatrixXd Xw;
  Eigen::VectorXd uw;
  double u_norm2_0 = 0.0;
  if (stop_rule == 0) {
    Xw = X;
    uw = u;
    u_norm2_0 = u.squaredNorm();
    if (u_norm2_0 <= 0.0)
      Rcpp::stop("fwd_selectT: input u must have positive norm for stop_rule = 0");
  }
  
  int indmax = -1;
  double best_val = -1.0;
  
  for (int j = 0; j < p; j++) {
    double nor = X.col(j).squaredNorm();
    if (nor <= 0.0) {
      indnot(j) = -1;
      continue;
    }
    
    double val = 0.0;
    if (stop_rule == 0) {
      double uxj = uw.dot(Xw.col(j));
      val = (uxj * uxj) / (u_norm2_0 * nor);
    } else {
      val = X.col(j).dot(K_rank * X.col(j)) / nor;
    }
    
    if (val > best_val) {
      best_val = val;
      indmax = j;
    }
  }
  
  if (indmax < 0 || best_val <= 0.0) {
    Rcpp::warning("fwd_selectT: no admissible variables");
    cardt = 0;
    vexp = 0.0;
    cvexp = oldcvexp;
    r2 = 0.0;
    return true;
  }
  
  ind(0) = indmax;
  indnot(indmax) = indmax;
  cardt = 1;
  
  if (stop_rule == 0) {
    const Eigen::VectorXd xj = Xw.col(indmax);
    const double norj = xj.squaredNorm();
    if (norj > 0.0) {
      const double uxj = uw.dot(xj);
      cur_r2 += (uxj * uxj) / (u_norm2_0 * norj);
      uw -= xj * (uxj / norj);
      for (int k = 0; k < p; k++) {
        if (indnot(k) != -2) continue;
        const double proj = Xw.col(k).dot(xj) / norj;
        Xw.col(k) -= xj * proj;
      }
    }
    if (cur_r2 < 0.0) cur_r2 = 0.0;
    if (cur_r2 > 1.0) cur_r2 = 1.0;
  }
  
  Eigen::VectorXi indSorted(1);
  indSorted(0) = ind(0);
  
  // Single-variable case: Rayleigh quotient directly, no eigensolve needed.
  // cspcaTC for cardt = 1 would give a(0) = 1, eigval = x'Dx / x'x, scores = x.
  a(0) = 1.0; 
  Eigen::VectorXd x0 = X.col(ind(0));
  scores.col(comp_number) = x0;
  double x0norm2 = x0.squaredNorm();
  eigval = (x0norm2 > 0.0) ? (x0.dot(D * x0) / x0norm2) : 0.0;
  
  vexp = eigval;
  if (exact_cvexp && comp_number > 0)
    cur_cvexp = compute_cvexp_T(scores, comp_number + 1, D_orig, totvexp);
  else
    cur_cvexp = oldcvexp + eigval;
  
  // with fixed_card > 0 the selection stops at fixed_card variables
  // (alpha and mincard are not used); the caller guarantees fixed_card >= mincard
  if ((fixed_card > 0 && fixed_card <= 1) ||
      (fixed_card == 0 && stop_rule == 0 && cur_r2 >= alpha && mincard <= 1) ||
      (fixed_card == 0 && stop_rule == 1 && cur_cvexp >= alpha * maxcvexp &&
       mincard <= 1)) {
    cvexp = cur_cvexp;
    r2 = (stop_rule == 0) ? cur_r2 : compute_r2_subset_T(X, u, indSorted, cardt);
    // A single selected index is already in selection order.
    return false;
  }
  
  bool stopSelect = false;
  while (!stopSelect) {
    
    if (stop_rule == 1) {
      double ignored_vexp = 0.0;
      deflT_rank1(X.col(ind(cardt - 1)), K_rank, ignored_vexp);
    }
    
    indmax = -1;
    best_val = -1.0;
    
    for (int j = 0; j < p; j++) {
      if (indnot(j) != -2) continue;
      
      if (stop_rule == 0) {
        double nor = Xw.col(j).squaredNorm();
        if (nor <= 0.0) {
          indnot(j) = -1;
          continue;
        }
        double uxj = uw.dot(Xw.col(j));
        double pr2 = (uxj * uxj) / (u_norm2_0 * nor);
        if (pr2 > best_val) {
          best_val = pr2;
          indmax = j;
        }
      } else {
        double nor = X.col(j).squaredNorm();
        if (nor <= 0.0) {
          indnot(j) = -1;
          continue;
        }
        double rayq = X.col(j).dot(K_rank * X.col(j)) / nor;
        if (rayq > best_val) {
          best_val = rayq;
          indmax = j;
        }
      }
    }
    
    if (indmax < 0 || best_val <= 0.0) {
      stopSelect = true;
      break;
    }
    
    ind(cardt) = indmax;
    indnot(indmax) = indmax;
    cardt++;
    
    if (stop_rule == 0) {
      const Eigen::VectorXd xj = Xw.col(indmax);
      const double norj = xj.squaredNorm();
      if (norj > 0.0) {
        const double uxj = uw.dot(xj);
        cur_r2 += (uxj * uxj) / (u_norm2_0 * norj);
        uw -= xj * (uxj / norj);
        for (int k = 0; k < p; k++) {
          if (indnot(k) != -2) continue;
          const double proj = Xw.col(k).dot(xj) / norj;
          Xw.col(k) -= xj * proj;
        }
      }
      
      if (cur_r2 < 0.0) cur_r2 = 0.0;
      if (cur_r2 > 1.0) cur_r2 = 1.0;
      
      if (fixed_card > 0) {
        if (cardt >= fixed_card)
          stopSelect = true;
      } else if (cardt >= mincard && cur_r2 >= alpha)
        stopSelect = true;
      if (cardt == p)
        stopSelect = true;
      
    } else {
      indSorted = ind.head(cardt);
      std::sort(indSorted.data(), indSorted.data() + cardt);
      if (exact_cvexp && comp_number > 0) {
        
        bool singular_fit = false;
        cspcaTC(X, D, eigval, indSorted, cardt, a, scores, singular_fit,
                comp_number, PM, epsPM, maxiterPM);
        if (singular_fit)
          return true;
        
        cur_cvexp = compute_cvexp_T(scores, comp_number + 1, D_orig, totvexp);
        
      } else {
        cspcaTQ(X, D, eigval, indSorted, cardt, a,
                PM, epsPM, maxiterPM);
        cur_cvexp = oldcvexp + eigval;
      }
      
      vexp = eigval;
      
      if (fixed_card > 0) {
        if (cardt >= fixed_card)
          stopSelect = true;
      } else if (cardt >= mincard && cur_cvexp >= alpha * maxcvexp)
        stopSelect = true;
      if (cardt == p)
        stopSelect = true;
    }
  }
  
  indSorted = ind.head(cardt);
  std::sort(indSorted.data(), indSorted.data() + cardt);
  
  // Final weights and scores are always computed with cspcaTC().
  // During forward cvexp selection, cspcaTQ() is used only when scores are not needed.
  
  bool singular_fit = false;
  cspcaTC(X, D, eigval, indSorted, cardt, a, scores, singular_fit, comp_number,
          PM, epsPM, maxiterPM);
  if (singular_fit)
    return true;
  
  vexp = eigval;
  if (exact_cvexp && comp_number > 0)
    cur_cvexp = compute_cvexp_T(scores, comp_number + 1, D_orig, totvexp);
  else
    cur_cvexp = oldcvexp + eigval;
  
  cvexp = cur_cvexp;
  if (stop_rule == 0)
    r2 = cur_r2;
  else
    r2 = compute_r2_subset_T(X, u, indSorted, cardt);
  
  // Keep ind in selection order. Match the returned weights to that order;
  // all fits, scores and stopping calculations above retain their sorted basis.
  const Eigen::VectorXd sorted_weights = a.head(cardt);
  for (int i = 0; i < cardt; ++i) {
    const int pos = static_cast<int>(std::lower_bound(
      indSorted.data(), indSorted.data() + cardt, ind(i)) - indSorted.data());
    a(i) = sorted_weights(pos);
  }
  // with a fixed cardinality, failure means that fewer variables were found
  if (fixed_card > 0)
    return (cardt < fixed_card);
  return (stop_rule == 0) ? (r2 < alpha) : (cur_cvexp < alpha * maxcvexp);
}
