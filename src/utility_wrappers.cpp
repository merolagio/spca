#include <cmath>
#include <RcppEigen.h>

#include "support_tall.h"
// [[Rcpp::depends(RcppEigen)]]
using namespace Rcpp;
using namespace std;


//====================================================
// Scaling and centering data helpers
//====================================================

// replication of R base::scale no deep copy
// [[Rcpp::export]]
Eigen::MatrixXd scaleC(const Eigen::Map<Eigen::MatrixXd>& A,
                       bool center = true,
                       bool scale = true) {
  try {
    if (A.rows() == 0 || A.cols() == 0)
      Rcpp::stop("A must have at least one row and one column");
    
    if (!A.allFinite())
      Rcpp::stop("A must contain only finite values");
    
    Eigen::MatrixXd C = A;
    
    if (center)
      C.array().rowwise() -= C.colwise().mean().array();
    
    if (scale) {
      Eigen::VectorXd s = C.colwise().norm() / std::sqrt(A.rows() - 1);
      
      if ((s.array() <= 0.0).any())
        Rcpp::stop("at least one column has zero norm");
      
      C.array().rowwise() /= s.array().transpose();
    }
    
    return C;
  }
  catch (std::exception& ex) {
    Rcpp::stop("scaleC failed: " + std::string(ex.what()));
  }
  catch (...) {
    Rcpp::stop("scaleC failed: unknown C++ error");
  }
}




// centers and scales columns to L1 or L2 norm
// sig is a vector of +/- 1 for changing sign to columns
// [[Rcpp::export]]
Eigen::MatrixXd scaleColsC(const Eigen::Map<Eigen::MatrixXd>& A,
                           int normtype,
                           const Eigen::Map<Eigen::VectorXd>& sig) {
  try {
    if (A.rows() == 0 || A.cols() == 0)
      Rcpp::stop("A must have at least one row and one column");
    
    if (!A.allFinite() || !sig.allFinite())
      Rcpp::stop("A and sig must contain only finite values");
    
    if (A.cols() != sig.size())
      Rcpp::stop("matrix A must have the same number of columns as length of sig");
    
    if ((normtype != 1) && (normtype != 2))
      Rcpp::stop("normtype must be 1 or 2");
    
    for (int i = 0; i < sig.size(); i++) {
      if ((std::abs(sig(i) - 1.0) > 1e-8) &&
          (std::abs(sig(i) + 1.0) > 1e-8))
        Rcpp::stop("The elements of vector sig must be 1 or -1");
    }
    
    Eigen::MatrixXd M = A; // copy is required
    
    if (normtype == 2) {
      const Eigen::VectorXd l2 = A.colwise().norm();
      
      if ((l2.array() <= 0.0).any())
        Rcpp::stop("at least one column has zero L2 norm");
      
      M.array().rowwise() /= (l2.array() * sig.array()).transpose();
    } else {
      const Eigen::VectorXd l1 = A.array().abs().colwise().sum().matrix();
      
      if ((l1.array() <= 0.0).any())
        Rcpp::stop("at least one column has zero L1 norm");
      
      M.array().rowwise() /= (l1.array() * sig.array()).transpose();
    }
    
    return M;
  }
  catch (std::exception& ex) {
    Rcpp::stop("scaleColsC failed: " + std::string(ex.what()));
  }
  catch (...) {
    Rcpp::stop("scaleColsC failed: unknown C++ error");
  }
}


//====================================================
// Deflation and explained-variance helpers
//====================================================

// computes exact vexp using weights A and cov S
//exported wrapper for internal makeVexpSC
// [[Rcpp::export]]
List make_vexpSC(const Eigen::Map<Eigen::MatrixXd>& A,
                 const Eigen::Map<Eigen::MatrixXd>& S) {
  try {
    return makeVexpSC(A, S);
  }
  catch (std::exception& ex) {
    Rcpp::stop("make_vexpSC failed: " + std::string(ex.what()));
  }
  catch (...) {
    Rcpp::stop("make_vexpSC failed: unknown C++ error");
  }
}
/////////////////////////////////////////////////////////
// computes correlation matrix
// [[Rcpp::export]]
Eigen::MatrixXd corC(const Eigen::Map<Eigen::MatrixXd>& X,
                     bool center = true,
                     bool scale = true) {
  try {
    const Eigen::Index n = X.rows(), p = X.cols();
    if (n < 2 || p == 0)
      Rcpp::stop("X must have at least two rows and one column");
    if (!X.allFinite())
      Rcpp::stop("X must contain only finite values");

    // Accumulate one triangle, centering at most 512 rows at a time.
    Eigen::MatrixXd S = Eigen::MatrixXd::Zero(p, p);
    if (center) {
      const Eigen::Index rows = 512;
      Eigen::RowVectorXd mu = X.colwise().mean();
      // Keep constant columns exactly zero after centering, even if the
      // computed mean differs from the repeated value by rounding.
      for (Eigen::Index j = 0; j < p; ++j) {
        if ((X.col(j).array() == X(0, j)).all()) mu(j) = X(0, j);
      }
      Eigen::MatrixXd B(std::min(rows, n), p);
      for (Eigen::Index i = 0; i < n; i += rows) {
        const Eigen::Index size = std::min(rows, n - i);
        B.topRows(size) = X.middleRows(i, size).rowwise() - mu;
        S.selfadjointView<Eigen::Lower>().rankUpdate(B.topRows(size).transpose());
      }
    } else {
      S.selfadjointView<Eigen::Lower>().rankUpdate(X.transpose());
    }
    S.triangularView<Eigen::StrictlyUpper>() = S.transpose();
    S /= static_cast<double>(n - 1);
    if (!S.allFinite())
      Rcpp::stop("Non-finite cross-products");
    if (scale) {
      if ((S.diagonal().array() <= 0.0).any())
        Rcpp::stop("At least one column has zero norm after preprocessing");
      const Eigen::ArrayXd sd = S.diagonal().array().sqrt();
      S.array().rowwise() /= sd.transpose();
      S.array().colwise() /= sd;
      S.diagonal().setOnes();
    }
    return S;
  }
  catch (std::exception& ex) {
    Rcpp::stop("corC failed: " + std::string(ex.what()));
  }
  catch (...) {
    Rcpp::stop("corC failed: unknown C++ error");
  }
}

//////////////////////////////////////////////////////////
// transforms a variance matrix to correlation matrix
// [[Rcpp::export]]
Eigen::MatrixXd var2corC(const Eigen::Map<Eigen::MatrixXd>& S) {
  try {
    if (S.rows() != S.cols())
      Rcpp::stop("S must be square");
    
    if (!S.allFinite())
      Rcpp::stop("S must contain only finite values");
    
    Eigen::ArrayXd sd = S.diagonal().array();
    
    if ((sd <= 0.0).any())
      Rcpp::stop("S must have positive diagonal entries");
    
    sd = sd.sqrt();
    
    Eigen::ArrayXXd M = S.array();
    M.rowwise() /= sd.transpose();
    M.colwise() /= sd;
    
    if (!M.allFinite())
      Rcpp::stop("non-finite values produced");
    
    return M.matrix();
  }
  catch (std::exception& ex) {
    Rcpp::stop("var2corC failed: " + std::string(ex.what()));
  }
  catch (...) {
    Rcpp::stop("var2corC failed: unknown C++ error");
  }
}

//computes efficiently scores from sparse weight matrix

// [[Rcpp::export]]
Eigen::MatrixXd make_scoresC(const Eigen::Map<Eigen::MatrixXd>& X,
                                  const Eigen::Map<Eigen::MatrixXd>& A) {
  try {
    if (X.cols() != A.rows())
      Rcpp::stop("X columns must match A rows");
    
    if (!X.allFinite())
      Rcpp::stop("X must contain only finite values");
    
    if (!A.allFinite())
      Rcpp::stop("A must contain only finite values");
    
    const int n = X.rows();
    const int r = A.cols();
    
    Eigen::MatrixXd T = Eigen::MatrixXd::Zero(n, r);
    
    for (int j = 0; j < r; j++) {
      for (int k = 0; k < A.rows(); k++) {
        if (A(k, j) != 0.0)
          T.col(j).noalias() += X.col(k) * A(k, j);
      }
    }
    
    return T;
  }
  catch (std::exception& ex) {
    Rcpp::stop("makeScoresSparseC failed: " + std::string(ex.what()));
  }
  catch (...) {
    Rcpp::stop("makeScoresSparseC failed: unknown C++ error");
  }
}



// Computes the correlation between sPCs (using weights A and cov  S).
// Returns a ncomps x ncomps matrix.
// [[Rcpp::export]]
Eigen::MatrixXd makeCorCompC(const Eigen::Map<Eigen::MatrixXd>& A,
                             const Eigen::Map<Eigen::MatrixXd>& S,
                             int ncomps = 0) {
  try {
    if (A.rows() == 0 || A.cols() == 0)
      Rcpp::stop("A must have at least one row and one column");
    
    if (S.rows() != S.cols())
      Rcpp::stop("S must be square");
    
    if (A.rows() != S.rows())
      Rcpp::stop("A and S have incompatible dimensions");
    
    if (!A.allFinite() || !S.allFinite())
      Rcpp::stop("A and S must contain only finite values");
    
    if (ncomps == 0 || ncomps > A.cols())
      ncomps = A.cols();
    
    if (ncomps < 2)
      Rcpp::stop("ncomps must be > 1");
    
    if (ncomps < 0)
      Rcpp::stop("ncomps must be non-negative");
    
    const Eigen::MatrixXd Ad = A.leftCols(ncomps);
    
    Eigen::MatrixXd SA(S.rows(), ncomps);
    SA.noalias() = S * Ad;
    
    Eigen::MatrixXd C(ncomps, ncomps);
    C.noalias() = Ad.transpose() * SA;
    
    Eigen::ArrayXd v = C.diagonal().array();
    
    if ((!v.isFinite()).any())
      Rcpp::stop("component variances are non-finite");
    
    if ((v <= 0.0).any())
      Rcpp::stop("component variances must be positive");
    
    Eigen::ArrayXd s = v.sqrt();
    
    C.array().rowwise() /= s.transpose();
    C.array().colwise() /= s;
    
    if (!C.allFinite())
      Rcpp::stop("non-finite correlations produced");
    
    return C;
  }
  catch (std::exception& ex) {
    Rcpp::stop("makeCorCompC failed: " + std::string(ex.what()));
  }
  catch (...) {
    Rcpp::stop("makeCorCompC failed: unknown C++ error");
  }
}

//returns matrix of correlations between components T
// [[Rcpp::export]]
Eigen::MatrixXd makeCorScoresC(const Eigen::Map<Eigen::MatrixXd>& T,
                               int ncomps = 0) {
  try {
    if (ncomps < 0)
      Rcpp::stop("ncomps must be non-negative");
    
    if ((ncomps > T.cols()) || (ncomps == 0))
      ncomps = T.cols();
    
    if (ncomps < 2)
      Rcpp::stop("makeCorScoresC: more than one score is needed");
    
    Eigen::MatrixXd C(ncomps, ncomps);
    C = T.leftCols(ncomps).transpose() * T.leftCols(ncomps);
    
    if ((!C.diagonal().array().isFinite()).any() ||
        (C.diagonal().array() <= 1e-14).any())
      Rcpp::stop("makeCorScoresC: at least one score column has zero or non-finite norm");
    
    Eigen::ArrayXd s = C.diagonal().array().sqrt();
    C.array().rowwise() /= s.transpose();
    C.array().colwise() /= s;
    
    return C;
  }
  catch (std::exception& ex) {
    Rcpp::stop("makeCorScoresC failed: " + std::string(ex.what()));
  }
  catch (...) {
    Rcpp::stop("makeCorScoresC failed: unknown C++ error");
  }
}


// //' Check selected matrix entries for symmetry
// //'
// //' Compares M[i, j] with M[j, i] for every combination of indices
// //' in ind1 and ind2, stopping at the first mismatch.
// //'
// //' @param M A numeric matrix containing finite values.
// //' @param ind1,ind2 Integer vectors of one-based indices.
// //' @param tol Non-negative tolerance. Each comparison uses
// //'   tol * max(1, abs(M[i, j]), abs(M[j, i])).
// //' @return FALSE for a non-square matrix or a detected mismatch;
// //'   otherwise TRUE. Invalid indices raise an error.
// //' @details The R wrapper validates matrix values and tolerance.
// //'   TRUE establishes symmetry only for the entries checked.
// [[Rcpp::export]]
bool isSymmetricC(
    const Rcpp::NumericMatrix& M,
    const Rcpp::IntegerVector& ind1,
    const Rcpp::IntegerVector& ind2,
    double tol = 1e-12) {
  
  const int p = M.nrow();
  
  for (int i : ind1) {
    if (i == NA_INTEGER || i < 1 || i > p)
      throw std::out_of_range("ind1 contains an invalid index.");
  }
  
  for (int j : ind2) {
    if (j == NA_INTEGER || j < 1 || j > p)
      throw std::out_of_range("ind2 contains an invalid index.");
  }
  
  if (M.ncol() != p)
    return false;
  
  for (int j : ind2) {
    for (int i : ind1) {
      if (i == j)
        continue;
      
      const double a = M(i - 1, j - 1);
      const double b = M(j - 1, i - 1);
      const double scale =
        std::max(1.0, std::max(std::abs(a), std::abs(b)));
      
      if (std::abs(a - b) > tol * scale)
        return false;
    }
  }
  
  return true;
}


