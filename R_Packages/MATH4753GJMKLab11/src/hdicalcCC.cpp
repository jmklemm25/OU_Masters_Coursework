#include <Rcpp.h>
#include <cmath>
#include <string>

using namespace Rcpp;

// Helper function that allows for fallback to R's do.call when stem isn't in listed stem
// Using pure C++ when I can do maximize execution speed
double call_r_dist(const std::string& fn_prefix, const std::string& stem, double val, const std::string& val_name, List args) {
  std::string fn_name = fn_prefix + stem;
  Function fn(fn_name);

  List call_args;
  call_args[val_name] = val;

  CharacterVector names = args.names();
  for (int i = 0; i < args.size(); ++i) {
    std::string name = as<std::string>(names[i]);
    call_args[name] = args[i];
  }

  Function do_call("do.call");
  return as<double>(do_call(fn, call_args));
}

// Evaluator for dstem(x)
// Each chain in the if else is a different stem and its arguments with fallback defaults
double eval_d(const std::string& stem, double x, List args) {
  if (stem == "norm") {
    double mean = args.containsElementNamed("mean") ? as<double>(args["mean"]) : 0.0;
    double sd   = args.containsElementNamed("sd")   ? as<double>(args["sd"])   : 1.0;
    return R::dnorm(x, mean, sd, 0);
  } else if (stem == "beta") {
    double shape1 = as<double>(args["shape1"]);
    double shape2 = as<double>(args["shape2"]);
    return R::dbeta(x, shape1, shape2, 0);
  } else if (stem == "gamma") {
    double shape = as<double>(args["shape"]);
    double scale = args.containsElementNamed("scale") ? as<double>(args["scale"]) : 1.0 / as<double>(args["rate"]);
    return R::dgamma(x, shape, scale, 0);
  } else if (stem == "t") {
    double df = as<double>(args["df"]);
    return R::dt(x, df, 0);
  } else if (stem == "chisq") {
    double df = as<double>(args["df"]);
    return R::dchisq(x, df, 0);
  } else if (stem == "cauchy") {
    double location = args.containsElementNamed("location") ? as<double>(args["location"]) : 0.0;
    double scale    = args.containsElementNamed("scale")    ? as<double>(args["scale"])    : 1.0;
    return R::dcauchy(x, location, scale, 0);
  } else if (stem == "weibull") {
    double shape = as<double>(args["shape"]);
    double scale = args.containsElementNamed("scale") ? as<double>(args["scale"]) : 1.0;
    return R::dweibull(x, shape, scale, 0);
  } else if (stem == "lnorm") {
    double meanlog = args.containsElementNamed("meanlog") ? as<double>(args["meanlog"]) : 0.0;
    double sdlog   = args.containsElementNamed("sdlog")   ? as<double>(args["sdlog"])   : 1.0;
    return R::dlnorm(x, meanlog, sdlog, 0);
  } else if (stem == "f") {
    double df1 = as<double>(args["df1"]);
    double df2 = as<double>(args["df2"]);
    return R::df(x, df1, df2, 0);
  } else if (stem == "exp") {
    double rate = args.containsElementNamed("rate") ? as<double>(args["rate"]) : 1.0;
    return R::dexp(x, 1.0 / rate, 0);
  }

  // Fallback for custom or unlisted stems
  return call_r_dist("d", stem, x, "x", args);
}

// Evaluator for qstem(p)
// Each chain in the if else is a different stem and its arguments with fallback defaults
double eval_q(const std::string& stem, double p, List args) {
  if (stem == "norm") {
    double mean = args.containsElementNamed("mean") ? as<double>(args["mean"]) : 0.0;
    double sd   = args.containsElementNamed("sd")   ? as<double>(args["sd"])   : 1.0;
    return R::qnorm(p, mean, sd, 1, 0);
  } else if (stem == "beta") {
    double shape1 = as<double>(args["shape1"]);
    double shape2 = as<double>(args["shape2"]);
    return R::qbeta(p, shape1, shape2, 1, 0);
  } else if (stem == "gamma") {
    double shape = as<double>(args["shape"]);
    double scale = args.containsElementNamed("scale") ? as<double>(args["scale"]) : 1.0 / as<double>(args["rate"]);
    return R::qgamma(p, shape, scale, 1, 0);
  } else if (stem == "t") {
    double df = as<double>(args["df"]);
    return R::qt(p, df, 1, 0);
  } else if (stem == "chisq") {
    double df = as<double>(args["df"]);
    return R::qchisq(p, df, 1, 0);
  } else if (stem == "cauchy") {
    double location = args.containsElementNamed("location") ? as<double>(args["location"]) : 0.0;
    double scale    = args.containsElementNamed("scale")    ? as<double>(args["scale"])    : 1.0;
    return R::qcauchy(p, location, scale, 1, 0);
  } else if (stem == "weibull") {
    double shape = as<double>(args["shape"]);
    double scale = args.containsElementNamed("scale") ? as<double>(args["scale"]) : 1.0;
    return R::qweibull(p, shape, scale, 1, 0);
  } else if (stem == "lnorm") {
    double meanlog = args.containsElementNamed("meanlog") ? as<double>(args["meanlog"]) : 0.0;
    double sdlog   = args.containsElementNamed("sdlog")   ? as<double>(args["sdlog"])   : 1.0;
    return R::qlnorm(p, meanlog, sdlog, 1, 0);
  } else if (stem == "f") {
    double df1 = as<double>(args["df1"]);
    double df2 = as<double>(args["df2"]);
    return R::qf(p, df1, df2, 1, 0);
  } else if (stem == "exp") {
    double rate = args.containsElementNamed("rate") ? as<double>(args["rate"]) : 1.0;
    return R::qexp(p, 1.0 / rate, 1, 0);
  }

  // Fallback for custom or unlisted stems
  return call_r_dist("q", stem, p, "p", args);
}

// Density Difference Function: d(q(x)) - d(q(1 - (alpha - x)))
// Essentially the same as the dendiff function
double dendiff_cpp(double x, double alpha, const std::string& stem, List args) {
  double a2 = alpha - x;

  double qa1 = eval_q(stem, x, args);
  double qa2 = eval_q(stem, 1.0 - a2, args);

  double da1 = eval_d(stem, qa1, args);
  double da2 = eval_d(stem, qa2, args);

  return da1 - da2;
}

// Root solving with the bisection method
// Adapted from the canvas help page
double bisection_root_cpp(double lower, double upper, double alpha, const std::string& stem, List args, double tol = 1e-15, int max_iter = 100) {
  double f_lower = dendiff_cpp(lower, alpha, stem, args);
  double f_upper = dendiff_cpp(upper, alpha, stem, args);

  if (f_lower * f_upper > 0.0) {
    return alpha / 2.0;
  }

  double mid = lower;
  for (int i = 0; i < max_iter; ++i) {
    mid = (lower + upper) / 2.0;

    if ((upper - lower) / 2.0 < tol) {
      return mid;
    }

    double f_mid = dendiff_cpp(mid, alpha, stem, args);

    if ((f_mid > 0 && f_lower > 0) || (f_mid < 0 && f_lower < 0)) {
      lower = mid;
      f_lower = f_mid;
    } else {
      upper = mid;
      f_upper = f_mid;
    }
  }
  return mid;
}

// Main exported function to R
 // [[Rcpp::export]]
 List hdicalc_cpp(std::string stem = "norm", List args = R_NilValue, double alpha = 0.05) {
   List d_args;

   if (args.isNULL()) {
     if (stem == "norm") {
       d_args = List::create(_["mean"] = 10.0, _["sd"] = 5.0);
     } else if (stem == "beta") {
       d_args = List::create(_["shape1"] = 3.0, _["shape2"] = 10.0);
     } else if (stem == "gamma") {
       d_args = List::create(_["shape"] = 2.0, _["rate"] = 1.0);
     } else {
       d_args = List::create();
     }
   } else {
     d_args = clone(args);
   }

   double alpha1 = bisection_root_cpp(0.0, alpha, alpha, stem, d_args);
   double alpha2 = alpha - alpha1;

   double hdi_lower = eval_q(stem, alpha1, d_args);
   double hdi_upper = eval_q(stem, 1.0 - alpha2, d_args);
   NumericVector hdi = NumericVector::create(hdi_lower, hdi_upper);

   double eti_lower = eval_q(stem, alpha / 2.0, d_args);
   double eti_upper = eval_q(stem, 1.0 - (alpha / 2.0), d_args);
   NumericVector eti = NumericVector::create(eti_lower, eti_upper);

   return List::create(
     _["alpha"]  = alpha,
     _["alpha1"] = alpha1,
     _["alpha2"] = alpha2,
     _["HDI"]    = hdi,
     _["RHDI"]   = hdi[1] - hdi[0],
                               _["ETI"]    = eti,
                               _["RETI"]   = eti[1] - eti[0]
   );
 }
