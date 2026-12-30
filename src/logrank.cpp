// Log-rank test and Monte Carlo simulation of a two-arm survival trial.
#include <Rcpp.h>
#include <algorithm>
#include <cmath>
#include <cstdint>
#include <random>
#include <vector>

struct Obs {
  double time;
  int event;
  int treat;
};

static bool by_time(const Obs& a, const Obs& b) {
  return a.time < b.time;
}

// Uniform number in the open interval (0, 1)
static double unif(std::mt19937_64& gen) {
  return (static_cast<double>(gen() >> 11) + 0.5) / 9007199254740992.0;
}

// Real number rounded up with probability equal to its fraction, else down
static int random_round(double x, std::mt19937_64& gen) {
  double lower = std::floor(x);
  return static_cast<int>(lower) + (unif(gen) < x - lower ? 1 : 0);
}

// Log-rank statistic: expected minus observed events of the treatment arm
// divided by the hypergeometric standard deviation, so that a positive value
// favors the treatment. The observations are sorted by time in place.
static double logrank_stat(std::vector<Obs>& x) {
  std::sort(x.begin(), x.end(), by_time);
  double at_risk = static_cast<double>(x.size());
  double at_risk_t = 0.0;
  for (std::size_t i = 0; i < x.size(); i++) at_risk_t += x[i].treat;
  double score = 0.0;
  double variance = 0.0;
  std::size_t i = 0;
  while (i < x.size()) {
    double d = 0.0;
    double d_t = 0.0;
    double m = 0.0;
    double m_t = 0.0;
    double now = x[i].time;
    // All observations with the same time (events and censored)
    while (i < x.size() && x[i].time == now) {
      m += 1.0;
      m_t += x[i].treat;
      d += x[i].event;
      d_t += x[i].event * x[i].treat;
      i++;
    }
    if (d > 0.0) {
      double p = at_risk_t / at_risk;
      score += d * p - d_t;
      if (at_risk > 1.0) {
        variance += d * p * (1.0 - p) * (at_risk - d) / (at_risk - 1.0);
      }
    }
    at_risk -= m;
    at_risk_t -= m_t;
  }
  return variance > 0.0 ? score / std::sqrt(variance) : 0.0;
}

// [[Rcpp::export(name = ".logrank_cpp")]]
double logrank_cpp(Rcpp::NumericVector time, Rcpp::IntegerVector event,
                   Rcpp::IntegerVector treat) {
  std::vector<Obs> x(time.size());
  for (R_xlen_t i = 0; i < time.size(); i++) {
    x[i].time = time[i];
    x[i].event = event[i];
    x[i].treat = treat[i];
  }
  return logrank_stat(x);
}

// [[Rcpp::export(name = ".sim_logrank_cpp")]]
Rcpp::NumericVector sim_logrank_cpp(int n_sim, double seed, double n_t,
                                    double n_c, double hazard_c, double HR,
                                    double shape, double gamma,
                                    Rcpp::NumericVector start,
                                    Rcpp::NumericVector size, double a_K,
                                    double f, double z_crit, bool by_events,
                                    double target, double effect_delay,
                                    bool statistic) {
  std::mt19937_64 gen(static_cast<std::uint64_t>(seed));
  int K = start.size();
  // Cumulative proportion of the patients at the end of each interval
  std::vector<double> cum(K);
  double total = 0.0;
  for (int k = 0; k < K; k++) {
    total += size[k];
    cum[k] = total;
  }
  // Cumulative control hazard at the time the treatment effect starts
  double H_delay = std::pow(hazard_c * effect_delay, shape);
  double sum_z = 0.0;
  double sum_z2 = 0.0;
  double sum_events = 0.0;
  double sum_time = 0.0;
  double rejections = 0.0;
  // Statistics of the single trials, kept on request
  Rcpp::NumericVector all_z(statistic ? n_sim : 0);
  std::vector<double> entry, surv, drop, event_calendar;
  std::vector<int> arm;
  std::vector<Obs> x;
  for (int s = 0; s < n_sim; s++) {
    if (s % 1000 == 0) Rcpp::checkUserInterrupt();
    int size_t_arm = random_round(n_t, gen);
    int size_c_arm = random_round(n_c, gen);
    int n = size_t_arm + size_c_arm;
    entry.resize(n);
    surv.resize(n);
    drop.resize(n);
    arm.resize(n);
    event_calendar.clear();
    for (int i = 0; i < n; i++) {
      arm[i] = i < size_t_arm ? 1 : 0;
      // Entry time from the piecewise uniform distribution
      double u = unif(gen) * total;
      int k = 0;
      while (k < K - 1 && u > cum[k]) k++;
      double before = k > 0 ? cum[k - 1] : 0.0;
      double end = k < K - 1 ? start[k + 1] : a_K;
      entry[i] = start[k] + (u - before) / size[k] * (end - start[k]);
      // Survival time by inversion of the cumulative hazard
      double H = -std::log(unif(gen));
      if (arm[i] == 1 && H > H_delay) H = H_delay + (H - H_delay) / HR;
      surv[i] = (shape == 1.0 ? H : std::pow(H, 1.0 / shape)) / hazard_c;
      drop[i] = gamma > 0.0 ? -std::log(unif(gen)) / gamma : R_PosInf;
      if (by_events && surv[i] <= drop[i]) {
        event_calendar.push_back(entry[i] + surv[i]);
      }
    }
    // Calendar time of the analysis
    double analysis = a_K + f;
    if (by_events && !event_calendar.empty()) {
      int goal = std::max(1, random_round(target, gen));
      int m = static_cast<int>(event_calendar.size());
      if (goal > m) goal = m;
      std::nth_element(event_calendar.begin(),
                       event_calendar.begin() + (goal - 1),
                       event_calendar.end());
      analysis = event_calendar[goal - 1];
    }
    x.clear();
    double events = 0.0;
    for (int i = 0; i < n; i++) {
      double follow = analysis - entry[i];
      if (follow <= 0.0) continue;
      Obs o;
      // The calendar comparison keeps the event that defines the analysis
      bool seen = surv[i] <= drop[i] && entry[i] + surv[i] <= analysis;
      o.event = seen ? 1 : 0;
      o.time = seen ? surv[i] : std::min(drop[i], follow);
      o.treat = arm[i];
      events += o.event;
      x.push_back(o);
    }
    double z = logrank_stat(x);
    sum_z += z;
    sum_z2 += z * z;
    sum_events += events;
    sum_time += analysis;
    if (z > z_crit) rejections += 1.0;
    if (statistic) all_z[s] = z;
  }
  double mean_z = sum_z / n_sim;
  Rcpp::NumericVector out = Rcpp::NumericVector::create(
    Rcpp::Named("reject") = rejections / n_sim,
    Rcpp::Named("events") = sum_events / n_sim,
    Rcpp::Named("time") = sum_time / n_sim,
    Rcpp::Named("mean_z") = mean_z,
    Rcpp::Named("var_z") = sum_z2 / n_sim - mean_z * mean_z);
  if (statistic) out.attr("statistic") = all_z;
  return out;
}
