// flood2d.cpp - terrain routing and a 2D rain-on-grid flood solver, compiled by Rcpp::sourceCpp() in 09_flood.R
// Solver: local inertial form of the shallow water equations (Bates et al. 2010, J. Hydrology 387;
// the scheme behind LISFLOOD-FP) with semi-implicit Manning friction, a Froude limit and a volume limiter.
// [[Rcpp::plugins(openmp)]]
#include <Rcpp.h>
#include <queue>
#include <vector>
#include <cmath>
#include <algorithm>
#include <cstdint>
#include <cstring>
#if defined(__SSE2__)
#include <xmmintrin.h>
#define FAST_FLOAT _mm_setcsr(_mm_getcsr() | 0x8040)   // treat vanishingly small numbers as zero
#else
#define FAST_FLOAT
#endif
using namespace Rcpp;
typedef std::pair<float,int> P;

// Priority-flood from the grid edge: every cell gets a downstream neighbour, so no cell is left undrained.
// Four neighbours only, because the solver moves water through cell faces, not corners.
// Returns the downstream index (0-based, -1 at the edge), the processing order and the upstream area in cells.
// [[Rcpp::export]]
List route_dem(NumericVector z, int nr, int nc) {
  int n = nr * nc; std::vector<char> done(n, 0); std::vector<int> ord; ord.reserve(n);
  IntegerVector dn(n, -1); std::priority_queue<P, std::vector<P>, std::greater<P> > q;
  int dr[8] = {-1,1,0,0,-1,-1,1,1}, dc[8] = {0,0,-1,1,-1,1,-1,1};
  for (int i = 0; i < n; i++) { int r = i / nc, c = i % nc; if (ISNAN(z[i])) { done[i] = 1; continue; }
    bool e = r == 0 || c == 0 || r == nr-1 || c == nc-1;
    if (!e) for (int k = 0; k < 8; k++) if (ISNAN(z[(r+dr[k])*nc + c+dc[k]])) e = true;
    if (e) { q.push(P(z[i], i)); done[i] = 1; } }
  while (!q.empty()) { P t = q.top(); q.pop(); int i = t.second, r = i / nc, c = i % nc; ord.push_back(i);
    for (int k = 0; k < 4; k++) { int a = r+dr[k], b = c+dc[k]; if (a < 0 || b < 0 || a >= nr || b >= nc) continue;
      int j = a*nc + b; if (done[j]) continue; done[j] = 1; dn[j] = i; q.push(P(std::max((float)z[j], t.first), j)); } }
  NumericVector acc(n, 0.0); for (int i : ord) acc[i] = 1;
  for (int m = (int)ord.size()-1; m >= 0; m--) { int i = ord[m]; if (dn[i] >= 0) acc[dn[i]] += acc[i]; }
  return List::create(_["down"] = dn, _["order"] = IntegerVector(ord.begin(), ord.end()), _["acc"] = acc);
}
// Cells that drain through `outlet` (0-based)
// [[Rcpp::export]]
LogicalVector upstream_of(IntegerVector down, IntegerVector order, int outlet) {
  LogicalVector in(down.size(), false); in[outlet] = true;
  for (int i : order) if (down[i] >= 0 && in[down[i]]) in[i] = true;
  return in;
}
// Lower the bed so that it never rises downstream along drainage lines (opens culverts and bridges), then cut the channel.
// Also returns height above the nearest drainage cell (HAND).
// [[Rcpp::export]]
List carve(NumericVector z, IntegerVector down, IntegerVector order, NumericVector acc, NumericVector chan_depth, double acc_min) {
  NumericVector b = clone(z), hand(z.size(), NA_REAL); int m = order.size();
  for (int k = m-1; k >= 0; k--) { int i = order[k], j = down[i]; if (j >= 0 && acc[i] >= acc_min && b[j] > b[i]) b[j] = b[i]; }
  for (int k = 0; k < m; k++) { int i = order[k]; b[i] -= chan_depth[i]; }
  for (int k = m-1; k >= 0; k--) { int i = order[k], j = down[i]; if (j >= 0 && acc[i] >= acc_min && b[j] > b[i]) b[j] = b[i]; }
  std::vector<double> base(z.size(), NA_REAL);
  for (int k = 0; k < m; k++) { int i = order[k]; base[i] = (acc[i] >= acc_min || down[i] < 0) ? b[i] + chan_depth[i] : base[down[i]]; hand[i] = std::max(0.0, z[i] - base[i]); }
  return List::create(_["bed"] = b, _["hand"] = hand);
}
static inline float cbrt_f(float x) { int32_t i; std::memcpy(&i, &x, 4); i = (int32_t)(0.33333333f*(float)i) + 709921077; float y; std::memcpy(&y, &i, 4);
  y = y*0.66666667f + x/(3.f*y*y); return y*0.66666667f + x/(3.f*y*y); }
#define MX(a,b) ((a) > (b) ? (a) : (b))
#define MN(a,b) ((a) < (b) ? (a) : (b))
static inline float MX0(float a) { return a > 0.f ? a : 0.f; }
// The solver. rain: net rain depth (m) per time block (rows) and surface class (columns).
// [[Rcpp::export]]
List flood2d(NumericVector bed, NumericVector mann, IntegerVector cls, NumericMatrix rain, double block_s, double t_end,
             int nr, int nc, double dx, int outlet, IntegerMatrix sections) {
  const float g = 9.81f, eps = 0.001f; int n = nr*nc; std::vector<float> z(n), h(n,0.f), qx(n,0.f), qy(n,0.f), hm(n,0.f), dv(n,0.f), nn(n,0.01f), sc(n,1.f);
  std::vector<char> on(n); for (int i = 0; i < n; i++) { on[i] = !ISNAN(bed[i]) && cls[i] >= 0; z[i] = on[i] ? bed[i] - 2000. : 1e6f; if (on[i]) nn[i] = mann[i]*mann[i]; }
  std::vector<int> c0(nr, nc), c1(nr, -1); for (int i = 0; i < n; i++) if (on[i]) { int r = i/nc, c = i%nc; c0[r] = std::min(c0[r], c); c1[r] = std::max(c1[r], c); }
  int ns = sections.nrow(); NumericVector qp(ns), tp(ns); double t = 0, vin = 0, vout = 0; int steps = 0; const float DX = dx;
  #pragma omp parallel
  { FAST_FLOAT; }
  while (t < t_end) {
    float hmax = 0.05f;
    #pragma omp parallel for reduction(max:hmax) schedule(static)
    for (int i = 0; i < n; i++) if (h[i] > hmax) hmax = h[i];
    float dt = std::min(10.0, std::min(0.7 * dx / std::sqrt(g*hmax), t_end - t + 1e-3));
    int b = (int)(t / block_s); if (b < rain.nrow()) { std::vector<float> add(rain.ncol()); for (int k = 0; k < rain.ncol(); k++) add[k] = rain(b,k)*dt/block_s;
      double s = 0;
      #pragma omp parallel for reduction(+:s) schedule(static)
      for (int i = 0; i < n; i++) if (on[i]) { h[i] += add[cls[i]]; s += add[cls[i]]; } vin += s; }
    // fluxes: qx[i] through the east face, qy[i] through the south face (m2/s). Cells outside the catchment have a very high bed.
    #pragma omp parallel for schedule(dynamic, 16)
    for (int r = 0; r < nr; r++) for (int d = 0; d < 2; d++) { if (d && r+1 >= nr) continue; int o = d ? nc : 1, a = c0[r], e = std::min(c1[r], d ? nc-1 : nc-2);
      const float *Z = &z[(size_t)r*nc], *H = &h[(size_t)r*nc], *N = &nn[(size_t)r*nc]; float *Q = d ? &qy[(size_t)r*nc] : &qx[(size_t)r*nc];
      #pragma GCC ivdep
      for (int c = a; c <= e; c++) { float yi = Z[c]+H[c], yj = Z[c+o]+H[c+o], hf = MX(yi,yj) - MX(Z[c],Z[c+o]), hs = MX(hf, eps);
        float n2 = 0.5f*(N[c]+N[c+o]), h73 = hs*hs*cbrt_f(hs), q = Q[c], aq = std::fabs(q);
        q = (q - g*hs*dt*(yj-yi)/DX) / (1.f + g*dt*n2*aq/h73);
        float lim = 0.9f*hs*std::sqrt(g*hs); q = MX(-lim, MN(lim, q)); Q[c] = hf < eps ? 0.f : q; } }
    // never take more water out of a cell than it holds
    #pragma omp parallel for schedule(static)
    for (int r = 0; r < nr; r++) for (int c = c0[r]; c <= c1[r]; c++) { int i = r*nc + c; if (!on[i]) continue;
      float o = MX0(qx[i]) + MX0(qy[i]) + (c ? MX0(-qx[i-1]) : 0.f) + (r ? MX0(-qy[i-nc]) : 0.f);
      float v = h[i]*DX/dt; sc[i] = o > v ? v/o : 1.f; }
    #pragma omp parallel for schedule(static)
    for (int r = 0; r < nr; r++) for (int c = c0[r]; c <= c1[r]; c++) { int i = r*nc + c; if (!on[i]) continue;
      if (c+1 < nc && on[i+1]) qx[i] *= qx[i] > 0 ? sc[i] : sc[i+1]; if (r+1 < nr && on[i+nc]) qy[i] *= qy[i] > 0 ? sc[i] : sc[i+nc]; }
    #pragma omp parallel for schedule(static)
    for (int r = 0; r < nr; r++) for (int c = c0[r]; c <= c1[r]; c++) { int i = r*nc + c; if (!on[i]) continue;
      float w = c ? qx[i-1] : 0.f, nq = r ? qy[i-nc] : 0.f; h[i] = MX0( h[i] + (w - qx[i] + nq - qy[i])*dt/DX);
      if (h[i] > hm[i]) hm[i] = h[i];
      if (h[i] > 0.05f) { float a = 0.5f*(w+qx[i]), e = 0.5f*(nq+qy[i]), m = std::sqrt(a*a+e*e); if (m > dv[i]) dv[i] = m; } }
    vout += h[outlet]; h[outlet] = 0.f;                                  // free outfall at the catchment outlet
    for (int s = 0; s < ns; s++) { double Q = 0; int r = sections(s,0); for (int c = sections(s,1); c <= sections(s,2); c++) Q += qy[r*nc+c]*dx; if (Q > qp[s]) { qp[s] = Q; tp[s] = t/3600; } }
    t += dt; if (++steps % 500 == 0) Rcpp::checkUserInterrupt();
  }
  double left = 0; for (int i = 0; i < n; i++) if (on[i]) left += h[i];
  return List::create(_["hmax"] = NumericVector(hm.begin(), hm.end()), _["dvmax"] = NumericVector(dv.begin(), dv.end()), _["peak_q"] = qp, _["peak_h"] = tp,
    _["steps"] = steps, _["mass_error_pct"] = 100*(left + vout - vin)/vin, _["rain_in_m3"] = vin*dx*dx);
}
