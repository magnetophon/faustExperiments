#!/usr/bin/env bash
# Spec test for channelLink.dsp, N = 1..16, each with hasLFE = 0 and 1.
#
# usage: ./test-channelLink.sh [path/to/channelLink.dsp] [maxN]
# default: channelLink.dsp, maxN 16
#
# Needs faust + a C++ compiler; on NixOS it re-runs itself inside nix-shell.
set -euo pipefail

dsp="${1:-channelLink.dsp}"
maxN="${2:-16}"

if ! command -v faust >/dev/null || ! command -v g++ >/dev/null; then
	exec nix-shell -p faust gcc --run "bash '$0' '$dsp' '$maxN'"
fi

[ -f "$dsp" ] || {
	echo "no such file: $dsp" >&2; exit 2
}

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
inc="$(faust --includedir)"

# ---------------------------------------------------------------- C++ harness
cat >"$work/arch.cpp" <<'EOF'
#define FAUSTFLOAT double
#include <algorithm>
#include <array>
#include <cmath>
#include <cstdio>
#include <cstdlib>
#include <map>
#include <random>
#include <string>
#include <vector>
#include "faust/dsp/dsp.h"
#include "faust/gui/MapUI.h"
#include "faust/gui/meta.h"
<<includeIntrinsic>>
<<includeclass>>

using Vec = std::vector<double>;
static const double EPS = 1e-9;

// ---- layout in *external* channel order, as the spec/header describes it
struct Layout {
  int N;
  std::vector<std::array<int,3>> triples;  // L R C(-like)
  std::vector<std::array<int,2>> pairs;    // L R
  int lfe = -1;
  bool cAlwaysInAll = false;    // 3.0: C joins in the 2nd half regardless of plusC
  bool lfeAlwaysInAll = false;  // 2.1, 3.1, LRCS: same for LFE and plusLFE
};

static Layout makeLayout(int N, int hasLFE) {
  Layout L; L.N = N;
  if (N == 1) return L;
  // for some channel counts the official formats override the user's hasLFE
  if (N == 12 || N == 14 || N == 16) hasLFE = 1;
  if (N == 9 || N == 11 || N == 13 || N == 15) hasLFE = 0;
  int body = N - hasLFE, next;
  if (body == 6) {                      // hexagon: L R C [LFE] Ls Rs Cs
    int ls = 3 + hasLFE;
    L.triples = {{0,1,2},{ls,ls+1,ls+2}};
    if (hasLFE) L.lfe = 3;
    return L;
  }
  if (body % 2) { L.triples = {{0,1,2}}; next = 3; }  // L R C
  else          { L.pairs = {{0,1}};     next = 2; }  // L R
  if (hasLFE) L.lfe = next++;
  for (int i = next; i + 1 < N; i += 2) L.pairs.push_back({i,i+1});
  if (N == 3) L.cAlwaysInAll = !hasLFE;
  if (N == 3 || N == 4) L.lfeAlwaysInAll = hasLFE;
  return L;
}

// ---- reference model of the spec; plusC, plusLFE are 0 or 1
static Vec refModel(const Layout& L, Vec x, double link, int plusC, int plusLFE) {
  double s = std::min(link, 1.0), a = std::max(link - 1.0, 0.0);
  Vec y = x;
  for (auto& p : L.pairs) {
    double m = std::min(x[p[0]], x[p[1]]);
    y[p[0]] = x[p[0]] + s*(m - x[p[0]]);
    y[p[1]] = x[p[1]] + s*(m - x[p[1]]);
  }
  std::vector<int> centers;
  for (auto& t : L.triples) {
    bool join = plusC && !L.cAlwaysInAll;
    double lr = std::min(x[t[0]], x[t[1]]);
    double g  = join ? std::min(lr, x[t[2]]) : lr;
    y[t[0]] = x[t[0]] + s*(g - x[t[0]]);
    y[t[1]] = x[t[1]] + s*(g - x[t[1]]);
    if (join) y[t[2]] = x[t[2]] + s*(g - x[t[2]]);
    centers.push_back(t[2]);
  }
  std::vector<bool> inc(L.N, true);
  if (!(plusC || L.cAlwaysInAll)) for (int c : centers) inc[c] = false;
  if (L.lfe >= 0 && !(plusLFE || L.lfeAlwaysInAll)) inc[L.lfe] = false;
  double M = 1e9;
  for (int i = 0; i < L.N; i++) if (inc[i]) M = std::min(M, y[i]);
  Vec o = y;
  for (int i = 0; i < L.N; i++) if (inc[i]) o[i] = y[i] + a*(M - y[i]);
  return o;
}

// ---- DUT
struct DUT {
  mydsp d; MapUI ui; int N;
  DUT() { d.init(48000); d.buildUserInterface(&ui); N = d.getNumInputs(); }
  Vec run(const Vec& x, double link, double pc, double pl) {
    set("link", link); set("plusC", pc); set("plusLFE", pl);
    std::vector<double> in(x), out(N);
    std::vector<double*> ip(N), op(N);
    for (int i=0;i<N;i++){ ip[i]=&in[i]; op[i]=&out[i]; }
    d.compute(1, ip.data(), op.data());
    return out;
  }
  void set(const char* n, double v) {
    for (int i=0;i<ui.getParamsCount();i++)
      if (ui.getParamShortname(i) == n) { ui.setParamValue(ui.getParamAddress(i), v); return; }
  }
};

// ---- bookkeeping
static std::map<std::string,int> nfail, ntotal;
static void check(const std::string& t, bool ok, const std::string& msg) {
  ntotal[t]++;
  if (!ok && nfail[t]++ < 3) printf("    FAIL [%s] %s\n", t.c_str(), msg.c_str());
}
static std::string fmt(const Vec& v) {
  std::string s="["; char b[32];
  for (size_t i=0;i<v.size();i++){ snprintf(b,32,"%s%.4g",i?" ":"",v[i]); s+=b; }
  return s+"]";
}
static std::string ctx(const Vec& x, double l, double pc, double pl) {
  char b[128]; snprintf(b,128," link=%g plusC=%g plusLFE=%g in=",l,pc,pl);
  return std::string(b)+fmt(x);
}

int main(int argc, char** argv) {
  int hasLFE = argc > 1 ? atoi(argv[1]) : 0;
  DUT dut; int N = dut.N;
  Layout L = makeLayout(N, hasLFE);
  std::mt19937 rng(12345);
  std::uniform_real_distribution<double> U(0,1);
  const double q[] = {0, .25, .5, .75, 1};
  auto randVec = [&](int mode) {
    Vec v(N);
    for (auto& e : v) e = mode==0 ? U(rng) : q[rng()%5];
    return v;
  };
  auto bin = [&]{ return (double)(rng()%2); };

  // 1. exact values vs. reference model (plusC, plusLFE in {0,1})
  std::vector<double> links = {0,.25,.5,.75,1,1.25,1.5,1.75,2};
  for (int i=0;i<5;i++) links.push_back(2*U(rng));
  for (double link : links) for (int pc=0;pc<2;pc++) for (int pl=0;pl<2;pl++)
    for (int k=0;k<60;k++) {
      Vec x = randVec(k%2), o = dut.run(x,link,pc,pl), r = refModel(L,x,link,pc,pl);
      double err=0; for (int i=0;i<N;i++) err=std::max(err,std::fabs(o[i]-r[i]));
      check("exact vs spec model", err<1e-7,
            ctx(x,link,pc,pl)+"\n      got "+fmt(o)+"\n      want "+fmt(r));
    }

  // 2. properties, with fractional plusC / plusLFE too
  for (int k=0;k<4000;k++) {
    Vec x = randVec(k%2);
    double link=2*U(rng), pc=(k%3==0)?bin():U(rng), pl=(k%3==1)?bin():U(rng);
    Vec o = dut.run(x,link,pc,pl);
    double mn=*std::min_element(x.begin(),x.end());
    bool fin=true, down=true, floor=true, minkept=true;
    for (int i=0;i<N;i++){
      fin   &= std::isfinite(o[i]);
      down  &= o[i] <= x[i]+EPS;
      floor &= o[i] >= mn-EPS;
      if (x[i]==mn) minkept &= std::fabs(o[i]-x[i])<EPS;
    }
    std::string c=ctx(x,link,pc,pl)+"\n      got "+fmt(o);
    check("finite", fin, c);
    check("never above its input (only gain reduction)", down, c);
    check("never below the global minimum", floor, c);
    check("channel holding the global min is untouched", minkept, c);
  }

  // 3. full all-link: every channel follows the global minimum
  for (int k=0;k<200;k++) {
    Vec x = randVec(k%2), o = dut.run(x,2,1,1);
    double mn=*std::min_element(x.begin(),x.end()); bool ok=true;
    for (int i=0;i<N;i++) ok &= std::fabs(o[i]-mn)<EPS;
    check("link=2, C and LFE on: all channels = global min", ok, ctx(x,2,1,1)+"\n      got "+fmt(o));
  }

  // 4. monotonic: more link / more plusC / more plusLFE never raises an output
  double ps[] = {0,.3,.5,1};
  for (int k=0;k<150;k++) {
    Vec x = randVec(k%2);
    double pc=ps[rng()%4], pl=ps[rng()%4], lnk=.5+.5*(rng()%3);
    for (int what=0; what<3; what++) {
      Vec prev; double step = 0.02; double hi = what==0 ? 2 : 1;
      for (double v=0; v<=hi+1e-9; v+=step) {
        Vec o = what==0 ? dut.run(x,v,pc,pl) : what==1 ? dut.run(x,lnk,v,pl) : dut.run(x,lnk,pc,v);
        if (!prev.empty()) {
          bool mono=true, cont=true;
          for (int i=0;i<N;i++){ mono &= o[i] <= prev[i]+EPS; cont &= std::fabs(o[i]-prev[i]) <= 4*step+EPS; }
          const char* nm[] = {"link","plusC","plusLFE"};
          char b[160]; snprintf(b,160,"sweeping %s to %.2f (link=%g plusC=%g plusLFE=%g) in=",nm[what],v,lnk,pc,pl);
          std::string c = std::string(b)+fmt(x)+"\n      prev "+fmt(prev)+"\n      now  "+fmt(o);
          check(std::string("monotonic in ")+nm[what]+" (no back-and-forth)", mono, c);
          check(std::string("continuous in ")+nm[what], cont, c);
        }
        prev = o;
      }
    }
  }

  // 5. stereo half: every group is independent of the other groups
  for (int k=0;k<300;k++) {
    Vec x = randVec(k%2), z = randVec(k%2);
    double link = U(rng); int pc = (int)bin(), pl = (int)bin();
    bool join = pc && !L.cAlwaysInAll;
    std::vector<std::vector<int>> groups;
    for (auto& p : L.pairs) groups.push_back({p[0],p[1]});
    for (auto& t : L.triples) {
      if (join) groups.push_back({t[0],t[1],t[2]});
      else { groups.push_back({t[0],t[1]}); groups.push_back({t[2]}); }
    }
    if (L.lfe>=0) groups.push_back({L.lfe});
    Vec o = dut.run(x,link,pc,pl);
    for (auto& g : groups) {
      Vec x2 = z; for (int i : g) x2[i] = x[i];
      Vec o2 = dut.run(x2,link,pc,pl); bool ok=true; std::string gs;
      for (int i : g){ ok &= std::fabs(o[i]-o2[i])<EPS; gs += std::to_string(i)+" "; }
      check("link<=1: groups don't influence each other", ok,
            "group {"+gs+"}"+ctx(x,link,pc,pl)+"\n      other inputs changed to "+fmt(z));
    }
  }

  // 6. exclusions at full all-link
  for (int k=0;k<200;k++) {
    Vec x = randVec(k%2);
    if (L.lfe>=0 && !L.lfeAlwaysInAll) {
      Vec o = dut.run(x,2,1,0);
      check("LFE button off: LFE untouched at any link", std::fabs(o[L.lfe]-x[L.lfe])<EPS,
            ctx(x,2,1,0)+"\n      got "+fmt(o));
    }
    if (!L.cAlwaysInAll) for (auto& t : L.triples) {
      Vec o = dut.run(x,2,0,1);
      check("C button off: C (and Cs) untouched at any link", std::fabs(o[t[2]]-x[t[2]])<EPS,
            ctx(x,2,0,1)+"\n      got "+fmt(o));
    }
  }

  int bad=0;
  for (auto& kv : ntotal) {
    int f = nfail[kv.first]; bad += f;
    printf("  %s  %s  (%d/%d failed)\n", f?"FAIL":"ok  ", kv.first.c_str(), f, kv.second);
  }
  return bad ? 1 : 0;
}
EOF

# ---------------------------------------------------------------- run
overall=0
run_config() { # N hasLFE
	local N="$1" lfe="$2" f="$work/t_${1}_${2}"
	# drop the demo section
	sed -e '/demo \/ test/,$d' "$dsp" >"$f.dsp"
	cat >>"$f.dsp" <<EOF
process = par(i, $N, _)
  : channelLink($N, $lfe, hslider("link",0,0,2,0.001), hslider("plusC",0,0,1,0.001), hslider("plusLFE",0,0,1,0.001));
EOF
	echo "== N=$N hasLFE=$lfe"
	if ! faust -double -a "$work/arch.cpp" "$f.dsp" -o "$f.cpp" 2>"$f.err"; then
		echo "    faust failed:"
		sed 's/^/    /' "$f.err" | head -5
		overall=1; return
	fi
	g++ -O1 -std=c++14 -I"$inc" "$f.cpp" -o "$f.bin" 2>"$f.gerr" ||
		{
			echo "    g++ failed:"
			head -5 "$f.gerr" | sed 's/^/    /'
			overall=1; return
		}
	"$f.bin" "$lfe" || overall=1
}

for ((n = 1; n <= maxN; n++)); do
	run_config "$n" 0
	# there is no 1- or 2-channel layout with an LFE
	if [ "$n" -ge 3 ]; then
		run_config "$n" 1
	fi
done

echo
[ "$overall" -eq 0 ] && echo "ALL PASSED" || echo "SOME TESTS FAILED"
exit "$overall"
