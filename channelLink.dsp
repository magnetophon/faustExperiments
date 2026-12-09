declare name "channelLink";
declare version "0.1";
declare author "Bart Brouns";
declare license "AGPL-3.0-only";
declare copyright "2026, Bart Brouns";
import("stdfaust.lib");

// compile-time switch for N == 7: 1 = 6.1, 0 = 7.0
hasLFE = 1;

// TODO: smoo (at first glance seems unneeded, cause the link goes before the AR smoother, but att can be 0)
// do we need a different routing for 2.1?
// support different variations for the same channel count: for example 3.1 vs 4.0
// https://professional.dolby.com/siteassets/content-creation/dolby-atmos/dolby_atmos_renderer_guide.pdf#page=239
// The following bed channel configurations are supported by the internal Renderer for Dolby Atmos plug-in and the external Dolby Atmos Renderer:
// 2.0, 3.0, 5.0, 5.1, 7.0, 7.1, 7.0.2, and 7.1.2

// Surround channel linking.
//
// Works on N gain-like detector signals (deepest value wins, hence `min`),
// in the channel order of the layouts below.
//
//   2.0   L R
//   3.0   L R C
//   3.1   L R C LFE
//   5.0   L R C Ls Rs  (also 3.0.2: L R C Ltm Rtm)
//   5.1   L R C LFE Ls Rs
//   6.1   L C R Ls Cs Rs LFE (N == 7, hasLFE = 1; Ls Rs Cs link like a second L R C group)
//   7.0   L R C Ls Rs Lrs Rrs (N == 7, hasLFE = 0; also 5.0.2: L R C Ls Rs Ltm Rtm)
//   N.0.2 or N.0.4 any odd N: L R C, then any number of L/R pairs, no LFE
//   7.1+  L R C LFE Ls Rs Lrs Rrs, followed by any number of L/R pairs
//         (Le Rw, Ltf Rtf, Ltm Rtm, Ltr Rtr, ...)
//   (2.1 has the LFE in a different spot: not supported yet)
//
// link goes from 0 to 2:
//   0 .. 1  "0% Stereo" .. "100% Stereo":
//           every L/R pair links independently of the other pairs.
//           With plusC, C joins the L/R pair (L R C link as a group).
//           Without plusC, C stays fully independent.
//           LFE is never linked here.
//   1 .. 2  "0% All" .. "100% All":
//           all channels interpolate to the min of all channels.
//           C takes part only with plusC, LFE only with plusLFE;
//           an excluded channel stays fully independent.
// plusC, plusLFE: 0 or 1.
//
// For N == 2 or 3 the second half of the range has no effect,
// since the stereo link is then already an all-link.
//
channelLink = case {
                (1, link, plusC, plusLFE) => _;
                // 3.0: first half links L/R, second half links C in too (plusC is ignored)
                (3, link, plusC, plusLFE) =>
                stage1(3, min(link, 1), 0)
                : stage2(3, max(link-1, 0), 1, plusLFE, 0);
                // 7 channels: 6.1 or 7.0 (= 5.0.2), chosen at compile time by hasLFE
                (7, link, plusC, plusLFE) =>
                seven(hasLFE, link, plusC, plusLFE);
                // even N: has an LFE (x.1, x.1.2). odd N: no LFE (x.0, x.0.2)
                (N, link, plusC, plusLFE) =>
                generic(N % 2, N, link, plusC, plusLFE);
              };

generic(0, N, link, plusC, plusLFE) = core(N, link, plusC, plusLFE);
generic(1, N, link, plusC, plusLFE) = noLfe(N, link, plusC);

// L R C followed by independent L/R pairs. No LFE, and no Cs.
// Index 3 is a surround channel here, so it is always in the all group.
noLfe(N, link, plusC) =
  (front3(s, plusC), pairs(N-3, s))
  : stage2(N, a, plusC, 1, 0)
with {
  s = min(link, 1);
  a = max(link-1, 0);
};

core(N, link, plusC, plusLFE) =
  stage1(N, s, plusC)
  : stage2(N, a, plusC, plusLFE, N == 7)
with {
  s = min(link, 1);
  a = max(link-1, 0);
};

// first half of the range: independent stereo pairs
stage1 = case {
           (2, s, plusC) => minAll(2, s);
           (3, s, plusC) => front3(s, plusC);
           (4, s, plusC) => front3(s, plusC), _;
           (6, s, plusC) => front3(s, plusC), _, minAll(2, s);
           // 6.1, already in the internal order L R C LFE Ls Rs Cs
           (7, s, plusC) => front3(s, plusC), _, front3(s, plusC);
           // even N >= 8: L R C LFE, then pairs
           (N, s, plusC) => front3(s, plusC), _, pairs(N-4, s);
         };


// independent L/R pairs; M must be even
pairs(M, s) = par(i, M/2, minAll(2, s));
lerp = it.interpolate_linear;

// in:  L C R Ls Cs Rs LFE
// out: L R C LFE Ls Rs Cs
from61 = route(7, 7, (1,1), (3,2), (2,3), (7,4), (4,5), (6,6), (5,7));
to61   = route(7, 7, (1,1), (2,3), (3,2), (4,7), (5,4), (6,6), (7,5));

minAll(N,s) =
  si.bus(N) <: (si.bus(N), (ba.parallelMin(N) <: si.bus(N)))
  : ro.interleave(N, 2)
  : par(i, N, lerp(s));

// L R C: with plusC the group is {L,R,C}, otherwise C passes through
front3(s, plusC, l, r, c) = lerp(s, l, mLR), lerp(s, r, mLR), lerp(s*plusC, c, mC)
with {
  lr  = min(l, r);
  mC  = min(lr, c);          // full group minimum
  mLR = lerp(plusC, lr, mC); // L/R are dragged down by C only as far as plusC allows
};

// second half of the range: interpolate to the min of all included channels
stage2(N, a, plusC, plusLFE, hasCs) =
  si.bus(N) <: si.bus(N), (masked : ba.parallelMin(N) <: si.bus(N))
                          : ro.interleave(N, 2)
                          : par(i, N, toMin(a * included(i)))
  with {
  // How much channel i takes part in the all-link, 0..1.
  // internal order: L R C LFE Ls Rs ..., and for 6.1 Cs (index 6) follows C
  included(i) = 1 - (1-plusC)   * ((i == 2) + hasCs*(i == 6))
                - (1-plusLFE) * (i == 3);

  // The weight shapes what the *other* channels see: a partly included
  // channel only partly pulls the group minimum down (excluded: replaced by 1).
  masked = par(i, N, lerp(included(i), 1));

  // The channel's own target is the group minimum with itself fully counted,
  // so the weight only sets how far it moves (amt), and isn't applied twice.
  toMin(amt, x, m) = lerp(amt, x, min(m, x));
};

seven(1, link, plusC, plusLFE) =
  // 6.1 comes in as L C R Ls Cs Rs LFE: reorder, link, reorder back
  from61
  : core(7, link, plusC, plusLFE)
  : to61;

// 7.0 (L R C Ls Rs Lrs Rrs): no LFE and no Cs. Index 3 is Ls, so it's always in the all group.
seven(0, link, plusC, plusLFE) = noLfe(7, link, plusC);
//------------------------- demo / test --------------------------------------
// The input sliders stand in for the per-channel gain signals.
N = 7;

process = hgroup("[1]inputs",  par(i, N, hslider("[%i]in %i[style:knob]", (i+.5)/N, 0, 1, 0.001)))
          :hgroup("[2]linker",  channelLink(N, link(N), plusC, plusLFE)) 
          : hgroup("[0]outputs",  par(i, N, vbargraph("%i", 0, 1)))
with {
  link(1)    = 0;
  link(2)    = hslider("link [style:knob]", 0, 0, 1, 0.001);
  link(N)    = hslider("link [style:knob]", 0, 0, 2, 0.001);
  // plusC   = checkbox("C");
  // plusLFE = checkbox("LFE");
  plusC   = hslider("plus C[style:knob]", 0, 0, 1, 0.001);
  plusLFE = hslider("plus LFE[style:knob]", 0, 0, 1, 0.001);
};
