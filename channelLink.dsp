declare name "channelLink";
declare version "0.1";
declare author "Bart Brouns";
declare license "AGPL-3.0-only";
declare copyright "2026, Bart Brouns";
import("stdfaust.lib");


// TODO: smoo

// Surround channel linking.
//
// Works on N gain-like detector signals (deepest value wins, hence `min`),
// in the channel order of the layouts below.
//
//   2.0   L R
//   3.0   L R C
//   3.1   L R C LFE
//   5.1+  L R C LFE Ls Rs, followed by any number of L/R pairs
//         (Lrs Rrs, Lw Rw, Ltf Rtf, Ltm Rtm, Ltr Rtr, ...)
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
// For N == 2 the second half of the range has no effect,
// since the stereo link is then already an all-link.
//
//
// what's needed:
// min of lr, lcr
uchannelLink = case {
                 (1, link, plusC, plusLFE) => _;
                 // 6.1 comes in as L C R Ls Cs Rs LFE: reorder, link, reorder back
                 (7, link, plusC, plusLFE) =>
                 from61 : core(7, link, plusC, plusLFE) : to61;
                 (N, link, plusC, plusLFE) => core(N, link, plusC, plusLFE);
              };

core(N, link, plusC, plusLFE) =
  stage1(N, s, plusC)
  : stage2(N, a, plusC, plusLFE)
with {
  s = min(link, 1);
  a = max(link-1, 0);
};

// route(ins, outs, (in, out), ...), 1-based
from61 = route(7, 7, (1,1), (3,2), (2,3), (7,4), (4,5), (6,6), (5,7));
to61   = route(7, 7, (1,1), (2,3), (3,2), (4,7), (5,4), (6,6), (7,5));

ustage1 = case {
            (2, s, plusC) => minAll(2, s);
            (3, s, plusC) => front3(s, plusC);
            (4, s, plusC) => front3(s, plusC), _;
            (6, s, plusC) => front3(s, plusC), _, minAll(2, s);
            // 6.1 (canonical order): Cs joins Ls/Rs when plusC is on
            (7, s, plusC) => front3(s, plusC), _, front3(s, plusC);
            // 7.1 and up: whole L/R pairs after the LFE
            (N, s, plusC) => front3(s, plusC), _, pairs(N-4, s);
         };

// independent L/R pairs; M must be even
pairs(M, s) = par(i, M/2, minAll(2, s));

channelLink = case {
                (1, link, plusC, plusLFE) => _;
                (N, link, plusC, plusLFE) =>
                istage1(N, s, plusC)
                : stage2(N, a, plusC, plusLFE)
                with {
                  s = min(link, 1);
                  a = max(link-1, 0);
                };
              };

// first half of the range: independent stereo pairs
istage1 = case {
            (2, s, plusC) => minAll(2,s);
            (3, s, plusC) => front3(s, plusC);
            (4, s, plusC) => front3(s, plusC), _;
            (N, s, plusC) => front3(s, plusC), _, minAll(N-4,s);
         };
stage1 = case {
           (2, s, plusC) => minAll(2, s);
           (3, s, plusC) => front3(s, plusC);
           (4, s, plusC) => front3(s, plusC), _;
           (6, s, plusC) => front3(s, plusC), _, minAll(2, s);
           // 6.1: Cs joins Ls/Rs when plusC is on
           (7, s, plusC) => front3(s, plusC), _, front3(s, plusC);
           // 7.1 and up: whole L/R pairs after the LFE
           (N, s, plusC) => front3(s, plusC), _, pairs(N-4, s);
         };


// the dry value x moves towards the target m by an amount t
lerp = it.interpolate_linear;

minAll(N,s) =
  si.bus(N) <: (si.bus(N), (ba.parallelMin(N) <: si.bus(N)))
  : ro.interleave(N, 2)
  : par(i, N, it.interpolate_linear(s));

// TODO: remove
stereoPair(s, l, r) = lerp(s, l, m), lerp(s, r, m)
with {
  m = min(l, r);
};

// L R C: with plusC the group is {L,R,C}, otherwise C passes through
front3(s, plusC, l, r, c) = lerp(s, l, m), lerp(s, r, m), lerp(s*plusC, c, m)
with {
  lr = min(l, r);
  // m = lr + plusC * (min(lr, c) - lr);
  // both work for non integer plusC, but this is more readable, imho
  m = min(lr, lerp(plusC, 1, c));
};

// second half of the range: interpolate to the min of all included channels
stage2(N, a, plusC, plusLFE) =
  si.bus(N) <: si.bus(N), (masked : ba.parallelMin(N) <: si.bus(N))
                          : ro.interleave(N, 2)
                          : par(i, N, lerp(a * inc(i)))
with {
  // is channel i part of the all-link? (index 2 is C, index 3 is LFE)
  iiinc(i) = 1 - (i == 2)*(1-plusC) - (i == 3)*(1-plusLFE):min(1):max(0);
  iinc(i) = 1 - (i == 2)*(1-plusC)
            - (i == 3)*(1-plusLFE)
            - (N == 7 & i == 6)*(1-plusC)
            : min(1) : max(0);

  inc(i) = 1 - (i == 2)*(1-plusC)
           - (i == 3)*(1-plusLFE)
           - (N == 7 & i == 6)*(1-plusC)
           : min(1) : max(0);
  // excluded channels are replaced by L, which is always included,
  // so they can't influence the min
  masked = si.bus(N) <: par(i, N, (si.bus(N) <: ba.selector(0, N), ba.selector(i, N)) : lerp(inc(i)));
};

//------------------------- demo / test --------------------------------------
// The input sliders stand in for the per-channel gain signals.
// Change N to any of: 2, 3, 4, 6, 8, 10, 12, 14, 16.
N = 7;

process = par(i, N, hslider("[%i]in %i", 1, 0, 1, 0.001))
          : channelLink(N, link(N), plusC, plusLFE)
          : par(i, N, hbargraph("%i", 0, 1))
with {
  link(1)    = 0;
  link(2)    = hslider("link [style:knob]", 0, 0, 1, 0.001);
  link(3)    = link(2);
  link(N)    = hslider("link [style:knob]", 0, 0, 2, 0.001);
  plusC   = checkbox("C");
  plusLFE = checkbox("LFE");
};
