declare name "channelLink";
declare version "0.3";
declare author "Bart Brouns";
declare license "AGPL-3.0-only";
declare copyright "2026, Bart Brouns";
import("stdfaust.lib");

// TODO: smoo (at first glance seems unneeded, cause the link goes before the AR smoother, but att can be 0)
// https://professional.dolby.com/siteassets/content-creation/dolby-atmos/dolby_atmos_renderer_guide.pdf#page=239
// The following bed channel configurations are supported by the internal Renderer for Dolby Atmos plug-in and the external Dolby Atmos Renderer:
// 2.0, 3.0, 5.0, 5.1, 7.0, 7.1, 7.0.2, and 7.1.2
// vst channel order:
// https://github.com/steinbergmedia/vst3_pluginterfaces/blob/4f547e8e102b47de4a8b8aaf343c73b700786372/vst/vstspeaker.h#L586-L589o
// pro tools channel order:
// https://github.com/juce-framework/JUCE/blob/ae9ad0d7bc5f7a96d11c69b23c1560132aadb99a/modules/juce_audio_plugin_client/AAX/SDK/Interfaces/AAX_Enums.h#L258-L260

// Surround channel linking.
//
// Works on N gain-like detector signals in 0..1 (deepest value wins, hence `min`).
//
// The layout follows from N and the compile-time parameter hasLFE (x.0 = 0, x.1 = 1).
// With body = N - hasLFE:
//   body odd:  L R C, [LFE], then any number of L/R pairs
//   body even: L R,   [LFE], then any number of L/R pairs   (no C)
//   body == 6: the exception, a hexagon: L R C Ls Rs Cs, [LFE]
//
//   N  hasLFE = 0                      hasLFE = 1
//   2  2.0   L R                       -
//   3  3.0   L R C                     2.1  L R LFE
//   4  4.0   L R Ls Rs                 3.1  L R C LFE
//   5  5.0   L R C Ls Rs               4.1  L R LFE Ls Rs
//   6  6.0   L C R Ls Cs Rs  (hex)     5.1  L R C LFE Ls Rs
//   7  7.0   L R C Ls Rs Lrs Rrs       6.1  L C R Ls Cs Rs LFE  (hex)
//   8  L R + 3 pairs                   7.1  L R C LFE Ls Rs Lrs Rrs
//   9  7.0.2: L R C Ls Rs Lrs Rrs Ltm Rtm
//   10 L R + 4 pairs                   7.1.2: L R C LFE Ls Rs Lrs Rrs Ltm Rtm
//
// The hexagon layouts come in as L C R Ls Cs Rs [LFE]. They are reordered to
// L R C [LFE] Ls Rs Cs, so that Ls Rs Cs link like a second L R C group.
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
// plusC, plusLFE: 0 or 1 (anything in between gives a partial effect).
//
// N == 3 (3.0 and 2.1): the third channel is the only one besides L R, so it is
// kept out of the first half and always linked in during the second half.
// plusC and plusLFE are ignored.
//
// N and hasLFE are compile-time parameters.
//
channelLink = case {
                (1, hasLFE, link, plusC, plusLFE) => _;
                (N, hasLFE, link, plusC, plusLFE) => general(N, hasLFE, link, plusC, plusLFE);
              };

general(N, hasLFE, link, plusC, plusLFE) =
  toInternal(N, hasLFE)
  : stage1(N, hasC(N, hasLFE), hasLFE, s, pC1)
  : stage2(N, hasC(N, hasLFE), hasLFE, hasCs(N, hasLFE), a, pC2, pL2)
  : fromInternal(N, hasLFE)
with {
  s = min(link, 1);
  a = max(link-1, 0);

  three = (N == 3);
  pC1   = plusC * (1 - three);  // first half:  C is independent in 3.0
  pC2   = max(plusC, three);    // second half: C (or the 2.1 LFE) always joins
  pL2   = max(plusLFE, three);
};

//------------------------------- layout ---------------------------------------
// Internal order: L R [C] [LFE] rear..., where rear is L/R pairs, or Ls Rs Cs for the hexagon.
// These are all compile-time integers.
hasCs(N, lfe) = (N - lfe == 6);
hasC(N, lfe)  = max(hasCs(N, lfe), (N - lfe) % 2);

// in:  L C R Ls Cs Rs
// out: L R C Ls Rs Cs
from60 = route(6, 6, (1,1), (3,2), (2,3), (4,4), (6,5), (5,6));
to60   = route(6, 6, (1,1), (2,3), (3,2), (4,4), (5,6), (6,5));
// in:  L C R Ls Cs Rs LFE
// out: L R C LFE Ls Rs Cs
from61 = route(7, 7, (1,1), (3,2), (2,3), (7,4), (4,5), (6,6), (5,7));
to61   = route(7, 7, (1,1), (2,3), (3,2), (4,7), (5,4), (6,6), (7,5));

toInternal = case {
               (6, 0) => from60;
               (7, 1) => from61;
               (N, lfe) => si.bus(N);
             };
fromInternal = case {
                 (6, 0) => to60;
                 (7, 1) => to61;
                 (N, lfe) => si.bus(N);
               };

//------------------------------- first half -----------------------------------
// independent stereo groups
// stage1(N, hasC, hasLFE, link01, plusC)
stage1 = case {
           // hexagon: Ls Rs Cs link like a second L R C group
           (6, 1, 0, s, plusC) => front3(s, plusC), front3(s, plusC);                // 6.0
           (7, 1, 1, s, plusC) => front3(s, plusC), _, front3(s, plusC);             // 6.1
           // 2.0, 4.0, ...: L R, then pairs
           (N, 0, 0, s, plusC) => pairs(N, s);
           // 2.1, 4.1, ...: L R LFE, then pairs
           (N, 0, 1, s, plusC) => minAll(2, s), _, pairs(N-3, s);
           // 3.0, 5.0, ...: L R C, then pairs
           (N, 1, 0, s, plusC) => front3(s, plusC), pairs(N-3, s);
           // 3.1, 5.1, ...: L R C LFE, then pairs
           (N, 1, 1, s, plusC) => front3(s, plusC), _, pairs(N-4, s);
         };

// independent L/R pairs; M must be even
pairs(M, s) = par(i, M/2, minAll(2, s));
lerp = it.interpolate_linear;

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

//------------------------------- second half ----------------------------------
// interpolate to the min of all included channels
stage2(N, hasC, lfe, hasCs, a, plusC, plusLFE) =
  si.bus(N) <: si.bus(N), (masked : ba.parallelMin(N) <: si.bus(N))
                          : ro.interleave(N, 2)
                          : par(i, N, toMin(a * included(i)))
with {
  // Where the special channels sit in the internal order.
  isC(i)   = hasC * (i == 2) + hasCs * (i == N-1);
  isLFE(i) = lfe * (i == 2 + hasC);

  // How much channel i takes part in the all-link, 0..1.
  included(i) = 1 - (1-plusC) * isC(i) - (1-plusLFE) * isLFE(i);

  // The weight shapes what the *other* channels see: a partly included
  // channel only partly pulls the group minimum down (excluded: replaced by 1).
  masked = par(i, N, lerp(included(i), 1));

  // The channel's own target is the group minimum with itself fully counted,
  // so the weight only sets how far it moves (amt), and isn't applied twice.
  toMin(amt, x, m) = lerp(amt, x, min(m, x));
};

//------------------------- demo / test --------------------------------------
// The input sliders stand in for the per-channel gain signals.
N = 2;

// compile-time switch: 1 = x.1, 0 = x.0
hasLFE = 0;

process = hgroup("[1]inputs",  par(i, N, hslider("[%i]in %i[style:knob]", (i+1)/(N+1), 0, 1, 0.001)))
          :hgroup("[2]linker",  channelLink(N, hasLFE, link(N), plusC, plusLFE))
          : hgroup("[0]outputs",  par(i, N, vbargraph("%i", 0, 1)))
with {
  link(1)    = 0;
  link(2)    = hslider("link [style:knob]", 0, 0, 1, 0.001);
  link(N)    = hslider("link [style:knob]", 0, 0, 2, 0.001);
  plusC   = hslider("plus C[style:knob]", 0, 0, 1, 0.001);
  plusLFE = hslider("plus LFE[style:knob]", 0, 0, 1, 0.001);
};
