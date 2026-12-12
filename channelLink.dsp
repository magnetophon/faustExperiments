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
// N and hasLFE (x.0 = 0, x.1 = 1) are compile-time parameters.
//
// Layout rule, with body = N - hasLFE:
//   body odd:  L C R, then any number of L/R pairs, then [LFE]
//   body even: any number of L/R pairs (no C), then [LFE]
//   body == 6: the exception, a hexagon: (L C R)(Ls Cs Rs), then [LFE]
// The input order is the official order below, so this is also the internal order.
// Only exception: for N>9 with LFE, the LFE sits in front of the top speakers on the
// input, and is moved to the end internally. That needs nrTopSpeakers.
//
// Supported formats (names and channel order as in the official table):
//
//   N   hasLFE  format          channel order
//   1   0       Mono            M  (passed through)
//   2   0       Stereo          L R
//   3   0       LRC             L C R
//   4   0       Quadro          L R Ls Rs
//   4   1       LCRS            L C R S
//   5   0       5.0             L C R Ls Rs
//   6   0       6.0 Cine        L C R Ls Cs Rs  (hexagon)
//   6   1       5.1             L C R Ls Rs LFE
//   7   0       7.0             L C R Sl Sr Ls Rs
//   7   0       5.0.2 Top Side  L C R Ls Rs Tsl Tsr
//   7   1       6.1 Cine        L C R Ls Cs Rs LFE  (hexagon)
//   8   1       7.1             L C R Sl Sr Ls Rs LFE
//   9   0       7.0.2           L C R Sl Sr Ls Rs Tsl Tsr
//   9   0       5.0.4           L C R Ls Rs Tfl Tfr Trl Trr
//   10  1       7.1.2           L C R Sl Sr Ls Rs LFE Tsl Tsr        nrTopSpeakers = 0
//   10  1       5.1.4           L C R Ls Rs LFE Tfl Tfr Trl Trr      nrTopSpeakers = 1
//   11  0       7.0.4           L C R Sl Sr Ls Rs Tfl Tfr Trl Trr
//   12  1       7.1.4           L C R Sl Sr Ls Rs LFE Tfl Tfr Trl Trr    nrTopSpeakers = 1
//   13  0       7.0.6           L C R Sl Sr Ls Rs Tfl Tfr Tsl Tsr Trl Trr
//   13  0       9.0.4           L C R Lw Rw Sl Sr Ls Rs Tfl Tfr Trl Trr
//   14  1       7.1.6           L C R Sl Sr Ls Rs LFE Tfl Tfr Tsl Tsr Trl Trr   nrTopSpeakers = 2
//   14  1       9.1.4           L C R Lw Rw Sl Sr Ls Rs LFE Tfl Tfr Trl Trr     nrTopSpeakers = 1
//   15  0       9.0.6           L C R Lw Rw Sl Sr Ls Rs Tfl Tfr Tsl Tsr Trl Trr
//   16  1       9.1.6           L C R Lw Rw Sl Sr Ls Rs LFE Tfl Tfr Tsl Tsr Trl Trr  nrTopSpeakers = 2
//
// Formats that share an (N, hasLFE) row behave identically: they have the same
// link structure and differ only in the names of the pairs.
//
// nrTopSpeakers: 0 = two, 1 = four, 2 = six top speakers.
//   Only used when N>9 and hasLFE; ignored otherwise.
//
// NOT supported (they share N and hasLFE with a supported format but have a different
// channel order, so they would be linked wrongly):
//   7.0 SDDS, 7.1 SDDS:  Lc and Rc sit around C, so C is not on channel 2.
//   5.1.2 Top Side (8):  the LFE is in the middle and only moved for N>9, so it
//                        would be treated as 7.1.
//   Ambisonics (1OA..7OA): these are not speaker feeds.
//
// Other (N, hasLFE) combinations that are no official format also work, following
// the layout rule above: 2.1 (L R LFE), 3.1 (L C R LFE), 4.1 (L R Ls Rs LFE),
// 8.0, 10.0, ...
//
// link goes from 0 to 2:
//   0 .. 1  "0% Stereo" .. "100% Stereo":
//           every L/R pair links independently of the other pairs.
//           With plusC, C joins the L/R pair (L C R link as a group).
//           Without plusC, C stays fully independent.
//           LFE is never linked here.
//   1 .. 2  "0% All" .. "100% All":
//           all channels interpolate to the min of all channels.
//           C (and Cs in the hexagon) takes part only with plusC, LFE only with plusLFE;
//           an excluded channel stays fully independent.
// plusC, plusLFE: 0 or 1 (anything in between gives a partial effect).
//
// N == 3 (LRC, and the non-official 2.1): the third channel is the only one besides
// L R, so it is kept out of the first half and always linked in during the second half.
// plusC and plusLFE are ignored.
//
// N and hasLFE are compile-time parameters.
//
// Internal layout matches CSV order (L C R ... LFE).

channelLink = case {
                (1, hasLFE, link, plusC, plusLFE, nrTopSpeakers) => _;
                (N, hasLFE, link, plusC, plusLFE, nrTopSpeakers) => general(N, hasLFE, link, plusC, plusLFE, nrTopSpeakers);
              };

general(N, hasLFE, link, plusC, plusLFE,nrTopSpeakers) =
  toInternal((N>9), hasLFE,nrTopSpeakers)
  : stage1(N, hasC(N, hasLFE), hasLFE, s, pC1)
  : stage2(N, hasC(N, hasLFE), hasLFE, hasCs(N, hasLFE), a, pC2, pL2)
  : fromInternal((N>9), hasLFE,nrTopSpeakers)
with {
  s = min(link, 1);
  a = max(link-1, 0);

  three = (N == 3);
  pC1   = plusC * (1 - three);  // first half:  C is independent in 3.0
  pC2   = max(plusC, three);    // second half: C (or the 2.1 LFE) always joins
  // if there is an LFE in a 3 or 4 chan config,
  // it's the only thing in the all group
  // so always include it
  pL2   = max(plusLFE, three|(N==4));
  // pL2   = max(plusLFE, three);

  toInternal(0,hasLFE,nrTopSpeakers) = si.bus(N);
  fromInternal(0,hasLFE,nrTopSpeakers) = si.bus(N);
  // for N>9, the LFE is no longer the last channel

  bypassN(N,bypass,proc) = si.bus(N)<:(si.bus(N),proc):ro.interleave(N,2):par(i, N, select2(bypass));
  
  toInternal(1, hasLFE,nrTopSpeakers) =
    bypassN(N,hasLFE,
            si.bus(N)
            <:
            (
              (si.bus(N-3),ro.crossNM(1,2))
            , (si.bus(N-5),ro.crossNM(1,4))
            , (si.bus(N-7),ro.crossNM(1,6))
            )
            : ro.interleave(N,3)
              :>par(i, N, select3(nrTopSpeakers)));
            
  fromInternal(1,hasLFE,nrTopSpeakers) =
    bypassN(N,hasLFE,
            si.bus(N)
            <:
            (
              (si.bus(N-3),ro.crossNM(2,1))
            , (si.bus(N-5),ro.crossNM(4,1))
            , (si.bus(N-7),ro.crossNM(6,1))
            )
            : ro.interleave(N,3)
              :>par(i, N, select3(nrTopSpeakers)));
};

//------------------------------- layout ---------------------------------------
hasCs(N, lfe) = (N - lfe == 6);
hasC(N, lfe)  = max(hasCs(N, lfe), (N - lfe) % 2);

//------------------------------- first half -----------------------------------
// independent stereo groups
stage1 = case {
           // 6.0 hexagon: L C R Ls Cs Rs
           (6, 1, 0, s, plusC) => front3(s, plusC), front3(s, plusC);
           // 6.1 hexagon: L C R Ls Cs Rs LFE
           (7, 1, 1, s, plusC) => front3(s, plusC), front3(s, plusC), _;

           (N, hasC, hasLFE, s, plusC) =>
           si.bus(N)
           <:
           ((
             // N.0 without C (2.0, 4.0, ...): pairs
             pairs(N, s)
            // N.1 without C (2.1, 4.1, ...): pairs, then LFE
            ,(pairs(N-1, s), _)
            // N.0 with C (3.0, 5.0, 7.0, ...): front3, then pairs
            ,(front3(s, plusC), pairs(N-3, s))
            // N.1 with C (3.1, 5.1, 7.1, ...): front3, then pairs, then LFE
            ,(front3(s, plusC), pairs(N-4, s), _)
           ) :ba.selectbus(N, 4, 2*hasC+hasLFE))
           ;
         };

// independent L/R pairs; M must be even
pairs(M, s) = par(i, M/2, minAll(2, s)),par(i,((M/2)%1)>0, !,1);
lerp = it.interpolate_linear;

minAll(N,s) =
  si.bus(N) <: (si.bus(N), (ba.parallelMin(N) <: si.bus(N)))
  : ro.interleave(N, 2)
  : par(i, N, lerp(s));

// L C R: with plusC the group is {L,C,R}, otherwise C passes through
front3(s, plusC, l, c, r) = lerp(s, l, mLR), lerp(s*plusC, c, mC), lerp(s, r, mLR)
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
  // Where the special channels sit in the CSV internal order.
  isC(i)   = hasC * (i == 1) + hasCs * (i == 4);
  isLFE(i) = lfe * (i == N - 1);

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
N = 8;


process =
  hgroup("[1]inputs",  par(i, N, hslider("[%i]in %i[style:knob]", (i+1)/(N+1), 0, 1, 0.001)))
  :
  hgroup("[2]linker",  channelLink(N, hasLFE, link(N), plusC, plusLFE, nrTopSpeakers(N>13)))
  : hgroup("[0]outputs",  par(i, N, vbargraph("%i", 0, 1)))
with {
  link(1)    = 0;
  link(2)    = hslider("link [style:knob]", 0, 0, 1, 0.001);
  link(N)    = hslider("link [style:knob]", 0, 0, 2, 0.001);
  plusC   = hslider("plus C[style:knob]", 0, 0, 1, 0.001);
  plusLFE = hslider("plus LFE[style:knob]", 0, 0, 1, 0.001);
  nrTopSpeakers(0) = vgroup("",  hslider("nr of top speakers[style:radio{'two':0;'four':1}]",0,0,1,1)) ;
  nrTopSpeakers(1) = vgroup("",  hslider("nr of top speakers[style:radio{'two':0;'four':1;'six':2}]",0,0,2,1)) ;
  hasLFE = checkbox("has LFE");
};
