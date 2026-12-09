declare name "oneEuroCompressor";
declare version "0.1";
declare author "Bart Brouns";
declare license "AGPL-3.0-only";
declare copyright "2026 - 2026, Bart Brouns";

import("stdfaust.lib");

// TODO: put the smoother before the gain_computer, cause the release is slow near 0 anyway, cause beta is small there
// attack keep as is?
//
// give derivative (actualy tracking error) an offset, so it always thinks we have some GR to do.
// strength pre-post knob
// use only pos error for att and neg for rel
// investigate clicks when changing oversample rate
// investigate extremely high outputs of dynDrive when not oversampling
// make atmos version;
// https://help.apple.com/logicpro/mac/10.2.1/en.lproj/lgcp31f97343.html
// https://steinberg.help/cubase_nuendo_plugin_reference/v10/en/_shared/topics/plug_ref/anymix_pro/anymix_pro_channel_order_r.html
// https://professionalsupport.dolby.com/s/article/Why-should-I-mix-with-dynamic-objects-when-I-can-use-7-1-4-or-9-1-6-tracks?language=en_US
// make multimic version: https://www.dpamicrophones.com/mic-university/audio-production/immersiveobject-based-audio-recording-techniques/
// channel link visualisation: https://claude.ai/share/e9aec754-201d-45c4-ba01-fe4dea67b2e5

// just below what the knob displays, so it shows as 0
minCF = 0.0004999;
maxCF = 303;
fps  = 15;
maxHold = 192000/fps;
meter_hold = ma.SR/fps; // assume 15 FPS
// use hold for meters, so we don't miss anything at low frame rate
useHold = 1;
USE_OVERSAMPLING = 1;
maxOrder = 4;
// 10ms:
xFadeTime = 0.01; 
xFadeSamples = xFadeTime*ma.SR;

process =
  oneEuroCompressor(si.bus(2));

oneEuroCompressor(ins) =
  ins<:
  (
    (
      (
        (
          compression_gain_db(thresh,FB,detectorAtt,detectorRel,knee,sidechainHP, link, attFcMin, attBeta, attFcDer, relFcMin, relBeta, relFcDer, gcMeter,ins)
          : (par(i, N, GRmeter)<:(si.bus(N*2)))
        )
      , busN
      )
      : (par(i, N, ba.db2linear),ro.crossnn(N))
      :(groupMult(N), busN)
    )~busN
      : saturators  )
, dry
  : (busN, ro.crossnn(N))
  :(
    groupAdd(N)
    : par(i, N, outputMeter)
  ),busN
with {
  N = outputs(ins);
  busN = si.bus(N);
  dry =
    par(i, N,
        // The second order antialiasing functions introduce a one-sample delay in the path
        // Another sample of latency for the limiter
        // "factor" samples in the oversampled domain, corresponds to one sample in the regular domain
        // we can't just _@2 because then we are missing the lp
        // we also can't _@2:lp:lp
        // because the upsamples lp is different from the non upsampled one
        ondemandHelper(upSample(upFactor,_@(upFactor)))*(1-dryWetSmoo'));
  saturators =
    ro.interleave(N,2)
    : par(i, N, ondemandHelper(upSample(upFactor,saturator(upFactor))):(_* dryWetSmoo*makeup),ba.db2linear)
    : ro.interleave(2,N);
  dryWetSmoo = dryWet:si.smoo;
  ondemandHelper(C) =
    si.bus(n) <: (((clk, si.bus(n)) : ondemand(C)), si.bus(n))
    : (par(i,n,*(g)), par(i,n,*(1-g)))
      :> si.bus(n)
  with {
    n = inputs(C);
    doUpsample = (saturatorMix>0) & (dryWet>0);
    // linear ramp 0..1 over exactly xFadeSamples samples, up or down
    g = (+(select2(doUpsample, -inc, inc)) : max(0) : min(1)) ~ _;
    inc = 1/max(1, xFadeSamples);
    // the wet path runs for as long as it has any weight
    clk = (doUpsample | (g > 0));
  };
};

compression_gain_db(thresh,FB,detectorAtt,detectorRel,knee,sidechainHP, link, attFcMin, attBeta, attFcDer, relFcMin, relBeta, relFcDer, gcMeter,ins) =
  (par(i, N, abs*FB), par(i, N, abs*(1-FB)))
  :>busN
  : par(i, N,
        detector(sidechainHP,
                 detectorAtt,detectorRel)
        : ba.linear2db
        : detectorMeterDB
        : gain_computer(1,thresh,knee)
       )
    <: (busN,(ba.parallelMin(N) <: busN)) : ro.interleave(N,2) : par(i,N,(it.interpolate_linear(link)))
  : par(i, N,
        gcMeter
        : oneEuroAttRelOrder(maxOrder,
                             attFcMin, attBeta, attFcDer, attOrder,
                             relFcMin, relBeta, relFcDer, relOrder)
          *strength)
with {
  N = outputs(ins);
  busN = si.bus(N);
};

oneEuroAttRel(attFcMin, attBeta, attFcDer, relFcMin, relBeta, relFcDer) =
  loop~_
with {
  loop(prev,x) = fi.oneEuro(derivativeCutoff, beta, minCutoff, x)
  with {
  derivativeCutoff = select2(attacking,relFcDer,attFcDer);
  beta             = select2(attacking,relBeta,attBeta);
  minCutoff        = select2(attacking,relFcMin,attFcMin);
  attacking        = x<prev;
};
};

oneEuroAttRelOrder(maxOrder,
                   attFcMin, attBeta, attFcDer, attOrder,
                   relFcMin, relBeta, relFcDer, relOrder) =
  seq(i, maxOrder, loop(i)~_)
with {
  loop(i, prev, x) = coeff*prev + (1.0-coeff)*x
  with {
  // pick the parameter set by direction
  isAtt  = x < prev;
  order  = max(1, ba.if(isAtt, attOrder, relOrder));
  fcMin  = ba.if(isAtt, attFcMin, relFcMin);
  beta   = ba.if(isAtt, attBeta,  relBeta);
  fcDer  = ba.if(isAtt, attFcDer, relFcDer);

  // one euro: adaptive cutoff from the filtered derivative
  derivative = (x - prev) * ma.SR;
  derivFilt  = derivative : ema(fcDer);
  fc         = ((fcMin + beta * abs(derivFilt)) * cutoffCorrection(order)):min(0.45*ma.SR):max(0);

  // stages beyond `order` become pass-through (coeff = 0)
  coeff = exp(-2*ma.PI*ma.T*fc) * (i < order);
};

  // per-stage cutoff scaling so the cascade's -3 dB point stays at fc
  cutoffCorrection(order) = 1.0/sqrt(pow(2.0, 1.0/order) - 1.0);

  // exact one-pole lowpass with cutoff in Hz
  ema(fc, x) = x*(1-a) : + ~ *(a)
  with { a = exp(-2*ma.PI*ma.T*fc); };
};

detector(sidechainHP,att,rel) =
  fi.highpass(1,sidechainHP)
  : an.amp_follower_ar(0,rel)
  : si.onePoleSwitching(att, 0);



gain_computer(strength,thresh,knee,level) =
  select3((level>(thresh-(knee/2)))+(level>(thresh+(knee/2))),
          0,
          ((level-thresh+(knee/2)) : pow(2)/(2*max(ma.EPSILON,knee))),
          (level-thresh))
  : max(0)*-strength;



saturator(factor, x, GRdB) =
  saturatorMixer, GRdB@factor
with {
  saturatorMixer =
    // todo: use fast version for both of these, since they (mostly) cancel out
    ((((GRdB*dynDrive*-1+drive):ba.db2linear)*x)
     // The second order antialiasing functions introduce a one-sample delay in the path
     // "factor" samples in the oversampled domain, corresponds to one sample in the regular domain
     : aa.softclipQuadratic2*saturatorMixSmoo*0.5
       // so together with the @(factor-1), this equals 1 sample in the regular domain
     : fi.svf.bell(HSfreq,HSq,HSgain))@(factor-1)
    * (((GRdB*dynDrive) - drive)@factor :ba.db2linear)
    + (x@factor)*(1-saturatorMixSmoo);
  HSfreq = 20000;
  HSq = 0.343;
  // softclipQuadratic2 darkens the sound when not oversampled
  HSgain =
    9*(factor==1);
  saturatorMixSmoo = saturatorMix:si.smoo;
  
};




upSample(factor,proc) = upSampleRaw(USE_OVERSAMPLING) with {
  upSampleRaw(0) = proc;
  upSampleRaw(1) = (factor, si.bus(Nin)) : upsampling(par(i, Nin, *(factor) : lp) : proc : par(i, Nout, lp));
  SRraw = fconstant(int fSamplingFreq, <math.h>);
  lp = _<:select2(up,_,fi.lowpass6e(19000 * ma.SR / SRraw)):>_;  // 19 kHz at the inner rate 
  up = factor>1;
  Nin = inputs(proc);
  Nout = outputs(proc);
};


holdMinMeter(0,meter) = meter;
holdMinMeter(1,meter) =
  attach(_<:(_,(ba.slidingMin(meter_hold,maxHold):meter)));
holdMaxMeter(0,meter) = meter;
holdMaxMeter(1,meter) =
  attach(_<:(_,(ba.slidingMax(meter_hold,maxHold):meter)));

auto_makeup = -6.6 - (3/4) * thresh;
makeup =
  (makeupKnob*(1-autoMakeUp)
   + auto_makeup * autoMakeUp):ba.db2linear:si.smoo;

///////////////////////////////////////////////////////////////////////////////
//                                    GUI                                    //
///////////////////////////////////////////////////////////////////////////////


detectorMeterDB =
  detectorGroup(metersGroup(
                   holdMaxMeter(useHold,
                                hbargraph("[1] detector [unit:dB]", -60, 0)
                               )));

GRmeter =
  holdMinMeter(useHold,
               hbargraph("GR [unit:dB]", -48, 0));

gcMeter =
  gainComputerGroup(metersGroup(
                       holdMinMeter(useHold,
                                    hbargraph("[1] gain Computer [unit:dB]", -42, 0))));

groupOp(N,op) = ro.interleave(N,2) : par(i,N,op);
groupMult(N) = groupOp(N,*);
// groupAdd(N) = groupOp(N,+);
// more readable block diagram:
groupAdd(N) = si.bus(N*2):>si.bus(N);



FB =
  detectorGroup(paramsGroup(
                   hslider("[%index] feedback [style:knob]", default, minX, maxX, stepsize)
                 )):si.smoo
with {
  index = 0;
  default = 0.303;
  minX = 0;
  maxX = 1;
  stepsize =  0.001;
};
sidechainHP =
  detectorGroup(paramsGroup(
                   hslider("[%index] sidechain HP [scale:log][style:knob][unit:Hz]", default, minX, maxX, stepsize)
                 ))
with {
  index = 0;
  default = 157;
  minX = 2;
  maxX = 20000;
  stepsize =  1;
};

detectorAtt =
  detectorGroup(paramsGroup(
                   hslider("[%index] attack  [scale:log][style:knob]", default, minX, maxX, stepsize)
                 ))
  - minX
with {
  index = 1;
  default = minX;
  minX = minCF;
  maxX = 0.042;
  stepsize = minCF;
};

detectorRel =
  detectorGroup(paramsGroup(
                   hslider("[%index] release [scale:log][style:knob]", default, minX, maxX, stepsize)
                 ))
  - minX
with {
  index = 2;
  default = minX;
  minX = minCF;
  maxX = 0.404;
  stepsize = minCF;
};

thresh =
  gainComputerGroup(paramsGroup(
                       hslider("[%index] threshold [style:knob][unit:dB]", default, minX, maxX, stepsize)
                     ))
with  {
  index = 0;
  default = -30;
  minX = -42;
  maxX = 13;
  stepsize =  0.001;
};

strength =
  gainComputerGroup(paramsGroup(
                       hslider("[%index] strength [style:knob][scale:log]", default, minX, maxX, stepsize)
                     )):si.smoo
                        -minX
with  {
  index = 1;
  default = 1;
  minX = stepsize*0.4999;
  maxX = 5;
  stepsize =  0.01;
};

knee =
  gainComputerGroup(paramsGroup(
                       hslider("[%index] knee [style:knob][unit:dB]", default, minX, maxX, stepsize)
                     )):si.smoo
with  {
  index = 2;
  default = 2;
  minX = 0;
  maxX = 42;
  stepsize =  0.1;
};


link =
  gainComputerGroup(paramsGroup(
                       hslider("[%index] link [style:knob]", default, minX, maxX, stepsize)
                     ))
with  {
  index = 3;
  default = 1;
  minX = 0;
  maxX = 1;
  stepsize =  0.001;
};

attFcMin =
  attGroup(paramsGroup(
              hslider("[%index] att fc min [scale:log][style:knob]", default, minX, maxX, stepsize)
            ))
  - minX
with {
  index = 0;
  default = 69;
  minX = minCF;
  maxX = maxCF;
  stepsize =  1;
};

attBeta =
  (attGroup(paramsGroup(
               hslider("[%index] att beta [scale:log][style:knob]", default, minX, maxX, stepsize)
             ))-minX)
  // NOTE: much bigger than release!
  * 0.005
with {
  index = 1;
  default = 0.303;
  minX = minCF;
  maxX = 1;
  stepsize =  0.001;
};

attFcDer =
  attGroup(paramsGroup(
              hslider("[%index] att fc der [scale:log][style:knob]", default, minX, maxX, stepsize)
            )
          )
  - minX
with {
  index = 2;
  default = 42;
  minX = minCF;
  maxX = 909;
  stepsize =  0.001;
};

attOrder =
  attGroup(paramsGroup(
              hslider("[%index] att order[style:knob]", default, minX, maxX, stepsize)
            )
          )
with {
  index = 3;
  default = 3;
  minX = 1;
  maxX = maxOrder;
  stepsize =  1;
};

relFcMin =
  relGroup(paramsGroup(
              hslider("[%index] rel fc min [scale:log][style:knob]", default, minX, maxX, stepsize)
            ))-minX
with {
  index = 0;
  default = 1.312;
  minX = minCF;
  maxX = 42;
  stepsize =  0.001;
};

relBeta =
  (relGroup(paramsGroup(
               hslider("[%index] rel beta [scale:log][style:knob]", default, minX, maxX, stepsize)
             ))-minX)
  * 0.00025
with {
  index = 1;
  default = 0.042;
  minX = minCF;
  maxX = 1;
  stepsize =  0.001;
};

relFcDer =
  relGroup(paramsGroup(
              hslider("[%index] rel fc der [scale:log][style:knob]", default, minX, maxX, stepsize)
            )
          )
  - minX
with {
  index = 2;
  default = 6.9;
  minX = minCF;
  maxX = 42;
  stepsize =  0.001;
};

relOrder =
  relGroup(paramsGroup(
              hslider("[%index] rel order[style:knob]", default, minX, maxX, stepsize)
            )
          )
with {
  index = 3;
  default = 2;
  minX = 1;
  maxX = maxOrder;
  stepsize =  1;
};

drive =
  saturatorGroup(
    hslider("[%index] drive [style:knob][unit:dB]",
            default, minX, maxX, stepsize))
  - thresh
  :si.smoo
with {
  index = 0;
  default = -13;
  minX = -42;
  maxX = 42;
  stepsize = 0.1;
};
dynDrive =
  saturatorGroup(
    hslider("[%index] dynamic drive [style:knob]",
            default, minX, maxX, stepsize)) :si.smoo
with {
  index = 1;
  default = -4.2;
  minX = -42;
  maxX = 42;
  stepsize = 0.1;
};
saturatorMix =
  saturatorGroup(
    hslider("[%index] saturator mix [style:knob]",
            default, minX, maxX, stepsize))
with {
  index = 2;
  default = 1;
  minX = 0;
  maxX = 1;
  stepsize = 0.001;
};

upFactor = upFactorRaw(USE_OVERSAMPLING)
with {
  upFactorRaw(0) = 1;
  upFactorRaw(1) =
    saturatorGroup(
      pow(2, hslider("[%index] oversampling [style:knob]",
                     default, minX, maxX, stepsize)) :int);
  index = 3;
  default = 2;
  minX = 0;
  maxX = 2;
  stepsize = 1;
};

autoMakeUp =
  mixerGroup(
    checkbox("[4]auto makeup"));

makeupKnob =
  mixerGroup(
    hslider("[5]makeup [style:knob][unit:dB]", 11, -30, 30 , 0.1));

dryWet =
  mixerGroup(
    hslider("[6]dry/wet [style:knob]", 1, 0, 1 , 0.001))
  * (1-bypass);

bypass =
  mixerGroup(
    checkbox("[7]bypass"));

outputMeter =
  outGroup(satMixGroup(metersGroup(
                          holdMaxMeter(useHold,
                                       attach(_<:(_,(ba.linear2db:hbargraph("[1] output [unit:dB]", -60, 0))))
                                      ))));

mainGroup(x) = vgroup("[0]",x);
inputGroup(x) = mainGroup(hgroup("[0] input", x));
smootherGroup(x) = mainGroup(hgroup("[1] smoother", x));
outGroup(x) = mainGroup(hgroup("[2] output", x));

detectorGroup(x) = inputGroup(vgroup("[0]detector", x));
gainComputerGroup(x) = inputGroup(vgroup("[1]gain computer", x));
attGroup(x) = smootherGroup(vgroup("[2]attack", x));
relGroup(x) = smootherGroup(vgroup("[3]release", x));
limiterGroup(x) = outGroup(metersGroup(paramsGroup(hgroup("[4]limiter", x))));
saturatorGroup(x) = outGroup(satMixGroup(paramsGroup(hgroup("[5]saturator", x))));
mixerGroup(x) = outGroup(satMixGroup(paramsGroup(hgroup("[6]mixer", x))));

paramsGroup(x) = hgroup("[0]", x);
metersGroup(x) = vgroup("[1]", x);

satMixGroup(x) = vgroup("[9]", x);
