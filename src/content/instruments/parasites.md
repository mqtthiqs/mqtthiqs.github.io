---
title: Parasites
maker: Mutable Instruments
kind: Alt. Firmware
years: 2015–2016
order: 5
summary: Four free, open-source alternative firmwares expanding Mutable Instruments’ Clouds, Frames, Tides, and Warps Eurorack modules.
role: Concept, design, and embedded C++ implementation of four alternative firmwares built on Mutable Instruments’ open-source codebase.
availability: Free and open source under the MIT license.
format: Alternative firmware · STM32 embedded C++
image: ../../assets/instruments/parasites.jpg
imageAlt: Brass figurine perched atop a Mutable Instruments Tides Eurorack module
imageFit: cover
specs:
  - Clouds · Frames · Tides · Warps
  - STM32 embedded C++
  - Free & open source (MIT)
links:
  - label: Project Site & Downloads
    url: https://mqtthiqs.github.io/parasites/
  - label: Source on GitHub
    url: https://github.com/mqtthiqs/parasites
---

_Parasites_ is a series of four free, open-source alternative firmwares for Eurorack modules designed by Émilie Gillet at [Mutable Instruments](https://pichenettes.github.io/mutable-instruments-documentation/), created to expand existing behaviors and introduce new synthesis and processing modes while preserving factory functionality. Each firmware installs directly over audio by playing a `.wav` file into the module:

- [**Clouds Parasite**](https://mqtthiqs.github.io/parasites/clouds.html) — Adds _Oliverb_ (an expansive CV-controlled creative reverb), _Resonestor_ (a polyphonic Karplus-Strong resonator), clock-synced looping delay with ping-pong and open feedback routing, smaller grains, and additional grain envelopes.
- [**Frames Parasite**](https://mqtthiqs.github.io/parasites/frames.html) — Adds a quad Euclidean drum sequencer, a shift-register canon sequencer, an autoplay keyframer submode, step editing, four extra preset slots, and a unified five-mode interface.
- [**Tides Parasite**](https://mqtthiqs.github.io/parasites/tides.html) — Adds _Two-bumps_ (a 16-voice harmonic oscillator with dual spectral bumps/notches), _Two-drunks_ (a duophonic random-walk generator driven by altered clocks), and a 7-scale built-in quantizer.
- [**Warps Parasite**](https://mqtthiqs.github.io/parasites/warps.html) — Reorganizes the module into nine dedicated modes—including a binaural Doppler panner, dual variable-rate tape delay, dual bit-mangler, Chebyshev waveshaper, and direct access to the frequency shifter—while retaining the stock morphing mode.

## Demo

<div class="instrument-video-frame">
  <iframe
    src="https://www.youtube-nocookie.com/embed/apgmvYbG_zQ"
    title="Clouds Parasite - 1. Oliverb Mode"
    loading="lazy"
    allow="accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture; web-share"
    referrerpolicy="strict-origin-when-cross-origin"
    allowfullscreen
  ></iframe>
</div>

## Press

<details>
<summary>

[_Synthtopia_](https://www.synthtopia.com/content/2016/09/07/mutable-warps-parasites-v1-0-demo/) — _Warps Parasite_ (Sep 2016)

</summary>

> The Warps module is designed to blend and combine two audio signals in musically interesting ways. The Warps Parasite firmware is an alternative firmware for Warps. It adds the following features to the module: an easy interface to switch between 9 modes, each determining a different function for the module. […] New features include: a dual variable-rate delay, a binaural panner with doppler-effect simulation, a dual bit-mangler and a Chebyschev waveshaper.

</details>

<details>
<summary>

[_Synthtopia_](https://www.synthtopia.com/content/2015/08/22/mutable-instruments-frames-gets-new-features-with-free-parasite/) — _Frames Parasite_ (Aug 2015)

</summary>

> This set of videos demonstrates Frames Parasite – a free alternative firmware for the Mutable Instruments Frames 4-channel analog VCA Eurorack module. […] If you own a Frames, you can easily install the firmware. All you need is to play a .wav file into the module: a laptop and a patch cable will do.

</details>

<details>
<summary>

[_Synthtopia_](https://www.synthtopia.com/content/2015/06/22/parasite-brings-new-features-to-mutable-instruments-clouds-eurorack-module/) — _Clouds Parasite_ (Jun 2015)

</summary>

> Matthias Puech has released a ‘parasite’ for the Mutable Instrument Clouds – an alternative firmware, based on the original open-source firmware – that brings new features to the module.

</details>
