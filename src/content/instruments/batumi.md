---
title: Batumi
maker: Xaoc Devices
kind: Eurorack Firmware
years: "2016"
order: 4
summary: Rewritten factory firmware and alternative “expert” firmware for Xaoc Devices’ quadruple voltage-controlled digital LFO.
role: Complete rewrite and improvement of the main factory firmware for the existing hardware, plus design and development of the alternative “expert” firmware.
availability: Commercial Eurorack hardware manufactured by Xaoc Devices; open-source firmware under the MIT license on GitHub.
format: 10 HP Eurorack module · 45 mm depth · Quad digital LFO (28 h – 500 Hz)
image: ../../assets/instruments/batumi.jpg
imageAlt: Xaoc Devices Batumi quadruple low-frequency oscillator module
imageFit: contain
imageCredit: "Photo: Xaoc Devices"
specs:
  - Quad digital LFO
  - Factory & expert firmwares
  - 10 HP Eurorack
  - Open source (MIT)
links:
  - label: Xaoc Devices
    url: https://xaocdevices.com/main/batumi/
  - label: Source on GitHub
    url: https://github.com/mqtthiqs/batumi
---

_Batumi_ is Xaoc Devices' quadruple voltage-controlled digital LFO module, offering four channels that operate either independently or synchronized in _quadrature_, _phase_, and _divide_ modes across a frequency span from 28-hour cycles up to 500 Hz, with simultaneous sine, square, and assignable (saw, ramp, triangle, trapezoid) outputs and voltage control over rate, reset, and tap-tempo sync. Starting from the existing hardware, I redeveloped the main factory firmware from scratch for improved precision and responsiveness, and created an official alternative _expert_ firmware that unlocks deeper performance capabilities—including per-channel output attenuation via _Zoom_ mode, a random and chaotic waveform bank (stepped/smooth random and logistic maps), refined clock-sync behavior, and an expanded quadrature mode.
