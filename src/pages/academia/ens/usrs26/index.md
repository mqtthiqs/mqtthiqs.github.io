---
layout: ../../../../layouts/Layout.astro
title: "USRS26 2017-2018 - Enseignement"
---

## USRS26: Microcontrôleurs: architecture et communication

### Page du cours 2017-2018

---

#### Informations pratiques

- _Horaires_: Lundi 9:00-12:20 et jeudi 13:30-16:50
- _Emplacement_: Salle 31.1.01
- _Installation de la toolchain sur vos machines_:
  - _MacOS_:
    - Installer le gestionnaire de package [Homebrew](https://brew.sh/)
    - `brew tap PX4/homebrew-px4 && brew update && brew install gcc-arm-none-eabi stlink`
  - _Windows_: (merci à Alan Vidal)
    - Installer le sous-système [Debian](https://www.microsoft.com/store/productId/9MSVKQC78PK6)
    - Installer `unzip`, `make`, `cmake`, `git`, `libusb-1.0-0-dev`
    - Monter la partition correspondant a la carte : `sudo mount -t drvfs D: /mnt/d`
    - Compiler stlink, installer les binaires et ajouter les règles udev: [instructions ici](http://fishpepper.de/2016/09/16/installing-using-st-link-v2-to-flash-stm32-on-linux/)

#### Supports de cours

- **Cours 1**: Introduction aux microcontrôleurs ([PDF](/academia/ens/usrs26/cours1.pdf))
- **TP 1**: Prise en main des outils de développement ([PDF](/academia/ens/usrs26/tp1.pdf), [code fourni](/academia/ens/usrs26/tp1.zip))
- **Cours 2**: Les entrées/sorties génériques (GPIO) ([PDF](/academia/ens/usrs26/cours2.pdf))
- **TP 2**: Pilotes de périphériques ([PDF](/academia/ens/usrs26/tp2.pdf))
- **Cours 3**: Compilation et débogage ([PDF](/academia/ens/usrs26/cours3.pdf))
- **TP 3**: Compilation et débogage ([PDF](/academia/ens/usrs26/tp3.pdf))
- **TP 4**: Interface utilisateur ([PDF](/academia/ens/usrs26/tp4.pdf))
- **Cours 4**: HAL et communication série ([PDF](/academia/ens/usrs26/cours4.pdf))
- **TP 5**: Utilisation du périphérique UART ([PDF](/academia/ens/usrs26/tp5.pdf), [correction](/academia/ens/usrs26/tp5-ex1-corr.zip))
- **Cours 5**: Interruptions ([PDF](/academia/ens/usrs26/cours5.pdf))
- **TP 6**: Interruptions ([PDF](/academia/ens/usrs26/tp6.pdf))
- **Cours 6**: Timers ([PDF](/academia/ens/usrs26/cours6.pdf))
- **TP 7**: Timers et PWM ([PDF](/academia/ens/usrs26/tp7.pdf))
- **TP 8 (noté)**: Guirlande ([PDF](/academia/ens/usrs26/tp8-note.pdf))
- **Cours 7**: Le bus I2C ([PDF](/academia/ens/usrs26/cours7.pdf))
- **TP 9**: I2C ([PDF](/academia/ens/usrs26/tp9.pdf))
- **Cours 8**: DMA ([PDF](/academia/ens/usrs26/cours8.pdf))
- **TP 10**: DMA ([PDF](/academia/ens/usrs26/tp10.pdf))

### Bibliographie

[Carmine Noviello, _Mastering STM32_](https://leanpub.com/mastering-stm32)
