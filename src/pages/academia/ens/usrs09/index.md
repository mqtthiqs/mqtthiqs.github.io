---
layout: ../../../../layouts/Layout.astro
title: "USRS09 - Enseignement"
---

## USRS09: Traitement du Signal

### Page du cours 2018-2019, intervention “Traitement du signal audio embarqué”

---

STMN 1ère année

### Informations pratiques

- _Horaire:_ mercredi 19 juin 2019 (9h-12h, 13h-17h) et jeudi 20 juin 2019 (9-12h--13-17h)
- _Emplacement:_ Salle ?, Enjmin, Angoulême
- _Evaluation:_ TP noté; examen commun

### Installation

```text
Pour cette partie du cours nous allons travailler sur des cartes avec
microcontrôleur STM32. Pour ce faire nous aurons besoin de la
toolchain adéquate (compilateur C++, outil d'upload sur la
carte). Voici comment l'obtenir:

- installez VirtualBox 5.2.8
(https://www.virtualbox.org/wiki/Downloads) et son Extension Pack
(lien sur la même page)
- installez Vagrant 2.0.3 (https://www.vagrantup.com/downloads.html)
- téléchargez et décompresser le .zip à l'adresse
https://gitlab.cnam.fr/gitlab/puechm/stm32-dsp-template/repository/archive.zip
- placez-vous dans le répertoire extrait, et lancer la commande
"vagrant up" (cela crée et lance la machine virtuelle de
développement)
- une fois que c'est terminé, connectez-vous à la machine virtuelle
avec la commande "vagrant ssh"
- une fois connecté, tapez "cd /vagrant" puis "make flash"; vous
devriez voir l'erreur "Couldn't find any ST-Link/V2 devices"
- déconnectez-vous de la machine virtuelle en tapant "exit"
- éteignez la machine virtuelle avec "vagrant halt".
```

### Support

- Support de cours ([PDF](/academia/ens/usrs09/cours.pdf))
- Feuille de TP ([PDF](/academia/ens/usrs09/tp.pdf))
- Code fourni ([ZIP](/academia/ens/usrs09/code.zip))
