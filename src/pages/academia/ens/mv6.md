---
layout: ../../../layouts/Layout.astro
title: "MV6 2013 - Enseignement"
---

## MV6: Machines Virtuelles

### Page du cours 2012-2013

---

### Informations pratiques

- _Horaire_ jeudi de 14h à 16h à partir du 31/01/13
- _Emplacement_ Salle 2031, bâtiment Sophie Germain
- _Cours et TD_ assurés par [Matthias Puech](/academia/)
- _Évaluation_ Session 1: 1/3 projet + 2/3 examen; Session 2: max(examen, 1/3 projet + 2/3 examen)
- _Liste de diffusion_ [mv6-forum@listes.sc.univ-paris-diderot.fr](http://listes.sc.univ-paris-diderot.fr/sympa/info/mv6-forum)

### Supports de cours

- Les [transparents du cours (PDF)](/academia/ens/mv6-slides.pdf) (version du 25/04). Ces transparents sont mis à jour après chaque séance.
- Le fichier [`myrte.ml`](/academia/ens/myrte.ml) reprenant le contenu des trois premiers cours.
- Le [TP1 (PDF)](/academia/ens/tp1.pdf): machines à pile et compilation
- Le [TP2 (PDF)](/academia/ens/tp2.pdf): Bytecode OCaml, Arithmétique et données structurées
- Le [TP3 (PDF)](/academia/ens/tp3.pdf): Bytecode OCaml, Fonctions et fermetures
- Les [transparents (PDF)](/academia/ens/mv6-slides-jvm-letouzey.pdf) du premier cours sur la JVM
- Le [TP4 (PDF)](/academia/ens/tp4.pdf): Bytecode Java
- Annales d'examen: [2007 (PDF)](/academia/ens/examen07.pdf), [2008 (PDF)](/academia/ens/examen08.pdf), [2008 bis (PDF)](/academia/ens/examen08bis.pdf), [2010 (PDF)](/academia/ens/examen10.pdf), [2012 (PDF)](/academia/ens/examen12.pdf)

### Progression

| Date | Résumé | Slides |
| --- | --- | --- |
| **31/01** | Introduction aux MV, notion de langage d'expressions (_Myrte_) et de code, interprétation | _pp._ 1-23 |
| **07/02** | Notion de typage, Présentation et implémentation d'une machine à _a_-pile | _pp._ 23-27 |
| **14/02** | Compilation d'expressions, Notion d'assembleur, conception d'un code-octet | _pp._ 27-37 |
| **21/02** | _(pas de cours)_ | |
| **28/02** | [TP1 (PDF)](/academia/ens/tp1.pdf): machine à pile et compilation | |
| **07/03** | La machine virtuelle OCaml: fragment arithmétique, données et blocs | _pp._ 38-56 |
| **14/03** | [TP2 (PDF)](/academia/ens/tp2.pdf): Bytecode OCaml, Arithmétique et données structurées | |
| **21/03** | Bytecode OCaml, Fonctions et fermetures | _pp._ 57-76 |
| **28/03** | [TP3 (PDF)](/academia/ens/tp3.pdf): Bytecode OCaml, fonctions et fermetures | |
| **04/04** | TP3, suite; introduction au projet | |
| **11/04** | La machine virtuelle Java (par [Pierre Letouzey](http://www.pps.univ-paris-diderot.fr/~letouzey/)) | [(PDF)](/academia/ens/mv6-slides-jvm-letouzey.pdf) |
| **15/04** | [TP4 (PDF)](/academia/ens/tp4.pdf): Bytecode Java | |
| **18/04** | TP4, suite; Q&A projet | |
| **25/04** | Cours d'ouverture: validation de bytecode, édition de liens | _pp._ 78-89 |

### Notes

- **07/03** Erratum: les slides 52 et 53 contenaient une petite erreur sur la représentation des en-tête de blocs. Les 32 (ou 64) bits d'un bloc sont utilisés entièrement par les 3 champs tag, color, wosize. C'est corrigé dans le PDF en ligne.
- **28/03** Erratum: coquille corrigée slide 74: appterm m n = apply m; return _n-m_

### Projet

L'énoncé du projet est disponible:

- [version initiale du **04/04** (.tgz)](/academia/ens/mv6-projet-2013-20130404.tar.gz)
- [version du **19/04** (.tgz)](/academia/ens/mv6-projet-2013-20130419.tar.gz): spec de **closure** corrigée (les arguments sont dans l'ordre: taille de l'environnement, offset de l'instruction), parser 32 bits ajouté

Le projet est à rendre sous forme électronique comme indiqué dans le sujet avant le **jeudi 25 avril**

---

Last updated: May 14, 2013
