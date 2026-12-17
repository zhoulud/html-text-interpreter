Ce projet a été réalisé par KHADIR Abdessamad (22217529) et ZHOU Ludovic (22300237).

Pour compiler notre projet: dune build

Pour effectuer différents tests: dune exec ./main.exe -- ./test/nomdufichier.stxt

Nous avons des petits tests pour chaque nouvelle implémentation.


Pour la répartition du travail, Ludovic a d'abord commencé le projet pour avoir une base solide (Etape 1 + Détection des paragraphes), 
ce sur quoi Abdessamad pourrait travailler plus facilement. 
Ensuite Abdessamad a travaillé sur l'implémentation des couleurs et des items imbriqués et Ludovic a fait la combinaison de style.
Pour la partie des macros nous avons commencé une bonne partie ensemble à la bibliothèque puis Ludovic a fini les derniers ajustements.
Il y a des erreurs qu'on a pas réussi à capturer (Comme par exemple le fait qu'un fichier doit forcément commencer par \begindocument 
ou \define, ...) mais l'essentiel des fonctionnalités est là et nous gérons quelques messages d'erreurs (Macros, 2 items sur une 
même ligne, caractère après un \begindocument, ...)