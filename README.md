# Robot-s-coordination-on-a-Grid

## User documentation

Managing several Robots going from a case to another on a grid  avoiding collision with laws.

To compile you might first install OCaml the `Graphics` package with
```
sudo apt install ocaml
opam install graphics 
```

And then the compile command is 
```
ocamlc -I $(opam var graphics:lib) laws.ml -o ./out/laws
```
Finally, to launch the program, launch 
```
./out/laws
```

Here's the settings you will have to chose once the program launched :

```
Size of grid (number of rows) 
Size of grid (number of columns)
Number of bots
Number of obstacles
Number of steps the simulation lasts
The Law 
```

Concerning the law, you'll have to press the number associated to the law you chose, according to the following chart :

```
0 : NO_LAW
1 : SNAKE
2 : GO_BACK
3 : AVOID
```


## Journal de Bord

### Étape 0 : Création de l'environnement (grille + robots) 

On commence par implémenter la grille (sans dimension graphique pour commencer), on type tous les objets qu'on pense utiliser durant le projet (on modifiera selon les contraintes).

Voici tous les types définis :

![Intro projet 1](./imgs/intro1.png)

On créait toutes les fonctions transverses pour manipuler nos objets sur plusieurs types selon le plus facile à manipuler : 

![Intro projet 2](./imgs/intro2.png)

Une fonction pour afficher la grille (avant d'aborder une dimension graphique au projet plus poussée) : 


![Intro projet 3](./imgs/intro3.png)

On prépare une grille de test dans un main et on éxecute le programme : 


![Pmeière grille](./imgs/prem_exec.png)

On créait les fonctions d'initations aléatoires, dont celle des robots (on a défini en variable globale le nombre de robots au préalable, on rendra ça changeable par l'utilisateur à la fin). Ici on vérifie que le nombre de robots et le nombre d'obstacles ne dépasse pas le nombre de cases, sinon on aura forcément un problème de superposition à l'initation.


![Système de manipulation de l'énumération OCaml](./imgs/init_bot.png)

On teste pour `nb_bot = 2` :


![Initialisation Robot resultat 1](./imgs/init_bot_res1.png)


![Initialisation Robot resultat 2](./imgs/init_bot_res2.png)


![Initialisation Robot resultat 3](./imgs/init_bot_res3.png)

Même si c'est pour plus tard, on duplique ce code pour les obstacles, et on définit `nb_obs = 1` :


![Initialisation Obstacle resultat 1](./imgs/init_obs_res1.png)


![Initialisation Obstacle resultat 2](./imgs/init_obs_res2.png)


![Initialisation Obstacle resultat 3](./imgs/init_obs_res3.png)






### Étape 1 : Sans Loi 

Pour le déplacement sans loi, on doit donc viser le chemin le plus rapide. On récupère donc pour implémenter tout ça l'algorithme de Pathfinding A* dont on trouve une implémentation en OCaml [en ligne](http://decapode314.free.fr/dev/gen/a-star.html), on se permettra de l'utiliser car la dimension algorithmique du projet n'est pas la partie où l'on doit concentrer notre temps. Nous l'adaptons au projet (nos objets et nos types) et la voici opérationnelle !

![Algorithme A star adapté](./imgs/A_star.png)

### Puis le serpent

Une fois notre algorithme adapté, on peut s'occuper d'une fonction qui va prendre en paramètre la grille, l'identifiant du robot à déplacer, la loi de déplacement et déléguer à des fonctions qui vont calculer la prochaine case selon la loi. 

![Fonctions calcul nouvelles cases](./imgs/ncs.png)

On fini par reprendre notre fonction qui place les `n` robots pour leur attribuer `n` cases objectifs (2 coordonnées).

![Initialisation Goals](./imgs/init_goal.png)

On créait une fonciton qui permet de renouveler les objectifs des robots lorsqu'ils atteignent leurs précédents :

![Renouveau Goals](./imgs/new_goal.png)

On créait une fonction qui permet de voir toutes les prochaines cases enregistrées dans le tableau d'intentions et mesure à chaque tour le nombre de conflits :

![Compte conflits](./imgs/cpt_conflit.png)

On créait une fonction qui applique la recherche de nouvelles case à tous les robots du pltaeau et mets à jour le tableau d'ambition de prochaine cases :

![Tour des robots](./imgs/tour_bots.png)

(Pour l'instant on ne gère pas les conflits, juste on fige les robots).

Il nous reste juste à créer une fonction qui permettra d'agencer toutes celles vu au dessus pour mettre en place toute la simulation :

![Colonne vertébrale de la simulation](./imgs/spine.png)

Et voici notre première simulation test avec les paramètres renseigné en bas de l'image, dans le compte rendu statistique !

![Première simluation !](./imgs/simu1.png)

(La moyenne ci dessus a été faite avec un mauvais calcul (du local pour le global). Cela a entre temps été réglé. 

On essaye avec la Loi `SNAKE` :

![Deuxième Simluation !](./imgs/simu2.png)

### Étape 3 : modifier l'environnement

On l'a déjà intégré au projet dans le developpement, c'est plus simple de partir et construire le projet avec des variables plutôt que de partir dans le concret puis en suite devoir recréer de l'abstraction, ainsi, cette étape est déjà résolue, voici un exemple de sa fonctionnalité avec la fonction `user_input` qui permet à l'utilisateur de définir sa propre partie :

La fonction `user_input` :

![Fonction UI terminal de commande !](./imgs/input.png)

Et voici le résultat maléable obtenu ! Les obstacles sont déjà compatibles avec A*, nous l'avions prévu dans l'étape 1.

![Simulation avec input et modification !](./imgs/user1.png)

![Simulation avec input et modification pt2 !](./imgs/user2.png)

On constate qu'on a très peu de robot qui ont atteint leur cible, on peut imaginer que c'est parce que le nombre de coups à leur disposition est similaire aux dimensions de la grille, ils n'ont pas le temps, de l'explorer en diagonal.

### Étape 2 : Vos propres lois

Et pour conclure le projet, voici les 2 lois que nous nous porposons d'implémenter :

La loi `GO_BACK` (id = 2) qui fait juste remonter à un robot sa piste pour faire avancer l'autre. Evidemment cette loi semble avoir ses limites très clairement si les deux robots se trouvent dans un tunnel.

Ainsi que la loi `AVOID` (id = 3) qui consiste à essayer de décaler les 2 robots d'1 et de -1 sur l'axe des y. Assez clairement, cette technique sera très peu efficace si les 2 robots sont bloqués par des murs à leur gauche et à leur droite.

Implémentons les :

![Loi GO_BACK](./imgs/go_back.png)

![Loi AVOID](./imgs/avoid.png)






