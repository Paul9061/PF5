# README - Partie Graphique du Projet PF5

Ce fichier explique comment tester la partie graphique de l'interpréteur développé dans ce projet. Les commandes suivantes permettent de visualiser les déplacements du robot dans une fenêtre graphique, en fonction de différents programmes.

## Commandes de Test

### Structure générale de la commande
```bash
 dune exec interp -- [OPTIONS]
```
- `dune exec interp --` : Lance l'interpréteur graphique.
- `[OPTIONS]` : Spécifie les paramètres pour la simulation.

### Exemple de commandes

#### Programme 1
```bash
dune exec interp -- -abs -100 -100 200 300 -cr -size 600 600 -prog 1
```
- **`-abs -100 -100 200 300`** : Affiche un rectangle de position initiale pour le robot, délimité par les coordonnées minimales et maximales suivantes :
  - `x_min = -100`, `y_min = -100`
  - `x_max = 200`, `y_max = 300`
- **`-cr`** : Affiche la position du robot sous forme de points successifs.
- **`-size 600 600`** : Définit une fenêtre graphique de 600x600 pixels.
- **`-prog 1`** : Exécute le **programme 1**.

#### Programme 2
```bash
dune exec interp -- -abs -100 -100 200 300 -cr -size 600 600 -prog 2
```
- Identique à la commande précédente, mais exécute le **programme 2**.

#### Programme 3
```bash
dune exec interp -- -abs -100 -100 200 300 -cr -size 600 600 -prog 3
```
- Identique à la commande précédente, mais exécute le **programme 3**.

## Explications supplémentaires

### Options principales
- **`-abs X_MIN Y_MIN X_MAX Y_MAX`** : Définit la zone d'affichage initiale dans laquelle le robot évolue.
- **`-cr`** : Active l'affichage des points représentant les positions successives du robot.
- **`-size WIDTH HEIGHT`** : Fixe les dimensions de la fenêtre graphique.
- **`-prog N`** : Indique le programme (parmi les trois prédéfinis) que l'interpréteur doit exécuter.

## Tester l'Interpréteur
- Exécutez une des commandes ci-dessus dans votre terminal.
- Une fenêtre graphique s'ouvrira pour visualiser les déplacements du robot selon les paramètres spécifiés.

### Remarque
Assurez-vous que la position initiale spécifiée avec `-abs` inclut toujours l'origine (0, 0), sinon une exception sera levée.

---

Pour toute question ou problème, consultez l'équipe enseignante ou la documentation du projet.

