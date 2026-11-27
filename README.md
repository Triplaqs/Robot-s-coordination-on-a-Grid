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

## Journal de Bord

### Étape 1.1 : Sans Loi 

On commence par implémenter la grille (sans dimension graphique pour commencer), on type tous les objets qu'on pense utiliser durant le projet (on modifiera selon les contraintes).\





