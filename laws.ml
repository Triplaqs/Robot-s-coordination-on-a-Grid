open Random;;
open Sys;;
open Printf;;
open Array;;
open Graphics;;
open Bool;;

(*compilation avec ocamlc -I $(opam var graphics:lib) laws.
ml -o ./out/laws*)

(*================================================ GRILLE SIMULATION ===================================================================*)

type case = R of int | V | O;; 
(*une case peut être vide (V), contenir un robot (R avec son numéro id), ou être un obstacl (O)*)
(*Peut être plus tard pour une case spéculative on pourra faire un type case Array avec les différentes possibilités*)
type grille = case array array;; (*on implémentera la grille comme matrice de cases (logique)*)
type loi = NO_LAW | SNAKE;; (*arbitrairement on définira dans cet ordre leurs indices ; 
respectivement : 0 | 1      |        2     |   3    |   4      *)
type track_bot = int array;; (*on définit une liste qui par exemple pour le robot i, donne ses coordonées : x = t.(i) et  y = t.(i+1)*)

let n_Grid = 5;; (*Pour le début & tests on fera une petite grille non carrée, pour voir les problèmes d'asymétrie*)
let m_Grid = 6;;
let nb_bot = 4;; (*nombre robot*)
let nb_obs = 0;; (*nombre obstacle*)
let cpt_conflit = ref 0;; (*pointeur du compteur de conflits*)
let list_bots = Array.make (2*nb_bot) 0;; (*position des bots*)
let nc_bots = Array.make (2*nb_bot) 0;;   (*position des prochaines cases des bots*)
let goal_bots = Array.make (2*nb_bot) 0;; (*objectif des bots*)



(*============================================== PARAMÈTRAGE DES FONCTIONS DE TRANSFERT ===============================================================*)

(*Fonction valeur absolue*)
let ab (z:int) :int = 
  if z <=0 then -z else z;;

(*renvoie l'id associé à chaque état de case*)
let case_to_int (c:case) :int = 
  match c with
    R(i) -> i | V -> 0 | O -> -1;;

(*et inversement*)
let int_to_case (i:int) :case = 
  match i with
    0 -> V | -1 -> O | i -> if i<= nb_bot then R(i) else failwith "input insensé";;

(*renvoie un string de chaque case*)
let case_to_string (c:case) :string = 
  match c with
    R(i) -> "R:"^string_of_int(i) | V -> " V " | O -> "[O]";;

(*renvoie un string de chaque loi*)
let loi_to_string (l:loi) :string = 
  match l with
    NO_LAW -> "NO_LAW" | SNAKE -> "SNAKE";;

(*prend un int et renvoie une loi*)
let int_to_loi (i:int) :loi =
  match i with 
  | 0 -> NO_LAW | 1 -> SNAKE | _ -> failwith "input insensé";;


(*============================================== PARTIE GRAPHIQUE ===============================================================*)

(*fonction affichage case pour épurer le code*)
let print_case (c:case) :unit =
  print_string (case_to_string c);;

(*AFFICHAGE GRILLE DEBUG*)      
let affiche_grid (g:grille) :unit = 
  (*commande pour clear le terminal pour une meilleure visibilité : let _ = Sys.command "clear" in*)
  print_string "\nGrille :\n";
  for i= 0 to n_Grid -1 do
    for j = 0 to m_Grid -1 do
      print_string "|";print_case g.(i).(j);
    done;
    print_string "|\n"
  done;
  print_string "\n";;

(*AFFICHAGE GRILLE FENETRE*)
let fenetre_grille (g:grille) :unit = 
  ();;
  
  (*open_graph "";;*)
  (*make_image (mat)*)


(*============================================== PARAMÈTRAGE DES LOIS ===============================================================*)


(*NO_LAW = SANS LOI*)
(*on va utiliser une implémentation de A* en Ocaml trouvée en ligne : http://decapode314.free.fr/dev/gen/a-star.html
pour représenter le plus court chemin des agent sans loi*)

(*---------------------------------- A STAR ---------------------------*)
type node = int * int;;
type cost = float;;
type 'a map = 'a array array;;
type heuristic = node -> node -> cost;;

type path = node list;;
type path_cost = cost;;

(*On prend la distance Euclidienne comme Euristique*)
let heu ((x1, y1): node) ((x2, y2): node) :float =
  let x = x2 - x1 in
  let y = y2 - y1 in
  sqrt (float_of_int (x * x + y * y));;




let rec a_star (map : case map) (start:node) (goal:node) =
  let w = Array.length map.(0) in
  let h = Array.length map in
  let dirs = [ (1, 0, 1.0); (0, 1, 1.0); (-1, 0, 1.0); (0, -1, 1.0); ] in
  let rec search queue closed =
    match queue with
    | [] -> []  (* no path found *)
    | (current, path, g_cost) :: rest ->
      if current = goal then List.rev (current :: path)  (* return *)
      else if List.mem current closed then search rest closed
      else
        let neighbors =
          let x, y = current in
          List.map (fun (dx, dy, c) -> (x + dx, y + dy, c)) dirs
        in
        let neighbors =
          neighbors
            |> List.filter (fun (x, y, _) -> x >= 0 && y >= 0 && x < w && y < h)
            |> List.filter (fun (x, y, _) -> map.(y).(x) = (int_to_case 0))  (*0 -> int_to_case 0*)
        in
        let new_paths =
          List.map (fun (x, y, cost) ->
            ((x, y), current :: path, g_cost +. cost)
          ) neighbors
        in
        let queue =
          List.sort (fun (p1, _, g1) (p2, _, g2) ->
            Stdlib.compare
              (g1 +. heu p1 goal)
              (g2 +. heu p2 goal)
          ) (List.rev_append new_paths rest)
        in
        search queue (current :: closed)
  in
  search [(start, [], 0.0)] [];;

(*---------------------------------------------------------------------*)

(*NO LAW*)
(*prend une position et un identifiant robot et retourne la prohcaine case selon la loi SANS LOI*)
let nolaw_nc (g:grille) (id:int) :int*int = 
  let di, dj = list_bots.(2*(id-1)), list_bots.(2*id - 1) in
  let gi, gj = goal_bots.(2*(id-1)), goal_bots.(2*id - 1) in
  match a_star g (di, dj) (gi, gj) with
  | _ :: (ni, nj) :: _ -> (ni, nj)
  | [_] -> (di, dj)  (* déjà destination*)
  | [] -> failwith "Aucun chemin vers la destination";;

(*SNAKE*)
(*prend une position et retourne la prohcaine case selon le circuit SNAKE*)
(*on s'inspire du circuit vu dans le cours, les virages de remontéeset la colonne de descentes à droite, on généralise à n x n*)
let snake_nc (g:grille) (id:int) :int*int = 
  let i, j = list_bots.(2*(id-1)), list_bots.(2*id - 1) in
  if (((j = 0) || (j = m_Grid - 1)) && (i <> 0 ))then (i-1, j) else 
    if i mod 2 = 0 then
      if j < m_Grid - 1 then (i, j + 1) else (i + 1, j)
    else
      if j > 0 then (i, j - 1) else (i + 1, j);;

(*CALCUL PROCHAINE CASE SELON LOI*)

(*Fonction qui prend un robot, sa loi, et donne sa prochaine position*)
let next_case (g:grille) (i:int) (l:loi) :int*int = 
  match l with
  | NO_LAW -> (nolaw_nc g i);
  | SNAKE ->  (snake_nc g i);; (*placeholder*)



(*========================================== SET UP MANCHE ET TOUT =======================================================*)

(*on paramètre n robots sur la grille*)
let setup_rand_bots (g:grille) :unit = 
  if (nb_bot + nb_obs) > (n_Grid * m_Grid) then failwith "trop d'items pour pas assez de cases (baissez le nombre d'items ou augmentez les dimensions de la grille)" else
  for k = 0 to (nb_bot - 1) do
    let i = ref (Random.int n_Grid) in
    let j = ref (Random.int m_Grid) in
    while g.(!i).(!j) <> V do
      i := Random.int n_Grid;
      j := Random.int m_Grid; 
      list_bots.(2*k)<- !i;
      list_bots.(2*k+1)<- !j;
    done;
    g.(!i).(!j) <- R(k+1);
  done;;

(*identiquement on paramètres les n goals des n bots*)
let setup_rand_goals (g:grille) :unit = 
  for k = 0 to (nb_bot-1) do
    let i = ref (Random.int n_Grid) in
    let j = ref (Random.int m_Grid) in
    while g.(!i).(!j) = O do
      i := Random.int n_Grid;
      j := Random.int m_Grid; 
      goal_bots.(2*k) <- !i;
      goal_bots.(2*k+1)<- !j;
    done;
  done;;

(*on paramètre n obstacles sur la grille*)
let setup_rand_obst (g:grille) :unit = 
  if (nb_bot + nb_obs) > (n_Grid * m_Grid) then failwith "trop d'items pour pas assez de cases (baissez le nombre d'items ou augmentez les dimensions de la grille)" else
  for k = 0 to (nb_obs-1) do
    let i = ref (Random.int n_Grid) in
    let j = ref (Random.int m_Grid) in
    while g.(!i).(!j) <> V do
      i := Random.int n_Grid;
      j := Random.int m_Grid;
    done;
    g.(!i).(!j) <- O;
  done;;

(*on vérifie qu'aucune case n'est isolée *)
(*en fait je crois qu'on le fera pas*)
(*ça devrait se faire à travers l'algo du plus court chemin*)


(*========================================== LANCEMENT & GESTION UTILISATEUR =======================================================*)


(*Si des robots sont arrivés à destination, on leur donne une nouvelle destination*)
let check_goals (g:grille) :unit = 
  for k = 0 to nb_bot -1 do
    if (goal_bots.(2*k) =  list_bots.(2*k)) && (goal_bots.(2*k + 1) =  list_bots.(2*k + 1)) then
      let i = ref (Random.int n_Grid) in
      let j = ref (Random.int m_Grid) in
      while g.(!i).(!j) = O do
        i := Random.int n_Grid;
        j := Random.int m_Grid; 
        goal_bots.(2*k) <- !i;
        goal_bots.(2*k+1)<- !j;
    done;
  done;;

(*Si des robots veulent aller sur la même case, alors on compte les conflits*)
let count_conflits (g:grille) :unit = 
  for k = 0 to nb_bot - 1 do
    for l = 0 to nb_bot - 1 do
      if ((goal_bots.(2*k) =  list_bots.(2*l)) &&
          (goal_bots.(2*k + 1) =  list_bots.(2*k + 1)) &&
          (k <> l)) then
        cpt_conflit := !cpt_conflit + 1;
    done;
  done;;

(*on applique toutes les fonctions du dessus dans un tour des robots du plateau*)
let tour_bots (g:grille) :unit = 
  for k = 0 to nb_bot -1 do
    check_goals g;
    count
  done;
  ();;


(*On initie une manche*)
let init_simulation () :unit = 
  ();;




(*Main du programme = début de l'interface*)
let rec main () :unit = 
  (*print_string "Que voulez vous faire ? \n";
  let r = read_int () in
  match r with
  | 1 -> tournoi_perso ()
  | 2 -> feats()
  | _ -> print_string "numéro inconnu : réessayez\n"; main ();;*)
  
  let g = make_matrix n_Grid m_Grid V in
  setup_rand_obst g;
  setup_rand_bots g;
  affiche_grid g;
  let r = a_star g (0, 0) (5, 4) in
  (match r with
   | [] -> print_endline "Aucun chemin trouve."
   | [_] -> print_endline "Le robot est deja a destination."
   | _start :: (row, col) :: _ ->
       Printf.printf "Prochaine case : (%d, %d)\n" row col);
  ();;



(*Random.self_init ();*) (*on enlève pour toujours avoir le même résultat comme demandé*)
main ();;


(*
Graphics : https://ocaml.org/manual/4.03/libref/Graphics.html
Sujet : https://drive.google.com/file/d/1umoNl7hAfEzVDKHKF0mcoK2_rmIL2xct/view 
Cours (slide 56) : https://drive.google.com/file/d/1p1Ys0FKhWHQel1KUzEM5rNuOKv9r6ywY/view
Page UE : https://sites.google.com/view/hai716i?pli=1&authuser=0
A* OCaml : http://decapode314.free.fr/dev/gen/a-star.html

github Projet : https://github.com/Triplaqs/Robot-s-coordination-on-a-Grid/blob/main/README.md


*)