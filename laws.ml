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
type loi = NO_LAW  | SNAKE | GO_BACK | AVOID  ;; (*arbitrairement on définira dans cet ordre leurs indices ; 
respectivement : 0 | 1     |    2    |   3    *)
type track_bot = int array;; (*on définit une liste qui par exemple pour le robot i, donne ses coordonées : x = t.(i) et  y = t.(i+1)*)

let n_Grid = ref 6;; (*Pour le début & tests on fera une petite grille non carrée, pour voir les problèmes d'asymétrie*)
let m_Grid = ref 6;;
let nb_bot = ref 4;; (*nombre robot*)
let nb_obs = ref 0;; (*nombre obstacle*)
let cpt_conflit = ref 0;; (*pointeur du compteur de conflits*)
let list_bots = Array.make (2*(!nb_bot)) 0;; (*position des bots*)
let nc_bots = Array.make (2*(!nb_bot)) 0;;   (*position des prochaines cases des bots*)
let goal_bots = Array.make (2*(!nb_bot)) 0;; (*objectif des bots*)
let tmps = ref 4;; (*on définit un temps fixe de déroulé de simulation*)
let cpt_goal = ref 0;; (*on compte le nombre de goals*)
let loi_donnee = ref NO_LAW;; (*loie choisie par défaut*)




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
    0 -> V | -1 -> O | i -> if i<= !nb_bot then R(i) else failwith "input insensé";;

(*renvoie un string de chaque case*)
let case_to_string (c:case) :string = 
  match c with
    R(i) -> "R:"^string_of_int(i) | V -> " V " | O -> "[O]";;

(*renvoie un string de chaque loi*)
let loi_to_string (l:loi) :string = 
  match l with
    NO_LAW -> "NO_LAW" | SNAKE -> "SNAKE" | GO_BACK -> "GO_BACK" | AVOID -> "AVOID";;

(*prend un int et renvoie une loi*)
let int_to_loi (i:int) :loi =
  match i with 
  | 0 -> NO_LAW | 1 -> SNAKE | 2 -> GO_BACK | 3 -> AVOID | _ -> failwith "input insensé";;


(*============================================== PARTIE GRAPHIQUE ===============================================================*)

(*fonction affichage case pour épurer le code*)
let print_case (c:case) :unit =
  print_string (case_to_string c);;

(*AFFICHAGE GRILLE DEBUG*)      
let affiche_grid (g:grille) :unit = 
  (*commande pour clear le terminal pour une meilleure visibilité : let _ = Sys.command "clear" in*)
  print_string "\nGrille :\n";
  for i= 0 to !n_Grid -1 do
    for j = 0 to !m_Grid -1 do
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

let affiche_stats () :unit = 
  print_string "Résumé de la simulation :\n";
  print_string "Dimensions de la grille : "; print_int !n_Grid; print_string " x "; print_int !m_Grid; print_string " ; Nombre de coups par simulation : "; print_int !tmps;
  print_string "\nNombre de robots : "; print_int !nb_bot; print_string " ; Nombre d'obstacles : "; print_int !nb_obs;
  print_string "\nLoi utilisée : "; print_string (loi_to_string !loi_donnee);
  print_string "\nNombre de conflits calculé : "; print_int (!cpt_conflit); 
  print_string "\nNombre d'objectifs réussis : "; print_int (!cpt_goal); 
  if !cpt_goal = 0 then print_string "\nAucun objectif n'a été atteint par les robots.\n" else (
  print_string "\nNombre de coups moyens par objectif atteint : "; print_float ((Float.of_int !tmps) *. (Float.of_int !nb_bot) /. (Float.of_int (!cpt_goal))); print_string "\n");;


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
  if (((j = 0) || (j = !m_Grid - 1)) && (i <> 0 ))then (i-1, j) else 
    if i mod 2 = 0 then
      if j < !m_Grid - 1 then (i, j + 1) else (i + 1, j)
    else
      if j > 0 then (i, j - 1) else (i + 1, j);;

(*GO_BACK*)
(*fait un pas en arrière*)
let goback_nc (g:grille) (id:int) :int*int =
  if id = 1 then (
    let i = list_bots.(2*(id-1)) in
    let j = list_bots.(2*(id-1)+1) in
    let ni, nj = nolaw_nc g id in
    (2*i-ni, 2*j-nj)
  ) else
    nolaw_nc g id;;

(*AVOID*)
(*fais un pas de coté pour esperer contourner le problème*)
let avoid_nc (g:grille) (id:int) :int*int =
  let i = list_bots.(2*(id-1)) in
  let j = list_bots.(2*(id-1)+1) in
  if id = 1 && g.(i-1).(j) = V then (i-1, j)
  else if id = 2 && g.(i+1).(j) = V then (i+1, j)
  else nolaw_nc g id;;

(*CALCUL PROCHAINE CASE SELON LOI*)

(*Fonction qui prend un robot, sa loi, et donne sa prochaine position*)
let next_case (g:grille) (i:int) (l:loi) :int*int = 
  match l with
  | NO_LAW  -> (nolaw_nc g i);
  | SNAKE   -> (snake_nc g i); (*placeholder*)
  | GO_BACK -> (goback_nc g i);
  | AVOID   -> (avoid_nc g i);;



(*========================================== SET UP MANCHE ET TOUT =======================================================*)

(*on paramètre n robots sur la grille*)
let setup_rand_bots (g:grille) :unit = 
  if (!nb_bot + !nb_obs) > (!n_Grid * !m_Grid) then failwith "trop d'items pour pas assez de cases (baissez le nombre d'items ou augmentez les dimensions de la grille)" else
  for k = 0 to (!nb_bot - 1) do
    let i = ref (Random.int !n_Grid) in
    let j = ref (Random.int !m_Grid) in
    while g.(!i).(!j) <> V do
      i := Random.int !n_Grid;
      j := Random.int !m_Grid; 
    done;
    list_bots.(2*k)<- !i;
    list_bots.(2*k+1)<- !j;
    g.(!i).(!j) <- R(k+1);
  done;;

(*identiquement on paramètres les n goals des n bots*)
let setup_rand_goals (g:grille) :unit = 
  for k = 0 to (!nb_bot-1) do
    let i = ref (Random.int !n_Grid) in
    let j = ref (Random.int !m_Grid) in
    while g.(!i).(!j) = O do
      i := Random.int !n_Grid;
      j := Random.int !m_Grid; 
    done;
    goal_bots.(2*k) <- !i;
    goal_bots.(2*k+1)<- !j;
  done;;

(*on paramètre n obstacles sur la grille*)
let setup_rand_obst (g:grille) :unit = 
  if (!nb_bot + !nb_obs) > (!n_Grid * !m_Grid) then failwith "trop d'items pour pas assez de cases (baissez le nombre d'items ou augmentez les dimensions de la grille)" else
  for k = 0 to (!nb_obs-1) do
    let i = ref (Random.int !n_Grid) in
    let j = ref (Random.int !m_Grid) in
    while g.(!i).(!j) <> V do
      i := Random.int !n_Grid;
      j := Random.int !m_Grid;
    done;
    g.(!i).(!j) <- O;
  done;;

(*on vérifie qu'aucune case n'est isolée *)
(*en fait je crois qu'on le fera pas*)
(*ça devrait se faire à travers l'algo du plus court chemin*)


(*========================================== LANCEMENT & GESTION UTILISATEUR =======================================================*)


(*Si des robots sont arrivés à destination, on leur donne une nouvelle destination*)
let check_goals (g:grille) :unit = 
  for k = 0 to !nb_bot -1 do
    if ((goal_bots.(2*k) =  list_bots.(2*k)) && (goal_bots.(2*k + 1) =  list_bots.(2*k + 1))) then (
      let i = ref (Random.int !n_Grid) in
      let j = ref (Random.int !m_Grid) in
      while g.(!i).(!j) = O do
        i := Random.int !n_Grid;
        j := Random.int !m_Grid; 
      done;
      goal_bots.(2*k) <- !i;
      goal_bots.(2*k+1)<- !j;
      cpt_goal := !cpt_goal + 1;)
  done;;

(*Si des robots veulent aller sur la même case, alors on compte les conflits*)
let count_conflits (g:grille) :unit = 
  for k = 0 to !nb_bot - 1 do
    for l = 0 to !nb_bot - 1 do
      if ((goal_bots.(2*k) =  list_bots.(2*l)) &&
          (goal_bots.(2*k + 1) =  list_bots.(2*l + 1)) &&
          (k <> l)) then
        cpt_conflit := !cpt_conflit + 1;
    done;
  done;;

(*fonction qui renvoie si un robot est en conflit*)
let is_bot_conflit (id:int) :bool = 
  let rb = ref false in
  for l = 0 to !nb_bot - 1 do
      if ((nc_bots.(2*(id-1)) =  nc_bots.(2*l)) &&
          (nc_bots.(2*(id-1) + 1) =  nc_bots.(2*l + 1)) &&
          ((id-1) <> l)) then 
            rb := true;
  done;
  !rb;;



(*on applique toutes les fonctions du dessus dans un tour des robots du plateau*)
let tour_bots_previsions (g:grille) (l:loi) :unit = 
  for k = 0 to !nb_bot -1 do
    let i, j = next_case g (k+1) l in
    nc_bots.(2*k) <- i;
    nc_bots.(2*k+1) <- j;
  done;
  check_goals g;
  count_conflits g;
  ();;

(*On fait le tour de tous les robots et on les avance*)
let tour_bots_avance (g:grille) (l:loi) :unit =
  for k = 0 to !nb_bot -1 do
    if is_bot_conflit (k+1) then () else (
      list_bots.(2*k)     <- nc_bots.(2*k);
      list_bots.(2*k + 1) <- nc_bots.(2*k+1);
    )
  done;
  ();;

(*On met effectivement la grille à jour après notre algo fonctionnel sur liste !*)
let update_grid (g:grille) :unit = 
  for i = 0 to !n_Grid -1 do
    for j = 0 to !m_Grid -1 do
      match g.(i).(j) with
      | R(_) -> g.(i).(j) <- V
      | _ -> ();
    done;
  done;
  for k = 0 to !nb_bot -1 do
    g.(list_bots.(2*k)).(list_bots.(2*k + 1)) <- R(k+1);
  done;;


(*UI terminal de commande*)
let user_input () :unit = 
  print_string "Entrez un nombre de lignes pour la grille : \n";
  n_Grid := read_int ();
  print_string "Entrez un nombre de colomnes pour la grille : \n";
  m_Grid := read_int ();
  print_string "Entrez un nombre de robots pour la simulation : \n";
  nb_bot := read_int ();
  print_string "Entrez un nombre d'obstacles pour la simulation : \n";
  nb_obs := read_int ();
  print_string "Entrez un nombre de mouvements pour la durée de la simulation : \n";
  tmps := read_int ();
  print_string "Entrez une loi la simulation : \nSelon le code suivant :\n0 : NO_LAW\n1 : SNAKE\n2 : GO_BACK\n3 : AVOID\n";
  let li = read_int () in
  loi_donnee := int_to_loi li;;


(*On initie une manche*)
let init_simulation () :unit = 
  let g = make_matrix !n_Grid !m_Grid V in
  setup_rand_obst g;
  setup_rand_bots g;
  setup_rand_goals g;
  for i= 0 to !tmps -1 do
    tour_bots_previsions g !loi_donnee;
    tour_bots_avance g !loi_donnee;
    update_grid g;
    affiche_grid g;
  done;
  ();;




(*Main du programme = début de l'interface*)
let rec main () :unit = 
  user_input ();
  init_simulation ();
  affiche_stats ();;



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