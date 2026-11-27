open Random;;
open Sys;;
open Printf;;
open Array;;
open Graphics;;

(*compilation avec ocamlc -I $(opam var graphics:lib) laws.
ml -o ./out/laws*)

(*================================================ GRILLE SIMULATION ===================================================================*)

type case = R of int | V | O;; 
(*une case peut être vide (V), contenir un robot (R avec son numéro id), ou être un obstacl (O)*)
(*Peut être plus tard pour une case spéculative on pourra faire un type case Array avec les différentes possibilités*)
type grille = case array array;; (*on implémentera la grille comme matrice de cases (logique)*)
type loi = NO_LAW | SNAKE;; (*arbitrairement on définira dans cet ordre leurs indices ; 
respectivement : 0 | 1      |        2     |   3    |   4      *)

let n_Grid = 5;; (*Pour le début & tests on fera une petite grille non carrée, pour voir les problèmes d'asymétrie*)
let m_Grid = 6;;
let nb_bot = 2;; (*nombre robot*)
let nb_obs = 1;; (*nombre obstacle*)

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


(*Lancement d'une partie entre 2 joueurs*)
(*
let debut_partie (s:score) (j1:strat) (j2:strat) :unit = 
    let sc1 = ref 0 in 
    let sc2 = ref 0 in 
    let cpt= ref 0 in
    let test_st = ref (-1) in
    let undecided_cpt = ref (-1) in
    let undecided_strat = ref 0 in
    let p = Array.make 400 C in (**)
    while !cpt <= 200 do 
      partie p s j1 j2 sc1 sc2 cpt test_st undecided_cpt undecided_strat;
      if (!feat2 = 0) then (cpt:= !cpt + 1) else (cpt := !cpt -1);  (*ajout de la feature nouveau Horizon*)
    done; 
    s.(strat_to_int j1)<- s.(strat_to_int j1) + !sc1;
    s.(strat_to_int j2)<- s.(strat_to_int j2) + !sc2;;
*)

(*========================================== LANCEMENT & GESTION UTILISATEUR =======================================================*)

(*on paramètre n robots sur la grille*)
let setup_rand_bots (g:grille) :unit = 
  if (nb_bot + nb_obs) > (n_Grid * m_Grid) then failwith "trop d'items pour pas assez de cases (baissez le nombre d'items ou augmentez les dimensions de la grille)" else
  for k = 1 to nb_bot do
    let i = ref (Random.int n_Grid) in
    let j = ref (Random.int m_Grid) in
    while g.(!i).(!j) <> V do
      i := Random.int n_Grid;
      j := Random.int m_Grid; 
    done;
    g.(!i).(!j) <- R(k);
  done;;

let setup_rand_obst (g:grille) :unit = 
  if (nb_bot + nb_obs) > (n_Grid * m_Grid) then failwith "trop d'items pour pas assez de cases (baissez le nombre d'items ou augmentez les dimensions de la grille)" else
  for k = 1 to nb_obs do
    let i = ref (Random.int n_Grid) in
    let j = ref (Random.int m_Grid) in
    while g.(!i).(!j) <> V do
      i := Random.int n_Grid;
      j := Random.int m_Grid; 
    done;
    g.(!i).(!j) <- O;
  done;;


(*
(*Lancement du tournoi qui va contenir toutes les parties entre chaque joueur*)
let tournoi () :unit = 
    let sco = Array.make nb_s 0 in (*on énumère tous les affrontements car le dénombrement est trop spécifique à généraliser*)
    (*avec ALL_D*)
    debut_partie sco ALL_D RANDOM;        (*affiche_score sco;*)
    debut_partie sco ALL_D TIT_FOR_TAT;   
    debut_partie sco ALL_D TESTER;        
    debut_partie sco ALL_D JOSS;        
    debut_partie sco ALL_D CHILD;        
    debut_partie sco ALL_D UNDECIDED;          
    (*avec RANDOM*)                       
    debut_partie sco RANDOM TIT_FOR_TAT;  
    debut_partie sco RANDOM TESTER;       
    debut_partie sco RANDOM JOSS;  
    debut_partie sco RANDOM CHILD; 
    debut_partie sco RANDOM UNDECIDED;         
    (*Avec TIT_FOR_TAT*)                  
    debut_partie sco TIT_FOR_TAT TESTER;  
    debut_partie sco TIT_FOR_TAT JOSS;    
    debut_partie sco TIT_FOR_TAT CHILD; 
    debut_partie sco TIT_FOR_TAT UNDECIDED;  
    (*avec TESTER*)                       
    debut_partie sco TESTER JOSS;    
    debut_partie sco TESTER CHILD; 
    debut_partie sco TESTER UNDECIDED;
    (*avec JOSS*)
    debut_partie sco JOSS CHILD; 
    debut_partie sco JOSS UNDECIDED;
    (*avec CHILD*)             
    debut_partie sco CHILD UNDECIDED;

    print_string "\n\nRÉSULTATS :\n";
    for i=0 to nb_s -1 do
      print_string ("Le joueur avec la stratégie " ^ (strat_to_string (int_to_strat i))^" termine le tournoi avec un score de "); print_int sco.(i); print_string "!!\n";
    done;;

(*interface de choix des modifications de l'étape 4*)
let feats () :unit = 
  print_string "Voulez-vous activer la fonction Bruit ? Entrez 0 pour non et 1 pour oui\n";
  feat1 := read_int ();
  print_string "Voulez-vous activer la fonction Horizon Inconnu ? Entrez 0 pour non et 1 pour oui\n";
  feat2 := read_int ();
  if !feat2 = 1 then print_string "\nChoisissez la probabilité de fin en pourcentage (w/100) :\n";
  w := read_int ();
  tournoi ();;

(*Tournoi individuel*)
let rec tournoi_perso () :unit = 
  print_string "Quelle stratégie voulez comme Joueur 1 ? Entrez le nombre adapté :\nALL_D       : 0\nRANDOM      : 1\nTIT_FOR_TAT : 2\nTESTER      : 3\nJOSS        : 4\nCHILD       : 5\nUNDECIDED   : 6\n";
  let rj1 = read_int () in
  print_string "Quelle stratégie voulez comme Joueur 2 ? Entrez le nombre adapté :\nALL_D       : 0\nRANDOM      : 1\nTIT_FOR_TAT : 2\nTESTER      : 3\nJOSS        : 4\nCHILD       : 5\nUNDECIDED   : 6\n";
  let rj2 = read_int () in
  print_string "\n... échange en cours...\n\n";
  let sco = Array.make nb_s 0 in
  debut_partie sco (int_to_strat rj1) (int_to_strat rj2);
  print_string "\n\nRÉSULTATS :\n";
    for i=0 to nb_s - 1 do
      print_string ("Le joueur avec la stratégie " ^ (strat_to_string (int_to_strat i))^" termine le tournoi avec un score de "); print_int sco.(i); print_string "!!\n";
    done;;
  
*)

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
  affiche_grid g;;


Random.self_init ();
main ();;
