
(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

type nat =
| O
| S of nat

(** val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option **)

let option_map f = function
| Some a -> Some (f a)
| None -> None

(** val fst : ('a1 * 'a2) -> 'a1 **)

let fst = function
| (x, _) -> x

(** val snd : ('a1 * 'a2) -> 'a2 **)

let snd = function
| (_, y) -> y

(** val length : 'a1 list -> nat **)

let rec length = function
| [] -> O
| _ :: l' -> S (length l')

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a :: l1 -> a :: (app l1 m)

type comparison =
| Eq
| Lt
| Gt

(** val compOpp : comparison -> comparison **)

let compOpp = function
| Eq -> Eq
| Lt -> Gt
| Gt -> Lt

type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)



module Coq__1 = struct
 (** val add : nat -> nat -> nat **)

 let rec add n0 m =
   match n0 with
   | O -> m
   | S p -> S (add p m)
end
include Coq__1

(** val mul : nat -> nat -> nat **)

let rec mul n0 m =
  match n0 with
  | O -> O
  | S p -> add m (mul p m)

(** val sub : nat -> nat -> nat **)

let rec sub n0 m =
  match n0 with
  | O -> n0
  | S k -> (match m with
            | O -> n0
            | S l -> sub k l)

(** val eqb : nat -> nat -> bool **)

let rec eqb n0 m =
  match n0 with
  | O -> (match m with
          | O -> true
          | S _ -> false)
  | S n' -> (match m with
             | O -> false
             | S m' -> eqb n' m')

(** val leb : nat -> nat -> bool **)

let rec leb n0 m =
  match n0 with
  | O -> true
  | S n' -> (match m with
             | O -> false
             | S m' -> leb n' m')

type positive =
| XI of positive
| XO of positive
| XH

type n =
| N0
| Npos of positive

type z =
| Z0
| Zpos of positive
| Zneg of positive

module type EqLtLe =
 sig
  type t
 end

module type TotalLeBool' =
 sig
  type t

  val leb : t -> t -> bool
 end

module MakeOrderTac =
 functor (O:EqLtLe) ->
 functor (P:sig
 end) ->
 struct
 end

module Nat =
 struct
  (** val pred : nat -> nat **)

  let pred n0 = match n0 with
  | O -> n0
  | S u -> u

  (** val eqb : nat -> nat -> bool **)

  let rec eqb n0 m =
    match n0 with
    | O -> (match m with
            | O -> true
            | S _ -> false)
    | S n' -> (match m with
               | O -> false
               | S m' -> eqb n' m')

  (** val leb : nat -> nat -> bool **)

  let rec leb n0 m =
    match n0 with
    | O -> true
    | S n' -> (match m with
               | O -> false
               | S m' -> leb n' m')

  (** val ltb : nat -> nat -> bool **)

  let ltb n0 m =
    leb (S n0) m

  (** val compare : nat -> nat -> comparison **)

  let rec compare n0 m =
    match n0 with
    | O -> (match m with
            | O -> Eq
            | S _ -> Lt)
    | S n' -> (match m with
               | O -> Gt
               | S m' -> compare n' m')

  (** val max : nat -> nat -> nat **)

  let rec max n0 m =
    match n0 with
    | O -> m
    | S n' -> (match m with
               | O -> n0
               | S m' -> S (max n' m'))

  (** val min : nat -> nat -> nat **)

  let rec min n0 m =
    match n0 with
    | O -> O
    | S n' -> (match m with
               | O -> O
               | S m' -> S (min n' m'))

  (** val divmod : nat -> nat -> nat -> nat -> nat * nat **)

  let rec divmod x y q u =
    match x with
    | O -> (q, u)
    | S x' ->
      (match u with
       | O -> divmod x' y (S q) y
       | S u' -> divmod x' y q u')

  (** val div : nat -> nat -> nat **)

  let div x y = match y with
  | O -> y
  | S y' -> fst (divmod x y' O y')
 end

module Pos =
 struct
  (** val succ : positive -> positive **)

  let rec succ = function
  | XI p -> XO (succ p)
  | XO p -> XI p
  | XH -> XO XH

  (** val add : positive -> positive -> positive **)

  let rec add x y =
    match x with
    | XI p ->
      (match y with
       | XI q -> XO (add_carry p q)
       | XO q -> XI (add p q)
       | XH -> XO (succ p))
    | XO p ->
      (match y with
       | XI q -> XI (add p q)
       | XO q -> XO (add p q)
       | XH -> XI p)
    | XH -> (match y with
             | XI q -> XO (succ q)
             | XO q -> XI q
             | XH -> XO XH)

  (** val add_carry : positive -> positive -> positive **)

  and add_carry x y =
    match x with
    | XI p ->
      (match y with
       | XI q -> XI (add_carry p q)
       | XO q -> XO (add_carry p q)
       | XH -> XI (succ p))
    | XO p ->
      (match y with
       | XI q -> XO (add_carry p q)
       | XO q -> XI (add p q)
       | XH -> XO (succ p))
    | XH ->
      (match y with
       | XI q -> XI (succ q)
       | XO q -> XO (succ q)
       | XH -> XI XH)

  (** val pred_double : positive -> positive **)

  let rec pred_double = function
  | XI p -> XI (XO p)
  | XO p -> XI (pred_double p)
  | XH -> XH

  type mask =
  | IsNul
  | IsPos of positive
  | IsNeg

  (** val succ_double_mask : mask -> mask **)

  let succ_double_mask = function
  | IsNul -> IsPos XH
  | IsPos p -> IsPos (XI p)
  | IsNeg -> IsNeg

  (** val double_mask : mask -> mask **)

  let double_mask = function
  | IsPos p -> IsPos (XO p)
  | x0 -> x0

  (** val double_pred_mask : positive -> mask **)

  let double_pred_mask = function
  | XI p -> IsPos (XO (XO p))
  | XO p -> IsPos (XO (pred_double p))
  | XH -> IsNul

  (** val sub_mask : positive -> positive -> mask **)

  let rec sub_mask x y =
    match x with
    | XI p ->
      (match y with
       | XI q -> double_mask (sub_mask p q)
       | XO q -> succ_double_mask (sub_mask p q)
       | XH -> IsPos (XO p))
    | XO p ->
      (match y with
       | XI q -> succ_double_mask (sub_mask_carry p q)
       | XO q -> double_mask (sub_mask p q)
       | XH -> IsPos (pred_double p))
    | XH -> (match y with
             | XH -> IsNul
             | _ -> IsNeg)

  (** val sub_mask_carry : positive -> positive -> mask **)

  and sub_mask_carry x y =
    match x with
    | XI p ->
      (match y with
       | XI q -> succ_double_mask (sub_mask_carry p q)
       | XO q -> double_mask (sub_mask p q)
       | XH -> IsPos (pred_double p))
    | XO p ->
      (match y with
       | XI q -> double_mask (sub_mask_carry p q)
       | XO q -> succ_double_mask (sub_mask_carry p q)
       | XH -> double_pred_mask p)
    | XH -> IsNeg

  (** val iter : ('a1 -> 'a1) -> 'a1 -> positive -> 'a1 **)

  let rec iter f x = function
  | XI n' -> f (iter f (iter f x n') n')
  | XO n' -> iter f (iter f x n') n'
  | XH -> f x

  (** val compare_cont : comparison -> positive -> positive -> comparison **)

  let rec compare_cont r x y =
    match x with
    | XI p ->
      (match y with
       | XI q -> compare_cont r p q
       | XO q -> compare_cont Gt p q
       | XH -> Gt)
    | XO p ->
      (match y with
       | XI q -> compare_cont Lt p q
       | XO q -> compare_cont r p q
       | XH -> Gt)
    | XH -> (match y with
             | XH -> r
             | _ -> Lt)

  (** val compare : positive -> positive -> comparison **)

  let compare =
    compare_cont Eq

  (** val eqb : positive -> positive -> bool **)

  let rec eqb p q =
    match p with
    | XI p0 -> (match q with
                | XI q0 -> eqb p0 q0
                | _ -> false)
    | XO p0 -> (match q with
                | XO q0 -> eqb p0 q0
                | _ -> false)
    | XH -> (match q with
             | XH -> true
             | _ -> false)

  (** val coq_Nsucc_double : n -> n **)

  let coq_Nsucc_double = function
  | N0 -> Npos XH
  | Npos p -> Npos (XI p)

  (** val coq_Ndouble : n -> n **)

  let coq_Ndouble = function
  | N0 -> N0
  | Npos p -> Npos (XO p)

  (** val coq_land : positive -> positive -> n **)

  let rec coq_land p q =
    match p with
    | XI p0 ->
      (match q with
       | XI q0 -> coq_Nsucc_double (coq_land p0 q0)
       | XO q0 -> coq_Ndouble (coq_land p0 q0)
       | XH -> Npos XH)
    | XO p0 ->
      (match q with
       | XI q0 -> coq_Ndouble (coq_land p0 q0)
       | XO q0 -> coq_Ndouble (coq_land p0 q0)
       | XH -> N0)
    | XH -> (match q with
             | XO _ -> N0
             | _ -> Npos XH)

  (** val iter_op : ('a1 -> 'a1 -> 'a1) -> positive -> 'a1 -> 'a1 **)

  let rec iter_op op p a =
    match p with
    | XI p0 -> op a (iter_op op p0 (op a a))
    | XO p0 -> iter_op op p0 (op a a)
    | XH -> a

  (** val to_nat : positive -> nat **)

  let to_nat x =
    iter_op Coq__1.add x (S O)

  (** val of_succ_nat : nat -> positive **)

  let rec of_succ_nat = function
  | O -> XH
  | S x -> succ (of_succ_nat x)
 end

module Coq_Pos =
 struct
  (** val succ : positive -> positive **)

  let rec succ = function
  | XI p -> XO (succ p)
  | XO p -> XI p
  | XH -> XO XH

  (** val add : positive -> positive -> positive **)

  let rec add x y =
    match x with
    | XI p ->
      (match y with
       | XI q -> XO (add_carry p q)
       | XO q -> XI (add p q)
       | XH -> XO (succ p))
    | XO p ->
      (match y with
       | XI q -> XI (add p q)
       | XO q -> XO (add p q)
       | XH -> XI p)
    | XH -> (match y with
             | XI q -> XO (succ q)
             | XO q -> XI q
             | XH -> XO XH)

  (** val add_carry : positive -> positive -> positive **)

  and add_carry x y =
    match x with
    | XI p ->
      (match y with
       | XI q -> XI (add_carry p q)
       | XO q -> XO (add_carry p q)
       | XH -> XI (succ p))
    | XO p ->
      (match y with
       | XI q -> XO (add_carry p q)
       | XO q -> XI (add p q)
       | XH -> XO (succ p))
    | XH ->
      (match y with
       | XI q -> XI (succ q)
       | XO q -> XO (succ q)
       | XH -> XI XH)

  (** val mul : positive -> positive -> positive **)

  let rec mul x y =
    match x with
    | XI p -> add y (XO (mul p y))
    | XO p -> XO (mul p y)
    | XH -> y

  (** val iter : ('a1 -> 'a1) -> 'a1 -> positive -> 'a1 **)

  let rec iter f x = function
  | XI n' -> f (iter f (iter f x n') n')
  | XO n' -> iter f (iter f x n') n'
  | XH -> f x

  (** val compare_cont : comparison -> positive -> positive -> comparison **)

  let rec compare_cont r x y =
    match x with
    | XI p ->
      (match y with
       | XI q -> compare_cont r p q
       | XO q -> compare_cont Gt p q
       | XH -> Gt)
    | XO p ->
      (match y with
       | XI q -> compare_cont Lt p q
       | XO q -> compare_cont r p q
       | XH -> Gt)
    | XH -> (match y with
             | XH -> r
             | _ -> Lt)

  (** val compare : positive -> positive -> comparison **)

  let compare =
    compare_cont Eq

  (** val iter_op : ('a1 -> 'a1 -> 'a1) -> positive -> 'a1 -> 'a1 **)

  let rec iter_op op p a =
    match p with
    | XI p0 -> op a (iter_op op p0 (op a a))
    | XO p0 -> iter_op op p0 (op a a)
    | XH -> a

  (** val to_nat : positive -> nat **)

  let to_nat x =
    iter_op Coq__1.add x (S O)

  (** val pow : positive -> positive -> positive **)

  let pow x =
    iter (mul x) XH

  (** val min : positive -> positive -> positive **)

  let min p p' =
    match compare p p' with
    | Gt -> p'
    | _ -> p

  (** val max : positive -> positive -> positive **)

  let max p p' =
    match compare p p' with
    | Gt -> p
    | _ -> p'

  (** val of_nat : nat -> positive **)

  let rec of_nat = function
  | O -> XH
  | S x -> (match x with
            | O -> XH
            | S _ -> succ (of_nat x))
 end

module N =
 struct
  (** val succ_double : n -> n **)

  let succ_double = function
  | N0 -> Npos XH
  | Npos p -> Npos (XI p)

  (** val double : n -> n **)

  let double = function
  | N0 -> N0
  | Npos p -> Npos (XO p)

  (** val sub : n -> n -> n **)

  let sub n0 m =
    match n0 with
    | N0 -> N0
    | Npos n' ->
      (match m with
       | N0 -> n0
       | Npos m' ->
         (match Pos.sub_mask n' m' with
          | Pos.IsPos p -> Npos p
          | _ -> N0))

  (** val compare : n -> n -> comparison **)

  let compare n0 m =
    match n0 with
    | N0 -> (match m with
             | N0 -> Eq
             | Npos _ -> Lt)
    | Npos n' -> (match m with
                  | N0 -> Gt
                  | Npos m' -> Pos.compare n' m')

  (** val leb : n -> n -> bool **)

  let leb x y =
    match compare x y with
    | Gt -> false
    | _ -> true

  (** val pos_div_eucl : positive -> n -> n * n **)

  let rec pos_div_eucl a b =
    match a with
    | XI a' ->
      let (q, r) = pos_div_eucl a' b in
      let r' = succ_double r in
      if leb b r' then ((succ_double q), (sub r' b)) else ((double q), r')
    | XO a' ->
      let (q, r) = pos_div_eucl a' b in
      let r' = double r in
      if leb b r' then ((succ_double q), (sub r' b)) else ((double q), r')
    | XH ->
      (match b with
       | N0 -> (N0, (Npos XH))
       | Npos p -> (match p with
                    | XH -> ((Npos XH), N0)
                    | _ -> (N0, (Npos XH))))

  (** val coq_land : n -> n -> n **)

  let coq_land n0 m =
    match n0 with
    | N0 -> N0
    | Npos p -> (match m with
                 | N0 -> N0
                 | Npos q -> Pos.coq_land p q)

  (** val add : n -> n -> n **)

  let add n0 m =
    match n0 with
    | N0 -> m
    | Npos p -> (match m with
                 | N0 -> n0
                 | Npos q -> Npos (Coq_Pos.add p q))

  (** val mul : n -> n -> n **)

  let mul n0 m =
    match n0 with
    | N0 -> N0
    | Npos p -> (match m with
                 | N0 -> N0
                 | Npos q -> Npos (Coq_Pos.mul p q))

  (** val eqb : n -> n -> bool **)

  let eqb n0 m =
    match n0 with
    | N0 -> (match m with
             | N0 -> true
             | Npos _ -> false)
    | Npos p -> (match m with
                 | N0 -> false
                 | Npos q -> Pos.eqb p q)

  (** val ltb : n -> n -> bool **)

  let ltb x y =
    match compare x y with
    | Lt -> true
    | _ -> false

  (** val min : n -> n -> n **)

  let min n0 n' =
    match compare n0 n' with
    | Gt -> n'
    | _ -> n0

  (** val max : n -> n -> n **)

  let max n0 n' =
    match compare n0 n' with
    | Gt -> n0
    | _ -> n'

  (** val div2 : n -> n **)

  let div2 = function
  | N0 -> N0
  | Npos p0 -> (match p0 with
                | XI p -> Npos p
                | XO p -> Npos p
                | XH -> N0)

  (** val pow : n -> n -> n **)

  let pow n0 = function
  | N0 -> Npos XH
  | Npos p0 -> (match n0 with
                | N0 -> N0
                | Npos q -> Npos (Coq_Pos.pow q p0))

  (** val div_eucl : n -> n -> n * n **)

  let div_eucl a b =
    match a with
    | N0 -> (N0, N0)
    | Npos na -> (match b with
                  | N0 -> (N0, a)
                  | Npos _ -> pos_div_eucl na b)

  (** val div : n -> n -> n **)

  let div a b =
    fst (div_eucl a b)

  (** val modulo : n -> n -> n **)

  let modulo a b =
    snd (div_eucl a b)

  (** val shiftr : n -> n -> n **)

  let shiftr a = function
  | N0 -> a
  | Npos p -> Pos.iter div2 a p

  (** val to_nat : n -> nat **)

  let to_nat = function
  | N0 -> O
  | Npos p -> Pos.to_nat p

  (** val of_nat : nat -> n **)

  let of_nat = function
  | O -> N0
  | S n' -> Npos (Pos.of_succ_nat n')
 end

module Z =
 struct
  (** val double : z -> z **)

  let double = function
  | Z0 -> Z0
  | Zpos p -> Zpos (XO p)
  | Zneg p -> Zneg (XO p)

  (** val succ_double : z -> z **)

  let succ_double = function
  | Z0 -> Zpos XH
  | Zpos p -> Zpos (XI p)
  | Zneg p -> Zneg (Pos.pred_double p)

  (** val pred_double : z -> z **)

  let pred_double = function
  | Z0 -> Zneg XH
  | Zpos p -> Zpos (Pos.pred_double p)
  | Zneg p -> Zneg (XI p)

  (** val pos_sub : positive -> positive -> z **)

  let rec pos_sub x y =
    match x with
    | XI p ->
      (match y with
       | XI q -> double (pos_sub p q)
       | XO q -> succ_double (pos_sub p q)
       | XH -> Zpos (XO p))
    | XO p ->
      (match y with
       | XI q -> pred_double (pos_sub p q)
       | XO q -> double (pos_sub p q)
       | XH -> Zpos (Pos.pred_double p))
    | XH ->
      (match y with
       | XI q -> Zneg (XO q)
       | XO q -> Zneg (Pos.pred_double q)
       | XH -> Z0)

  (** val add : z -> z -> z **)

  let add x y =
    match x with
    | Z0 -> y
    | Zpos x' ->
      (match y with
       | Z0 -> x
       | Zpos y' -> Zpos (Pos.add x' y')
       | Zneg y' -> pos_sub x' y')
    | Zneg x' ->
      (match y with
       | Z0 -> x
       | Zpos y' -> pos_sub y' x'
       | Zneg y' -> Zneg (Pos.add x' y'))

  (** val opp : z -> z **)

  let opp = function
  | Z0 -> Z0
  | Zpos x0 -> Zneg x0
  | Zneg x0 -> Zpos x0

  (** val sub : z -> z -> z **)

  let sub m n0 =
    add m (opp n0)

  (** val compare : z -> z -> comparison **)

  let compare x y =
    match x with
    | Z0 -> (match y with
             | Z0 -> Eq
             | Zpos _ -> Lt
             | Zneg _ -> Gt)
    | Zpos x' -> (match y with
                  | Zpos y' -> Pos.compare x' y'
                  | _ -> Gt)
    | Zneg x' ->
      (match y with
       | Zneg y' -> compOpp (Pos.compare x' y')
       | _ -> Lt)

  (** val leb : z -> z -> bool **)

  let leb x y =
    match compare x y with
    | Gt -> false
    | _ -> true

  (** val ltb : z -> z -> bool **)

  let ltb x y =
    match compare x y with
    | Lt -> true
    | _ -> false

  (** val eqb : z -> z -> bool **)

  let eqb x y =
    match x with
    | Z0 -> (match y with
             | Z0 -> true
             | _ -> false)
    | Zpos p -> (match y with
                 | Zpos q -> Pos.eqb p q
                 | _ -> false)
    | Zneg p -> (match y with
                 | Zneg q -> Pos.eqb p q
                 | _ -> false)

  (** val max : z -> z -> z **)

  let max n0 m =
    match compare n0 m with
    | Lt -> m
    | _ -> n0

  (** val min : z -> z -> z **)

  let min n0 m =
    match compare n0 m with
    | Gt -> m
    | _ -> n0

  (** val to_nat : z -> nat **)

  let to_nat = function
  | Zpos p -> Pos.to_nat p
  | _ -> O

  (** val to_N : z -> n **)

  let to_N = function
  | Zpos p -> Npos p
  | _ -> N0
 end

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a :: l0 -> (f a) :: (map f l0)

(** val seq : nat -> nat -> nat list **)

let rec seq start = function
| O -> []
| S len0 -> start :: (seq (S start) len0)

(** val repeat : 'a1 -> nat -> 'a1 list **)

let rec repeat x = function
| O -> []
| S k -> x :: (repeat x k)

(** val nth : nat -> 'a1 list -> 'a1 -> 'a1 **)

let rec nth n0 l default =
  match n0 with
  | O -> (match l with
          | [] -> default
          | x :: _ -> x)
  | S m -> (match l with
            | [] -> default
            | _ :: l' -> nth m l' default)

(** val firstn : nat -> 'a1 list -> 'a1 list **)

let rec firstn n0 l =
  match n0 with
  | O -> []
  | S n1 -> (match l with
             | [] -> []
             | a :: l0 -> a :: (firstn n1 l0))

(** val skipn : nat -> 'a1 list -> 'a1 list **)

let rec skipn n0 l =
  match n0 with
  | O -> l
  | S n1 -> (match l with
             | [] -> []
             | _ :: l0 -> skipn n1 l0)

(** val tl : 'a1 list -> 'a1 list **)

let tl = function
| [] -> []
| _ :: l' -> l'

(** val nth_error : 'a1 list -> nat -> 'a1 option **)

let rec nth_error l = function
| O -> (match l with
        | [] -> None
        | x :: _ -> Some x)
| S n1 -> (match l with
           | [] -> None
           | _ :: l' -> nth_error l' n1)

(** val last : 'a1 list -> 'a1 -> 'a1 **)

let rec last l d =
  match l with
  | [] -> d
  | a :: l' -> (match l' with
                | [] -> a
                | _ :: _ -> last l' d)

(** val removelast : 'a1 list -> 'a1 list **)

let rec removelast = function
| [] -> []
| a :: l' -> (match l' with
              | [] -> []
              | _ :: _ -> a :: (removelast l'))

(** val rev : 'a1 list -> 'a1 list **)

let rec rev = function
| [] -> []
| x :: l' -> app (rev l') (x :: [])

(** val concat : 'a1 list list -> 'a1 list **)

let rec concat = function
| [] -> []
| x :: l0 -> app x (concat l0)

(** val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list **)

let rec flat_map f = function
| [] -> []
| x :: l0 -> app (f x) (flat_map f l0)

(** val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1 **)

let rec fold_left f l a0 =
  match l with
  | [] -> a0
  | b :: l0 -> fold_left f l0 (f a0 b)

(** val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1 **)

let rec fold_right f a0 = function
| [] -> a0
| b :: l0 -> f b (fold_right f a0 l0)

(** val existsb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec existsb f = function
| [] -> false
| a :: l0 -> (||) (f a) (existsb f l0)

(** val forallb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec forallb f = function
| [] -> true
| a :: l0 -> (&&) (f a) (forallb f l0)

(** val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec filter f = function
| [] -> []
| x :: l0 -> if f x then x :: (filter f l0) else filter f l0

(** val find : ('a1 -> bool) -> 'a1 list -> 'a1 option **)

let rec find f = function
| [] -> None
| x :: tl0 -> if f x then Some x else find f tl0

(** val combine : 'a1 list -> 'a2 list -> ('a1 * 'a2) list **)

let rec combine l l' =
  match l with
  | [] -> []
  | x :: tl0 ->
    (match l' with
     | [] -> []
     | y :: tl' -> (x, y) :: (combine tl0 tl'))

(** val list_sum : nat list -> nat **)

let list_sum l =
  fold_right add O l

(** val zero : char **)

let zero = '\000'

(** val one : char **)

let one = '\001'

(** val shift : bool -> char -> char **)

let shift = fun b c -> Char.chr (((Char.code c) lsl 1) land 255 + if b then 1 else 0)

(** val ascii_of_pos : positive -> char **)

let ascii_of_pos =
  let rec loop n0 p =
    match n0 with
    | O -> zero
    | S n' ->
      (match p with
       | XI p' -> shift true (loop n' p')
       | XO p' -> shift false (loop n' p')
       | XH -> one)
  in loop (S (S (S (S (S (S (S (S O))))))))

(** val ascii_of_N : n -> char **)

let ascii_of_N = function
| N0 -> zero
| Npos p -> ascii_of_pos p

(** val ascii_of_nat : nat -> char **)

let ascii_of_nat a =
  ascii_of_N (N.of_nat a)

(** val n_of_digits : bool list -> n **)

let rec n_of_digits = function
| [] -> N0
| b :: l' ->
  N.add (if b then Npos XH else N0) (N.mul (Npos (XO XH)) (n_of_digits l'))

(** val n_of_ascii : char -> n **)

let n_of_ascii a =
  (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
    (fun a0 a1 a2 a3 a4 a5 a6 a7 ->
    n_of_digits
      (a0 :: (a1 :: (a2 :: (a3 :: (a4 :: (a5 :: (a6 :: (a7 :: [])))))))))
    a

(** val nat_of_ascii : char -> nat **)

let nat_of_ascii a =
  N.to_nat (n_of_ascii a)

(** val compare0 : char -> char -> comparison **)

let compare0 = fun c1 c2 ->
    let cmp = Char.compare c1 c2 in
    if cmp < 0 then Lt else if cmp = 0 then Eq else Gt

(** val compare1 : string -> string -> comparison **)

let rec compare1 s1 s2 =
  (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

    (fun _ ->
    (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

      (fun _ -> Eq)
      (fun _ _ -> Lt)
      s2)
    (fun c1 s1' ->
    (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

      (fun _ -> Gt)
      (fun c2 s2' ->
      match compare0 c1 c2 with
      | Eq -> compare1 s1' s2'
      | x -> x)
      s2)
    s1

(** val length0 : string -> nat **)

let rec length0 s =
  (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

    (fun _ -> O)
    (fun _ s' -> S (length0 s'))
    s

(** val substring : nat -> nat -> string -> string **)

let rec substring n0 m s =
  match n0 with
  | O ->
    (match m with
     | O -> ""
     | S m' ->
       ((* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

          (fun _ -> s)
          (fun c s' ->
          (* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

          (c, (substring O m' s')))
          s))
  | S n' ->
    ((* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

       (fun _ -> s)
       (fun _ s' -> substring n' m s')
       s)



module Conversion =
 struct
  (** val pos2N : positive -> n **)

  let pos2N p =
    Npos p

  (** val nat2N : nat -> n **)

  let nat2N =
    N.of_nat

  (** val i2p : int -> positive **)

  let i2p = 
    let rec i2p = function
       1 -> XH
     | n when n < 1 -> invalid_arg ("i2p: not positive: " ^ string_of_int n)
     | n -> let n' = i2p (n/2) in if (n mod 2)=0 then XO n' else XI n'
     in i2p
   

  (** val p2i : positive -> int **)

  let p2i = 
    let rec p2i = function
       XH -> 1
     | XO p -> 2*(p2i p)
     | XI p -> 2*(p2i p)+1
     in p2i
   

  (** val i2z : int -> z **)

  let i2z = 
    function
      0 -> Z0
    | n -> if n < 0 then Zneg (i2p (-n)) else Zpos (i2p n)
   

  (** val z2i : z -> int **)

  let z2i = 
    function
      Z0 -> 0
    | Zpos p -> p2i p
    | Zneg p -> -(p2i p)
   

  (** val i2n : int -> n **)

  let i2n = 
    function
      0 -> N0
    | n when n < 0 -> invalid_arg ("i2n: negative: " ^ string_of_int n)
    | n -> Npos (i2p n)
   

  (** val n2i : n -> int **)

  let n2i = 
    function
      N0 -> 0
    | Npos p -> p2i p
   

  (** val i2s : int -> string **)

  let i2s = string_of_int
 end

module Nchunks =
 struct
  (** val max_n : positive **)

  let max_n =
    XO (XO (XO (XO (XO (XO (XO (XO XH)))))))

  (** val min_n : positive **)

  let min_n =
    XO (XO (XO (XO XH)))

  type t = positive

  (** val from_positive : positive -> t **)

  let from_positive n0 =
    Coq_Pos.min max_n (Coq_Pos.max n0 min_n)

  (** val from_int : int -> t **)

  let from_int i =
    from_positive (Conversion.i2p i)

  (** val to_positive : t -> positive **)

  let to_positive x =
    x

  (** val to_N : t -> n **)

  let to_N =
    Conversion.pos2N
 end

module Cstdio =
 struct
  type coq_EncryptionState =
  | Plain
  | Encrypted

  (** val coq_EncryptionState_rect :
      'a1 -> 'a1 -> coq_EncryptionState -> 'a1 **)

  let coq_EncryptionState_rect f f0 = function
  | Plain -> f
  | Encrypted -> f0

  (** val coq_EncryptionState_rec :
      'a1 -> 'a1 -> coq_EncryptionState -> 'a1 **)

  let coq_EncryptionState_rec f f0 = function
  | Plain -> f
  | Encrypted -> f0

  type cstdio_buffer = Mlcpp_cstdio.Cstdio.File.Buffer.ta

  type mode = string

  (** val read_mode : mode **)

  let read_mode =
    "rb"

  (** val write_mode : mode **)

  let write_mode =
    "wb"

  (** val write_new_mode : mode **)

  let write_new_mode =
    "wx"

  (** val append_mode : mode **)

  let append_mode =
    "ab"

  type fptr = Mlcpp_cstdio.Cstdio.File.file

  (** val fopen : string -> mode -> fptr option **)

  let fopen = fun fname mode ->
      match Mlcpp_cstdio.Cstdio.File.fopen fname mode with
      | Ok fptr -> Some fptr
      | Error (errno, errstr) -> Printf.printf "fopen '%s' error: %d/%s\n" fname errno errstr; None
   

  (** val fclose : fptr -> unit option **)

  let fclose = fun fptr ->
      match Mlcpp_cstdio.Cstdio.File.fclose fptr with
      | Ok () -> Some ()
      | Error (errno, errstr) -> Printf.printf "fclose error: %d/%s\n" errno errstr; None
   

  (** val fflush : fptr -> fptr option **)

  let fflush = fun fptr ->
      match Mlcpp_cstdio.Cstdio.File.fflush fptr with
      | Ok () -> Some fptr
      | Error (errno, errstr) -> Printf.printf "fflush error: %d/%s\n" errno errstr; None
   

  (** val fread : fptr -> n -> (n * cstdio_buffer) option **)

  let fread = fun fptr sz ->
      let b = Mlcpp_cstdio.Cstdio.File.Buffer.create (Conversion.n2i sz) in
      match Mlcpp_cstdio.Cstdio.File.fread b (Conversion.n2i sz) fptr with
      | Ok nread -> Some (Conversion.i2n nread, b)
      | Error (errno, errstr) -> Printf.printf "fread error: %d/%s\n" errno errstr; None
   

  (** val fwrite : fptr -> n -> cstdio_buffer -> n option **)

  let fwrite = fun fptr sz b ->
      match Mlcpp_cstdio.Cstdio.File.fwrite b (Conversion.n2i sz) fptr with
      | Ok nwritten -> Some (Conversion.i2n nwritten)
      | Error (errno, errstr) -> Printf.printf "fwrite error: %d/%s\n" errno errstr; None
   

  (** val ftell : fptr -> n option **)

  let ftell = fun fptr ->
      match Mlcpp_cstdio.Cstdio.File.ftell fptr with
      | Ok pos -> Some (Conversion.i2n pos)
      | Error (errno, errstr) -> Printf.printf "ftell error: %d/%s\n" errno errstr; None
   

  (** val fseek : fptr -> n -> fptr option **)

  let fseek = fun fptr pos ->
      match Mlcpp_cstdio.Cstdio.File.fseek fptr (Conversion.n2i pos) with
      | Ok () -> Some fptr
      | Error (errno, errstr) -> Printf.printf "fseek error: %d/%s\n" errno errstr; None
   

  module type BUF =
   sig
    type buffer_t

    val buffer_create : n -> buffer_t

    val buffer_len : buffer_t -> n

    val calc_checksum : buffer_t -> string

    val copy_sz_pos : buffer_t -> n -> n -> buffer_t -> n -> n

    val from_buffer : cstdio_buffer -> buffer_t

    val to_buffer : buffer_t -> cstdio_buffer

    val state : coq_EncryptionState
   end

  module BufferEncrypted =
   struct
    type buffer_t = Mlcpp_cstdio.Cstdio.File.Buffer.ta

    (** val buffer_create : n -> buffer_t **)

    let buffer_create = fun n -> Mlcpp_cstdio.Cstdio.File.Buffer.create (Conversion.n2i n)

    (** val buffer_len : buffer_t -> n **)

    let buffer_len = fun b -> Conversion.i2n (Mlcpp_cstdio.Cstdio.File.Buffer.size b)

    (** val calc_checksum : buffer_t -> string **)

    let calc_checksum = fun b -> Elykseer_crypto.Sha3_256.buffer b

    (** val copy_sz_pos : buffer_t -> n -> n -> buffer_t -> n -> n **)

    let copy_sz_pos = 
    fun bsrc npos1 nsz btgt npos2 -> Conversion.i2n @@
      Mlcpp_cstdio.Cstdio.File.Buffer.copy_sz_pos bsrc ~pos1:(Conversion.n2i npos1) ~sz:(Conversion.n2i nsz) btgt ~pos2:(Conversion.n2i npos2)
   

    (** val from_buffer : cstdio_buffer -> buffer_t **)

    let from_buffer = fun b -> Elykseer_base.Helper.cpp_buffer_id b

    (** val to_buffer : buffer_t -> cstdio_buffer **)

    let to_buffer = fun b -> Elykseer_base.Helper.cpp_buffer_id b

    (** val state : coq_EncryptionState **)

    let state =
      Encrypted
   end

  module BufferPlain =
   struct
    type buffer_t = Mlcpp_cstdio.Cstdio.File.Buffer.ta

    (** val buffer_create : n -> buffer_t **)

    let buffer_create = fun n -> Mlcpp_cstdio.Cstdio.File.Buffer.create (Conversion.n2i n)

    (** val buffer_len : buffer_t -> n **)

    let buffer_len = fun b -> Conversion.i2n (Mlcpp_cstdio.Cstdio.File.Buffer.size b)

    (** val calc_checksum : buffer_t -> string **)

    let calc_checksum = fun b -> Elykseer_crypto.Sha3_256.buffer b

    (** val copy_sz_pos : buffer_t -> n -> n -> buffer_t -> n -> n **)

    let copy_sz_pos = 
    fun bsrc npos1 nsz btgt npos2 -> Conversion.i2n @@
      Mlcpp_cstdio.Cstdio.File.Buffer.copy_sz_pos bsrc ~pos1:(Conversion.n2i npos1) ~sz:(Conversion.n2i nsz) btgt ~pos2:(Conversion.n2i npos2)
   

    (** val from_buffer : cstdio_buffer -> buffer_t **)

    let from_buffer = fun b -> Elykseer_base.Helper.cpp_buffer_id b

    (** val to_buffer : buffer_t -> cstdio_buffer **)

    let to_buffer = fun b -> Elykseer_base.Helper.cpp_buffer_id b

    (** val state : coq_EncryptionState **)

    let state =
      Plain
   end

  (** val tag_len : n **)

  let tag_len =
    Npos (XO (XO (XO (XO XH))))

  (** val cpp_encrypt_buffer :
      BufferPlain.buffer_t -> n -> string -> string -> string ->
      (n * BufferEncrypted.buffer_t) option **)

  let cpp_encrypt_buffer = fun b dlen saad siv spk -> if String.length siv < 24 then None else Elykseer_crypto.Aes256gcm.encrypt (Elykseer_crypto.Key96.from_hex (String.sub siv 0 24)) (Elykseer_crypto.Key256.from_hex spk) saad (Mlcpp_cstdio.Cstdio.File.Buffer.size b) b (Conversion.n2i dlen) |> fun (cnt, b') -> if cnt < 0 then None else Some (Conversion.i2n cnt, b')

  (** val encrypt :
      BufferPlain.buffer_t -> string -> string -> string ->
      (n * BufferEncrypted.buffer_t) option **)

  let encrypt bin aad iv pw =
    let blen = BufferPlain.buffer_len bin in
    cpp_encrypt_buffer bin (N.sub blen tag_len) aad iv pw

  (** val cpp_decrypt_buffer :
      BufferEncrypted.buffer_t -> string -> string -> string ->
      (n * BufferPlain.buffer_t) option **)

  let cpp_decrypt_buffer = fun b saad siv spk -> if String.length siv < 24 then None else Elykseer_crypto.Aes256gcm.decrypt (Elykseer_crypto.Key96.from_hex (String.sub siv 0 24)) (Elykseer_crypto.Key256.from_hex spk) saad (Mlcpp_cstdio.Cstdio.File.Buffer.size b) b |> fun (cnt, b') -> if cnt < 0 then None else Some (Conversion.i2n cnt, b')

  (** val decrypt :
      BufferEncrypted.buffer_t -> string -> string -> string ->
      (n * BufferPlain.buffer_t) option **)

  let decrypt =
    cpp_decrypt_buffer
 end

module Tracer =
 struct
  type loglevel =
  | Coq_debug
  | Coq_info
  | Coq_warning
  | Coq_error

  (** val loglevel_rect : 'a1 -> 'a1 -> 'a1 -> 'a1 -> loglevel -> 'a1 **)

  let loglevel_rect f f0 f1 f2 = function
  | Coq_debug -> f
  | Coq_info -> f0
  | Coq_warning -> f1
  | Coq_error -> f2

  (** val loglevel_rec : 'a1 -> 'a1 -> 'a1 -> 'a1 -> loglevel -> 'a1 **)

  let loglevel_rec f f0 f1 f2 = function
  | Coq_debug -> f
  | Coq_info -> f0
  | Coq_warning -> f1
  | Coq_error -> f2

  type tracer = { logDebug : (string -> unit option);
                  logInfo : (string -> unit option);
                  logWarning : (string -> unit option);
                  logError : (string -> unit option) }

  (** val logDebug : tracer -> string -> unit option **)

  let logDebug t0 =
    t0.logDebug

  (** val logInfo : tracer -> string -> unit option **)

  let logInfo t0 =
    t0.logInfo

  (** val logWarning : tracer -> string -> unit option **)

  let logWarning t0 =
    t0.logWarning

  (** val logError : tracer -> string -> unit option **)

  let logError t0 =
    t0.logError

  (** val ignore : 'a1 -> unit option **)

  let ignore _ =
    Some ()

  (** val nullTracer : tracer **)

  let nullTracer =
    { logDebug = ignore; logInfo = ignore; logWarning = ignore; logError =
      ignore }

  (** val output_stdout : loglevel -> string -> unit option **)

  let output_stdout = fun ll m ->
   let _ = match ll with
   | Coq_debug -> print_string "DEBUG "
   | Coq_info -> print_string "INFO "
   | Coq_warning -> print_string "WARNING "
   | Coq_error -> print_string "ERROR "
   in
   print_endline m; Some ()

  (** val stdoutTracerDebug : tracer **)

  let stdoutTracerDebug =
    { logDebug = (output_stdout Coq_debug); logInfo =
      (output_stdout Coq_info); logWarning = (output_stdout Coq_warning);
      logError = (output_stdout Coq_error) }

  (** val stdoutTracerInfo : tracer **)

  let stdoutTracerInfo =
    { logDebug = ignore; logInfo = (output_stdout Coq_info); logWarning =
      (output_stdout Coq_warning); logError = (output_stdout Coq_error) }

  (** val stdoutTracerWarning : tracer **)

  let stdoutTracerWarning =
    { logDebug = ignore; logInfo = ignore; logWarning =
      (output_stdout Coq_warning); logError = (output_stdout Coq_error) }

  (** val stdoutTracerError : tracer **)

  let stdoutTracerError =
    { logDebug = ignore; logInfo = ignore; logWarning = ignore; logError =
      (output_stdout Coq_error) }

  (** val log : tracer -> loglevel -> string -> unit option **)

  let log t0 ll m =
    match ll with
    | Coq_debug -> t0.logDebug m
    | Coq_info -> t0.logInfo m
    | Coq_warning -> t0.logWarning m
    | Coq_error -> t0.logError m

  (** val conditionalTrace :
      tracer -> bool -> loglevel -> string option -> (unit -> 'a1 option) ->
      loglevel -> string option -> (unit -> 'a1 option) -> 'a1 option **)

  let conditionalTrace t0 condition ll_true true_msg true_computation ll_false false_msg false_computation =
    if condition
    then (match true_msg with
          | Some m ->
            (match log t0 ll_true m with
             | Some _ -> true_computation ()
             | None -> None)
          | None -> true_computation ())
    else (match false_msg with
          | Some m ->
            (match log t0 ll_false m with
             | Some _ -> false_computation ()
             | None -> None)
          | None -> false_computation ())

  (** val optionalTrace :
      tracer -> 'a2 option -> loglevel -> string option -> (unit -> 'a1
      option) -> loglevel -> string option -> ('a2 -> 'a1 option) -> 'a1
      option **)

  let optionalTrace t0 computation ll_none none_msg computation_none ll_some some_msg computation_some =
    match computation with
    | Some b ->
      (match some_msg with
       | Some m ->
         (match log t0 ll_some m with
          | Some _ -> computation_some b
          | None -> None)
       | None -> computation_some b)
    | None ->
      (match none_msg with
       | Some m ->
         (match log t0 ll_none m with
          | Some _ -> computation_none ()
          | None -> None)
       | None -> computation_none ())
 end

module Configuration =
 struct
  type configuration = { config_nchunks : Nchunks.t; path_chunks : string;
                         path_db : string; my_id : string;
                         trace : Tracer.tracer }

  (** val config_nchunks : configuration -> Nchunks.t **)

  let config_nchunks c =
    c.config_nchunks

  (** val path_chunks : configuration -> string **)

  let path_chunks c =
    c.path_chunks

  (** val path_db : configuration -> string **)

  let path_db c =
    c.path_db

  (** val my_id : configuration -> string **)

  let my_id c =
    c.my_id

  (** val trace : configuration -> Tracer.tracer **)

  let trace c =
    c.trace
 end

module Filesystem =
 struct
  type path = Mlcpp_filesystem.Filesystem.path

  module Path =
   struct
    (** val to_string : path -> string **)

    let to_string = Mlcpp_filesystem.Filesystem.Path.to_string

    (** val from_string : string -> path **)

    let from_string = Mlcpp_filesystem.Filesystem.Path.from_string

    (** val append : path -> path -> path **)

    let append = Mlcpp_filesystem.Filesystem.Path.append

    (** val temp_directory : unit -> path **)

    let temp_directory = Mlcpp_filesystem.Filesystem.Path.temp_directory

    (** val file_exists : path -> bool **)

    let file_exists = Mlcpp_filesystem.Filesystem.Path.exists

    (** val file_size : path -> n **)

    let file_size = fun p -> Conversion.i2n (Mlcpp_filesystem.Filesystem.Path.file_size p)

    (** val filename : path -> path **)

    let filename = Mlcpp_filesystem.Filesystem.Path.filename

    (** val extension : path -> path **)

    let extension = Mlcpp_filesystem.Filesystem.Path.extension

    (** val parent : path -> path **)

    let parent = Mlcpp_filesystem.Filesystem.Path.parent

    (** val root : path -> path **)

    let root = Mlcpp_filesystem.Filesystem.Path.root

    (** val absolute : path -> path option **)

    let absolute = Mlcpp_filesystem.Filesystem.Path.absolute

    (** val relative : path -> path option **)

    let relative = Mlcpp_filesystem.Filesystem.Path.relative

    (** val proximate : path -> path option **)

    let proximate = Mlcpp_filesystem.Filesystem.Path.proximate

    (** val canonical : path -> path option **)

    let canonical = Mlcpp_filesystem.Filesystem.Path.canonical

    (** val weakly_canonical : path -> path option **)

    let weakly_canonical = Mlcpp_filesystem.Filesystem.Path.weakly_canonical

    (** val path_type : path -> string **)

    let path_type = Mlcpp_filesystem.Filesystem.Path.path_type

    (** val is_regular_file : path -> bool **)

    let is_regular_file = Mlcpp_filesystem.Filesystem.Path.is_regular_file

    (** val is_directory : path -> bool **)

    let is_directory = Mlcpp_filesystem.Filesystem.Path.is_directory

    (** val is_fifo : path -> bool **)

    let is_fifo = Mlcpp_filesystem.Filesystem.Path.is_fifo

    (** val is_block_file : path -> bool **)

    let is_block_file = Mlcpp_filesystem.Filesystem.Path.is_block_file

    (** val is_character_file : path -> bool **)

    let is_character_file = Mlcpp_filesystem.Filesystem.Path.is_character_file

    (** val is_socket : path -> bool **)

    let is_socket = Mlcpp_filesystem.Filesystem.Path.is_socket

    (** val is_symlink : path -> bool **)

    let is_symlink = Mlcpp_filesystem.Filesystem.Path.is_symlink

    (** val is_other : path -> bool **)

    let is_other = Mlcpp_filesystem.Filesystem.Path.is_other
   end

  module Permissions =
   struct
    type permissions = Mlcpp_filesystem.Filesystem.Permissions.permissions

    (** val get : path -> permissions option **)

    let get = Mlcpp_filesystem.Filesystem.Permissions.get

    (** val set : path -> permissions -> bool **)

    let set = Mlcpp_filesystem.Filesystem.Permissions.set

    (** val add : path -> permissions -> bool **)

    let add = Mlcpp_filesystem.Filesystem.Permissions.add

    (** val remove : path -> permissions -> bool **)

    let remove = Mlcpp_filesystem.Filesystem.Permissions.remove

    (** val to_string : permissions -> string **)

    let to_string = Mlcpp_filesystem.Filesystem.Permissions.to_string

    (** val to_dec : permissions -> positive **)

    let to_dec = fun p -> Conversion.i2p (Mlcpp_filesystem.Filesystem.Permissions.to_dec p)

    (** val to_oct : permissions -> positive **)

    let to_oct = fun p -> Conversion.i2p (Mlcpp_filesystem.Filesystem.Permissions.to_oct p)

    (** val from_oct : positive -> permissions **)

    let from_oct = fun o -> Mlcpp_filesystem.Filesystem.Permissions.from_oct (Conversion.p2i o)
   end

  (** val get_cwd : unit -> path **)

  let get_cwd = Mlcpp_filesystem.Filesystem.get_cwd

  (** val set_cwd : path -> bool **)

  let set_cwd = Mlcpp_filesystem.Filesystem.set_cwd

  (** val copy : path -> path -> bool **)

  let copy = Mlcpp_filesystem.Filesystem.copy

  (** val copy_file : path -> path -> bool **)

  let copy_file = Mlcpp_filesystem.Filesystem.copy_file

  (** val copy_symlink : path -> path -> bool **)

  let copy_symlink = Mlcpp_filesystem.Filesystem.copy_symlink

  (** val create_directory : path -> bool **)

  let create_directory = Mlcpp_filesystem.Filesystem.create_directory

  (** val create_directories : path -> bool **)

  let create_directories = Mlcpp_filesystem.Filesystem.create_directories

  (** val create_hard_link : path -> path -> bool **)

  let create_hard_link = Mlcpp_filesystem.Filesystem.create_hard_link

  (** val create_symlink : path -> path -> bool **)

  let create_symlink = Mlcpp_filesystem.Filesystem.create_symlink

  (** val create_directory_symlink : path -> path -> bool **)

  let create_directory_symlink = Mlcpp_filesystem.Filesystem.create_directory_symlink

  (** val equivalent : path -> path -> bool **)

  let equivalent = Mlcpp_filesystem.Filesystem.equivalent

  (** val hard_link_count : path -> positive **)

  let hard_link_count = fun p -> Conversion.i2p (Mlcpp_filesystem.Filesystem.hard_link_count p)

  (** val read_symlink : path -> path option **)

  let read_symlink = Mlcpp_filesystem.Filesystem.read_symlink

  (** val remove : path -> bool **)

  let remove = Mlcpp_filesystem.Filesystem.remove

  (** val remove_all : path -> positive **)

  let remove_all = fun p -> Conversion.i2p (Mlcpp_filesystem.Filesystem.remove_all p)

  (** val rename : path -> path -> bool **)

  let rename = Mlcpp_filesystem.Filesystem.rename

  (** val resize_file : path -> n -> bool **)

  let resize_file = fun p sz -> Mlcpp_filesystem.Filesystem.resize_file p (Conversion.n2i sz)

  (** val space : path -> n list **)

  let space = fun p -> List.map (fun i -> Conversion.i2n i) (Mlcpp_filesystem.Filesystem.space p)

  type direntry = Mlcpp_filesystem.Filesystem.direntry

  module Direntry =
   struct
    (** val as_path : direntry -> path **)

    let as_path = Mlcpp_filesystem.Filesystem.Direntry.as_path

    (** val as_string : direntry -> string **)

    let as_string de =
      Path.to_string (as_path de)

    (** val direntry_exists : direntry -> bool **)

    let direntry_exists = Mlcpp_filesystem.Filesystem.Direntry.direntry_exists

    (** val is_regular_file : direntry -> bool **)

    let is_regular_file = Mlcpp_filesystem.Filesystem.Direntry.is_regular_file

    (** val is_block_file : direntry -> bool **)

    let is_block_file = Mlcpp_filesystem.Filesystem.Direntry.is_block_file

    (** val is_character_file : direntry -> bool **)

    let is_character_file = Mlcpp_filesystem.Filesystem.Direntry.is_character_file

    (** val is_directory : direntry -> bool **)

    let is_directory = Mlcpp_filesystem.Filesystem.Direntry.is_directory

    (** val is_fifo : direntry -> bool **)

    let is_fifo = Mlcpp_filesystem.Filesystem.Direntry.is_fifo

    (** val is_other : direntry -> bool **)

    let is_other = Mlcpp_filesystem.Filesystem.Direntry.is_other

    (** val is_socket : direntry -> bool **)

    let is_socket = Mlcpp_filesystem.Filesystem.Direntry.is_socket

    (** val is_symlink : direntry -> bool **)

    let is_symlink = Mlcpp_filesystem.Filesystem.Direntry.is_symlink

    (** val file_size : direntry -> n **)

    let file_size = fun de -> Mlcpp_filesystem.Filesystem.Direntry.file_size de |> Conversion.i2n

    (** val hard_link_count : direntry -> n **)

    let hard_link_count = fun de -> Mlcpp_filesystem.Filesystem.Direntry.hard_link_count de |> Conversion.i2n
   end

  (** val list_directory : path -> 'a1 -> (direntry -> 'a1 -> 'a1) -> 'a1 **)

  let list_directory = Mlcpp_filesystem.Filesystem.list_directory
 end

module Utilities =
 struct
  (** val make_list : positive -> positive list **)

  let make_list n0 =
    let natlist = seq (S O) (Coq_Pos.to_nat n0) in map Coq_Pos.of_nat natlist

  (** val drop_list : nat -> 'a1 list -> 'a1 list **)

  let rec drop_list n0 ls =
    match n0 with
    | O -> ls
    | S k -> (match ls with
              | [] -> []
              | _ :: r -> drop_list k r)

  (** val take_list : nat -> 'a1 list -> 'a1 list **)

  let rec take_list n0 ls =
    match n0 with
    | O -> []
    | S k -> (match ls with
              | [] -> []
              | a :: r -> a :: (take_list k r))

  (** val rnd : n -> n **)

  let rnd = 
    function
     _ -> Elykseer_crypto.Random.random32 () |> Conversion.i2n
   

  (** val rnd256 : string -> string **)

  let rnd256 = 
   function
   x -> Elykseer_crypto.Key256.mk () |> Elykseer_crypto.Key256.to_hex |>
     String.cat x |>
     Elykseer_crypto.Sha3_256.string
   

  (** val sha3_256 : string -> string **)

  let sha3_256 = Elykseer_crypto.Sha3_256.string

  (** val now_ms : unit -> n **)

  let now_ms = fun () -> Conversion.i2n (Elykseer_base.Clock.now_ms ())

  (** val sleep_until : n -> n **)

  let sleep_until = fun due -> Conversion.i2n (Elykseer_base.Clock.sleep_until (Conversion.n2i due))
 end

module Assembly =
 struct
  (** val chunkwidth : positive **)

  let chunkwidth =
    XO (XO (XO (XO (XO (XO (XO (XO XH)))))))

  (** val chunklength : positive **)

  let chunklength =
    XO (XO (XO (XO (XO (XO (XO (XO (XO (XO XH)))))))))

  (** val chunksize : positive **)

  let chunksize =
    Coq_Pos.mul chunkwidth chunklength

  (** val chunksize_N : n **)

  let chunksize_N =
    Conversion.pos2N chunksize

  (** val assemblysize : Nchunks.t -> n **)

  let assemblysize n0 =
    N.mul chunksize_N (Nchunks.to_N n0)

  type aid_t = string

  (** val mkaid : Configuration.configuration -> aid_t **)

  let mkaid c =
    Utilities.rnd256 c.Configuration.my_id

  (** val short_aid : aid_t -> string **)

  let short_aid a =
    substring O (S (S (S (S (S (S (S (S O)))))))) a

  type snapshot_t = positive

  type assemblyinformation = { nchunks : Nchunks.t; aid : aid_t; apos : n }

  (** val nchunks : assemblyinformation -> Nchunks.t **)

  let nchunks a =
    a.nchunks

  (** val aid : assemblyinformation -> aid_t **)

  let aid a =
    a.aid

  (** val apos : assemblyinformation -> n **)

  let apos a =
    a.apos

  type keyinformation = { ivec : string; pkey : string;
                          localnchunks : positive }

  (** val ivec : keyinformation -> string **)

  let ivec k =
    k.ivec

  (** val pkey : keyinformation -> string **)

  let pkey k =
    k.pkey

  (** val localnchunks : keyinformation -> positive **)

  let localnchunks k =
    k.localnchunks

  type blockinformation = { blockid : positive; bchecksum : string;
                            blocksize : n; filepos : n; blockaid : aid_t;
                            blockapos : n }

  (** val blockid : blockinformation -> positive **)

  let blockid b =
    b.blockid

  (** val bchecksum : blockinformation -> string **)

  let bchecksum b =
    b.bchecksum

  (** val blocksize : blockinformation -> n **)

  let blocksize b =
    b.blocksize

  (** val filepos : blockinformation -> n **)

  let filepos b =
    b.filepos

  (** val blockaid : blockinformation -> aid_t **)

  let blockaid b =
    b.blockaid

  (** val blockapos : blockinformation -> n **)

  let blockapos b =
    b.blockapos

  module type ASS =
   sig
    type coq_B

    val create : Configuration.configuration -> assemblyinformation * coq_B

    val buffer_len : coq_B -> n

    val calc_checksum : coq_B -> string
   end

  module AssemblyPlainWritable =
   struct
    type coq_B = Cstdio.BufferPlain.buffer_t

    (** val buffer_len : coq_B -> n **)

    let buffer_len =
      Cstdio.BufferPlain.buffer_len

    (** val calc_checksum : coq_B -> string **)

    let calc_checksum _ =
      "<>"

    (** val create :
        Configuration.configuration -> assemblyinformation * coq_B **)

    let create c =
      let chunks = c.Configuration.config_nchunks in
      let b =
        Cstdio.BufferPlain.buffer_create
          (N.mul chunksize_N (Nchunks.to_N chunks))
      in
      ({ nchunks = chunks; aid = (mkaid c); apos = N0 }, b)
   end

  module AssemblyEncrypted =
   struct
    type coq_B = Cstdio.BufferEncrypted.buffer_t

    (** val buffer_len : coq_B -> n **)

    let buffer_len =
      Cstdio.BufferEncrypted.buffer_len

    (** val calc_checksum : coq_B -> string **)

    let calc_checksum =
      Cstdio.BufferEncrypted.calc_checksum

    (** val create :
        Configuration.configuration -> assemblyinformation * coq_B **)

    let create c =
      let chunks = c.Configuration.config_nchunks in
      let b =
        Cstdio.BufferEncrypted.buffer_create
          (N.mul chunksize_N (Nchunks.to_N chunks))
      in
      ({ nchunks = chunks; aid = (mkaid c); apos = N0 }, b)
   end

  module AssemblyPlainFull =
   struct
    type coq_B = Cstdio.BufferPlain.buffer_t

    (** val buffer_len : coq_B -> n **)

    let buffer_len =
      Cstdio.BufferPlain.buffer_len

    (** val calc_checksum : coq_B -> string **)

    let calc_checksum =
      Cstdio.BufferPlain.calc_checksum

    (** val create :
        Configuration.configuration -> assemblyinformation * coq_B **)

    let create c =
      let chunks = c.Configuration.config_nchunks in
      let sz = N.mul chunksize_N (Nchunks.to_N chunks) in
      let b = Cstdio.BufferPlain.buffer_create sz in
      ({ nchunks = chunks; aid = (mkaid c); apos = sz }, b)
   end

  type sealed_slot = Elykseer_base.Slot.t

  (** val sealed_slot_len : sealed_slot -> n **)

  let sealed_slot_len = fun s -> Conversion.i2n (Elykseer_base.Slot.length s)

  (** val sealed_slot_create : n -> sealed_slot **)

  let sealed_slot_create = fun n -> Elykseer_base.Slot.adopt (Mlcpp_cstdio.Cstdio.File.Buffer.create (Conversion.n2i n))

  module AssemblyPlainSealed =
   struct
    type coq_B = sealed_slot

    (** val buffer_len : coq_B -> n **)

    let buffer_len =
      sealed_slot_len

    (** val calc_checksum : coq_B -> string **)

    let calc_checksum _ =
      "<>"

    (** val create :
        Configuration.configuration -> assemblyinformation * coq_B **)

    let create c =
      let chunks = c.Configuration.config_nchunks in
      let sz = N.mul chunksize_N (Nchunks.to_N chunks) in
      ({ nchunks = chunks; aid = (mkaid c); apos = sz },
      (sealed_slot_create sz))
   end

  (** val set_apos : assemblyinformation -> n -> assemblyinformation **)

  let set_apos a apos0 =
    { nchunks = a.nchunks; aid = a.aid; apos = apos0 }

  (** val id_assembly_full_ainfo_from_writable :
      assemblyinformation -> assemblyinformation **)

  let id_assembly_full_ainfo_from_writable = fun b -> Elykseer_base.Helper.cpp_buffer_id b

  (** val id_assembly_full_buffer_from_writable :
      AssemblyPlainWritable.coq_B -> AssemblyPlainFull.coq_B **)

  let id_assembly_full_buffer_from_writable = fun b -> Elykseer_base.Helper.cpp_buffer_id b

  (** val finish :
      assemblyinformation -> AssemblyPlainWritable.coq_B ->
      assemblyinformation * AssemblyPlainFull.coq_B **)

  let finish a b =
    ((id_assembly_full_ainfo_from_writable a),
      (id_assembly_full_buffer_from_writable b))

  (** val assembly_add_content :
      Cstdio.BufferPlain.buffer_t -> n -> n -> AssemblyPlainWritable.coq_B ->
      n **)

  let assembly_add_content = 
    fun src sz_N pos_N tgt ->
      let sz = Conversion.n2i sz_N
      and pos = Conversion.n2i pos_N in
      Elykseer_base.Assembly.add_content ~src:src ~sz:sz ~pos:pos ~tgt:tgt |> Conversion.i2n
   

  (** val backup :
      assemblyinformation -> AssemblyPlainWritable.coq_B -> n ->
      Cstdio.BufferPlain.buffer_t -> assemblyinformation * blockinformation **)

  let backup a b fpos content =
    let apos_n = a.apos in
    let bsz = Cstdio.BufferPlain.buffer_len content in
    let chksum = Cstdio.BufferPlain.calc_checksum content in
    let nwritten = assembly_add_content content bsz apos_n b in
    let bi = { blockid = XH; bchecksum = chksum; blocksize = nwritten;
      filepos = fpos; blockaid = a.aid; blockapos = apos_n }
    in
    let a' = set_apos a (N.add apos_n nwritten) in (a', bi)

  (** val id_buffer_t_from_full :
      AssemblyPlainFull.coq_B -> Cstdio.BufferPlain.buffer_t **)

  let id_buffer_t_from_full = fun b -> Elykseer_base.Helper.cpp_buffer_id b

  (** val id_assembly_enc_buffer_t_from_buf :
      Cstdio.BufferEncrypted.buffer_t -> AssemblyEncrypted.coq_B **)

  let id_assembly_enc_buffer_t_from_buf = fun b -> Elykseer_base.Helper.cpp_buffer_id b

  (** val encrypt :
      assemblyinformation -> AssemblyPlainFull.coq_B -> keyinformation ->
      (assemblyinformation * AssemblyEncrypted.coq_B) option **)

  let encrypt a b ki =
    let a' = set_apos a (assemblysize a.nchunks) in
    let filtered_var =
      Cstdio.encrypt (id_buffer_t_from_full b) a.aid ki.ivec ki.pkey
    in
    (match filtered_var with
     | Some p ->
       let (_, benc) = p in
       let b' = id_assembly_enc_buffer_t_from_buf benc in Some (a', b')
     | None -> None)

  (** val assembly_get_content :
      AssemblyPlainSealed.coq_B -> n -> n -> Cstdio.BufferPlain.buffer_t -> n **)

  let assembly_get_content = 
    fun src sz_N pos_N tgt ->
      let sz = Conversion.n2i sz_N
      and pos = Conversion.n2i pos_N in
      Elykseer_base.Slot.get ~src:src ~sz:sz ~pos:pos ~tgt:tgt |> Conversion.i2n
   

  (** val restore :
      AssemblyPlainSealed.coq_B -> blockinformation ->
      Cstdio.BufferPlain.buffer_t option **)

  let restore b bi =
    let bsz = bi.blocksize in
    let b' = Cstdio.BufferPlain.buffer_create bsz in
    let nw = assembly_get_content b bsz bi.blockapos b' in
    if N.eqb nw bsz
    then let bcksum = Cstdio.BufferPlain.calc_checksum b' in
         if (=) bcksum bi.bchecksum then Some b' else None
    else None

  (** val id_buffer_t_from_enc :
      AssemblyEncrypted.coq_B -> Cstdio.BufferEncrypted.buffer_t **)

  let id_buffer_t_from_enc = fun b -> Elykseer_base.Helper.cpp_buffer_id b

  (** val adopt_sealed :
      Cstdio.BufferPlain.buffer_t -> AssemblyPlainSealed.coq_B option **)

  let adopt_sealed = fun b -> try Some (Elykseer_base.Slot.adopt b) with Elykseer_base.Assembly.Content_error _ -> None

  (** val decrypt :
      assemblyinformation -> AssemblyEncrypted.coq_B -> keyinformation ->
      (assemblyinformation * AssemblyPlainSealed.coq_B) option **)

  let decrypt a b ki =
    let a' = set_apos a N0 in
    let filtered_var =
      Cstdio.decrypt (id_buffer_t_from_enc b) a.aid ki.ivec ki.pkey
    in
    (match filtered_var with
     | Some p ->
       let (_, bdec) = p in
       let filtered_var0 = adopt_sealed bdec in
       (match filtered_var0 with
        | Some b' -> Some (a', b')
        | None -> None)
     | None -> None)

  (** val chunk_identifier :
      Configuration.configuration -> aid_t -> positive -> string **)

  let chunk_identifier = fun config aid cid ->
      let s = (Configuration.my_id config) ^
              (string_of_int (Conversion.p2i cid)) ^
              aid in
      Elykseer_crypto.Sha3_256.string s
   

  (** val chunk_identifier_path :
      Configuration.configuration -> aid_t -> positive -> string **)

  let chunk_identifier_path = fun config aid cid -> let cident = chunk_identifier config aid cid in
      let subd = Elykseer_base.Helper.mk_cid_subdir cident in
      (Configuration.path_chunks config ^ "/" ^ subd ^ "/" ^ cident ^ ".lxr")
   

  (** val load_chunk_from_path :
      string -> Cstdio.BufferEncrypted.buffer_t option **)

  let load_chunk_from_path sfp =
    if Filesystem.Path.file_exists (Filesystem.Path.from_string sfp)
    then let filtered_var = Cstdio.fopen sfp Cstdio.read_mode in
         (match filtered_var with
          | Some fptr0 ->
            let filtered_var0 = Cstdio.fread fptr0 chunksize_N in
            (match filtered_var0 with
             | Some p ->
               let (cnt, b) = p in
               let filtered_var1 = Cstdio.fclose fptr0 in
               (match filtered_var1 with
                | Some _ ->
                  if N.eqb cnt chunksize_N
                  then Some (Cstdio.BufferEncrypted.from_buffer b)
                  else None
                | None -> None)
             | None ->
               let filtered_var1 = Cstdio.fclose fptr0 in
               (match filtered_var1 with
                | Some _ -> None
                | None -> None))
          | None -> None)
    else None

  (** val id_enc_from_buffer_t :
      Cstdio.BufferEncrypted.buffer_t -> AssemblyEncrypted.coq_B **)

  let id_enc_from_buffer_t = fun b -> Elykseer_base.Helper.cpp_buffer_id b

  (** val source_chunks :
      Configuration.configuration -> aid_t -> positive list -> positive list **)

  let source_chunks = fun _ aid chunks -> Elykseer_base.Source_hook.source aid chunks

  (** val recall :
      Configuration.configuration -> assemblyinformation ->
      (assemblyinformation * AssemblyEncrypted.coq_B) option **)

  let recall c a =
    let cidlist = source_chunks c a.aid (Utilities.make_list a.nchunks) in
    let b =
      Cstdio.BufferEncrypted.buffer_create
        (N.mul (Conversion.pos2N a.nchunks) chunksize_N)
    in
    let aid0 = a.aid in
    let blen = Cstdio.BufferEncrypted.buffer_len b in
    let nread =
      fold_left (fun nread cid ->
        let cpath = chunk_identifier_path c aid0 cid in
        let filtered_var = load_chunk_from_path cpath in
        (match filtered_var with
         | Some cb ->
           let apos0 =
             N.mul chunksize_N (N.sub (Conversion.pos2N cid) (Npos XH))
           in
           if N.leb (N.add apos0 chunksize_N) blen
           then N.add nread
                  (Cstdio.BufferEncrypted.copy_sz_pos cb N0 chunksize_N b
                    apos0)
           else nread
         | None -> nread))
        cidlist N0
    in
    let a' = set_apos a nread in
    let b' = id_enc_from_buffer_t b in
    if N.eqb nread blen then Some (a', b') else None

  (** val store_chunk_to_path :
      string -> n -> n -> Cstdio.BufferEncrypted.buffer_t -> n **)

  let store_chunk_to_path sfp sz pos b =
    let fp = Filesystem.Path.from_string sfp in
    if Filesystem.Path.file_exists fp
    then N0
    else let dir = Filesystem.Path.parent fp in
         if (||) (Filesystem.Path.is_directory dir)
              (Filesystem.create_directories dir)
         then let filtered_var = Cstdio.fopen sfp Cstdio.write_new_mode in
              (match filtered_var with
               | Some fptr0 ->
                 let buf = Cstdio.BufferEncrypted.buffer_create sz in
                 if N.ltb N0
                      (Cstdio.BufferEncrypted.copy_sz_pos b pos sz buf N0)
                 then let res =
                        let filtered_var0 =
                          Cstdio.fwrite fptr0 sz
                            (Cstdio.BufferEncrypted.to_buffer buf)
                        in
                        (match filtered_var0 with
                         | Some cnt -> cnt
                         | None -> N0)
                      in
                      let res' =
                        let filtered_var0 = Cstdio.fflush fptr0 in
                        (match filtered_var0 with
                         | Some _ -> res
                         | None -> N0)
                      in
                      let filtered_var0 = Cstdio.fclose fptr0 in
                      (match filtered_var0 with
                       | Some _ -> res'
                       | None -> N0)
                 else let filtered_var0 = Cstdio.fclose fptr0 in
                      (match filtered_var0 with
                       | Some _ ->
                         N.sub (N.sub (Npos (XO XH)) (Npos XH)) (Npos XH)
                       | None -> N0)
               | None -> N0)
         else N0

  (** val extract :
      Configuration.configuration -> assemblyinformation ->
      AssemblyEncrypted.coq_B -> n **)

  let extract c a b =
    let aid0 = a.aid in
    let buf = id_buffer_t_from_enc b in
    fold_left (fun nwritten cid ->
      let cpath = chunk_identifier_path c aid0 cid in
      let apos0 = N.mul chunksize_N (N.sub (Conversion.pos2N cid) (Npos XH))
      in
      N.add nwritten (store_chunk_to_path cpath chunksize_N apos0 buf))
      (Utilities.make_list a.nchunks) N0
 end

module Sort =
 functor (X:TotalLeBool') ->
 struct
  (** val merge : X.t list -> X.t list -> X.t list **)

  let rec merge l1 l2 =
    let rec merge_aux l3 =
      match l1 with
      | [] -> l3
      | a1 :: l1' ->
        (match l3 with
         | [] -> l1
         | a2 :: l2' ->
           if X.leb a1 a2 then a1 :: (merge l1' l3) else a2 :: (merge_aux l2'))
    in merge_aux l2

  (** val merge_list_to_stack :
      X.t list option list -> X.t list -> X.t list option list **)

  let rec merge_list_to_stack stack l =
    match stack with
    | [] -> (Some l) :: []
    | y :: stack' ->
      (match y with
       | Some l' -> None :: (merge_list_to_stack stack' (merge l' l))
       | None -> (Some l) :: stack')

  (** val merge_stack : X.t list option list -> X.t list **)

  let rec merge_stack = function
  | [] -> []
  | y :: stack' ->
    (match y with
     | Some l -> merge l (merge_stack stack')
     | None -> merge_stack stack')

  (** val iter_merge : X.t list option list -> X.t list -> X.t list **)

  let rec iter_merge stack = function
  | [] -> merge_stack stack
  | a :: l' -> iter_merge (merge_list_to_stack stack (a :: [])) l'

  (** val sort : X.t list -> X.t list **)

  let sort =
    iter_merge []

  (** val flatten_stack : X.t list option list -> X.t list **)

  let rec flatten_stack = function
  | [] -> []
  | o :: stack' ->
    (match o with
     | Some l -> app l (flatten_stack stack')
     | None -> flatten_stack stack')
 end

module Filesupport =
 struct
  type filename = string

  type fileinformation = { fname : filename; fhash : string; fsize : 
                           n; fowner : string; fpermissions : n;
                           fmodified : string; fchecksum : string }

  (** val fname : fileinformation -> filename **)

  let fname f =
    f.fname

  (** val fhash : fileinformation -> string **)

  let fhash f =
    f.fhash

  (** val fsize : fileinformation -> n **)

  let fsize f =
    f.fsize

  (** val fowner : fileinformation -> string **)

  let fowner f =
    f.fowner

  (** val fpermissions : fileinformation -> n **)

  let fpermissions f =
    f.fpermissions

  (** val fmodified : fileinformation -> string **)

  let fmodified f =
    f.fmodified

  (** val fchecksum : fileinformation -> string **)

  let fchecksum f =
    f.fchecksum

  (** val get_file_information :
      Configuration.configuration -> filename -> fileinformation **)

  let get_file_information = 
    fun (c : Configuration.configuration) fn ->
        { fname = fn;
          fhash = Elykseer_crypto.Sha3_256.string (fn ^ c.my_id);
          fsize = Conversion.i2n (Elykseer_base.Fsutils.fsize fn);
          fowner = string_of_int (Elykseer_base.Fsutils.fowner fn);
          fpermissions = Conversion.i2n (Elykseer_base.Fsutils.fperm fn);
          fmodified = Elykseer_base.Fsutils.fmod fn;
          fchecksum = Elykseer_base.Fsutils.fchksum fn }
   
 end

module Store =
 struct
  type 'kVs store = { sconfig : Configuration.configuration; entries : 'kVs }

  (** val sconfig : 'a1 store -> Configuration.configuration **)

  let sconfig s =
    s.sconfig

  (** val entries : 'a1 store -> 'a1 **)

  let entries s =
    s.entries

  (** val rec_find : string -> (string * 'a1) list -> 'a1 option **)

  let rec rec_find k = function
  | [] -> None
  | p :: r -> let (k', v') = p in if (=) k' k then Some v' else rec_find k r

  (** val rec_find_all :
      string -> (string * 'a1) list -> 'a1 list -> 'a1 list **)

  let rec rec_find_all k es agg =
    match es with
    | [] -> agg
    | p :: r ->
      let (k', v') = p in
      if (=) k' k then rec_find_all k r (v' :: agg) else rec_find_all k r agg

  module type STORE =
   sig
    type coq_K

    type coq_V

    type coq_KVs

    type coq_R

    val init : Configuration.configuration -> coq_R

    val add : coq_K -> coq_V -> coq_R -> coq_R

    val find : coq_K -> coq_R -> coq_V option

    val find_all : coq_K -> coq_R -> coq_V list
   end

  module KeyListStore =
   struct
    type coq_K = Assembly.aid_t

    type coq_V = Assembly.keyinformation

    type coq_KVs = (coq_K * coq_V) list

    type coq_R = coq_KVs store

    (** val init : Configuration.configuration -> coq_R **)

    let init c =
      { sconfig = c; entries = [] }

    (** val add : coq_K -> coq_V -> coq_R -> coq_R **)

    let add k v r =
      { sconfig = r.sconfig; entries = ((k, v) :: r.entries) }

    (** val find : coq_K -> coq_R -> coq_V option **)

    let find k r =
      rec_find k r.entries

    (** val find_all : coq_K -> coq_R -> coq_V list **)

    let find_all _ _ =
      []
   end

  module FBlockListStore =
   struct
    type coq_K = string

    type coq_V = Assembly.blockinformation

    type coq_KVs = (coq_K * coq_V) list

    type coq_R = coq_KVs store

    (** val init : Configuration.configuration -> coq_R **)

    let init c =
      { sconfig = c; entries = [] }

    (** val add : coq_K -> coq_V -> coq_R -> coq_R **)

    let add k v r =
      { sconfig = r.sconfig; entries = ((k, v) :: r.entries) }

    (** val find : coq_K -> coq_R -> coq_V option **)

    let find _ _ =
      None

    (** val find_all : coq_K -> coq_R -> coq_V list **)

    let find_all k r =
      rec_find_all k r.entries []
   end

  module FileinformationStore =
   struct
    type coq_K = string

    type coq_V = Filesupport.fileinformation

    type coq_KVs = (coq_K * coq_V) list

    type coq_R = coq_KVs store

    (** val init : Configuration.configuration -> coq_R **)

    let init c =
      { sconfig = c; entries = [] }

    (** val add : coq_K -> coq_V -> coq_R -> coq_R **)

    let add k v r =
      { sconfig = r.sconfig; entries = ((k, v) :: r.entries) }

    (** val find : coq_K -> coq_R -> coq_V option **)

    let find k r =
      rec_find k r.entries

    (** val find_all : coq_K -> coq_R -> coq_V list **)

    let find_all _ _ =
      []
   end
 end

module Environment =
 struct
  type 'aB environment = { cur_assembly : Assembly.assemblyinformation;
                           cur_buffer : 'aB;
                           econfig : Configuration.configuration }

  (** val cur_assembly : 'a1 environment -> Assembly.assemblyinformation **)

  let cur_assembly e =
    e.cur_assembly

  (** val cur_buffer : 'a1 environment -> 'a1 **)

  let cur_buffer e =
    e.cur_buffer

  (** val econfig : 'a1 environment -> Configuration.configuration **)

  let econfig e =
    e.econfig

  (** val cpp_mk_key256 : unit -> string **)

  let cpp_mk_key256 = fun () -> Elykseer_crypto.Key256.mk () |> Elykseer_crypto.Key256.to_hex

  (** val cpp_mk_key128 : unit -> string **)

  let cpp_mk_key128 = fun () -> Elykseer_crypto.Key128.mk () |> Elykseer_crypto.Key128.to_hex

  module type ENV =
   sig
    type coq_AB

    type coq_E = coq_AB environment

    val initial_environment : Configuration.configuration -> coq_E
   end

  module EnvironmentWritable =
   struct
    type coq_AB = Assembly.AssemblyPlainWritable.coq_B

    type coq_E = coq_AB environment

    (** val initial_environment : Configuration.configuration -> coq_E **)

    let initial_environment c =
      let (a, b) = Assembly.AssemblyPlainWritable.create c in
      { cur_assembly = a; cur_buffer = b; econfig = c }

    (** val recreate_assembly : coq_AB environment -> coq_AB environment **)

    let recreate_assembly e =
      let (a, b) = Assembly.AssemblyPlainWritable.create e.econfig in
      { cur_assembly = a; cur_buffer = b; econfig = e.econfig }

    (** val finalise_assembly :
        coq_AB environment -> (Assembly.aid_t * Assembly.keyinformation)
        option **)

    let finalise_assembly e0 =
      let a0 = e0.cur_assembly in
      let apos0 = a0.Assembly.apos in
      Tracer.conditionalTrace e0.econfig.Configuration.trace (N.ltb N0 apos0)
        Tracer.Coq_info (Some
        ((^) "finalising assembly "
          ((^) (Assembly.short_aid a0.Assembly.aid)
            ((^) " with apos = " (Conversion.i2s (Conversion.n2i apos0))))))
        (fun _ ->
        let (a, b) = Assembly.finish a0 e0.cur_buffer in
        let ki = { Assembly.ivec = (cpp_mk_key128 ()); Assembly.pkey =
          (cpp_mk_key256 ()); Assembly.localnchunks =
          (Nchunks.to_positive e0.econfig.Configuration.config_nchunks) }
        in
        Tracer.optionalTrace e0.econfig.Configuration.trace
          (Assembly.encrypt a b ki) Tracer.Coq_warning (Some
          ((^) "failed to encrypt assembly: "
            (Assembly.short_aid a.Assembly.aid)))
          (fun _ -> None) Tracer.Coq_info (Some
          ((^) "encrypted assembly: " (Assembly.short_aid a.Assembly.aid)))
          (fun pat ->
          let (a', b') = pat in
          let n0 = Assembly.extract e0.econfig a' b' in
          Tracer.conditionalTrace e0.econfig.Configuration.trace
            (N.eqb n0 (Assembly.assemblysize a'.Assembly.nchunks))
            Tracer.Coq_info None (fun _ -> Some (a.Assembly.aid, ki))
            Tracer.Coq_warning (Some
            ((^) "failed to write all chunks of assembly "
              ((^) (Assembly.short_aid a.Assembly.aid)
                ((^) ": "
                  ((^) (Conversion.i2s (Conversion.n2i n0)) " bytes written")))))
            (fun _ -> None)))
        Tracer.Coq_info (Some
        ((^) "not finalising empty assembly "
          ((^) (Assembly.short_aid a0.Assembly.aid)
            ((^) " with apos = " (Conversion.i2s (Conversion.n2i apos0))))))
        (fun _ -> None)

    (** val finalise_and_recreate_assembly :
        coq_AB environment -> (coq_AB
        environment * (Assembly.aid_t * Assembly.keyinformation)) option **)

    let finalise_and_recreate_assembly e0 =
      match finalise_assembly e0 with
      | Some ki -> Some ((recreate_assembly e0), ki)
      | None -> None

    (** val backup :
        coq_AB environment -> string -> n -> Cstdio.BufferPlain.buffer_t ->
        (coq_AB
        environment * (Assembly.blockinformation * (Assembly.aid_t * Assembly.keyinformation)
        option)) option **)

    let backup e0 _ fpos content =
      let nch = Nchunks.to_N e0.econfig.Configuration.config_nchunks in
      let afree =
        N.sub
          (N.sub
            (Assembly.assemblysize e0.econfig.Configuration.config_nchunks)
            e0.cur_assembly.Assembly.apos)
          (N.mul Cstdio.tag_len nch)
      in
      let blen = Cstdio.BufferPlain.buffer_len content in
      let room =
        if N.ltb afree blen
        then let filtered_var = finalise_and_recreate_assembly e0 in
             (match filtered_var with
              | Some p -> let (e0', ki') = p in Some ((Some ki'), e0')
              | None -> None)
        else Some (None, e0)
      in
      (match room with
       | Some p ->
         let (ki, e1) = p in
         let (a', bi) =
           Assembly.backup e1.cur_assembly e1.cur_buffer fpos content
         in
         Some ({ cur_assembly = a'; cur_buffer = e1.cur_buffer; econfig =
         e1.econfig }, (bi, ki))
       | None -> None)
   end

  module EnvironmentReadable =
   struct
    type coq_AB = Assembly.AssemblyPlainSealed.coq_B

    type coq_E = coq_AB environment

    (** val initial_environment : Configuration.configuration -> coq_E **)

    let initial_environment c =
      let (a, b) = Assembly.AssemblyPlainSealed.create c in
      { cur_assembly = a; cur_buffer = b; econfig = c }

    (** val restore_assembly :
        Configuration.configuration -> Assembly.aid_t ->
        Assembly.keyinformation -> coq_AB environment option **)

    let restore_assembly c aid0 ki =
      match Assembly.recall c { Assembly.nchunks =
              (Nchunks.from_positive ki.Assembly.localnchunks);
              Assembly.aid = aid0; Assembly.apos = N0 } with
      | Some p ->
        let (a1, b1) = p in
        (match Assembly.decrypt a1 b1 ki with
         | Some p0 ->
           let (a2, b2) = p0 in
           Some { cur_assembly = a2; cur_buffer = b2; econfig = c }
         | None -> None)
      | None -> None
   end

  module BlockKey =
   struct
    type t = nat * (string * Assembly.blockinformation)

    (** val lex : comparison -> comparison -> comparison **)

    let lex c1 c2 =
      match c1 with
      | Eq -> c2
      | _ -> c1

    (** val cmp : t -> t -> comparison **)

    let cmp a b =
      lex (compare1 (fst (snd b)) (fst (snd a)))
        (lex
          (N.compare (snd (snd b)).Assembly.filepos
            (snd (snd a)).Assembly.filepos)
          (Nat.compare (fst b) (fst a)))

    (** val leb : t -> t -> bool **)

    let leb a b =
      match cmp a b with
      | Gt -> false
      | _ -> true
   end

  module BlockSort = Sort(BlockKey)

  (** val group_runs :
      (string * Assembly.blockinformation) list ->
      (string * Assembly.blockinformation list) list **)

  let rec group_runs = function
  | [] -> []
  | p :: t0 ->
    let (f, b) = p in
    (match group_runs t0 with
     | [] -> (f, (b :: [])) :: []
     | p0 :: gs ->
       let (f', bs) = p0 in
       if (=) f f'
       then (f, (b :: bs)) :: gs
       else (f, (b :: [])) :: ((f', bs) :: gs))

  (** val number_down :
      nat -> Assembly.blockinformation list -> Assembly.blockinformation list **)

  let rec number_down n0 = function
  | [] -> []
  | b :: t0 ->
    { Assembly.blockid = (Coq_Pos.of_nat n0); Assembly.bchecksum =
      b.Assembly.bchecksum; Assembly.blocksize = b.Assembly.blocksize;
      Assembly.filepos = b.Assembly.filepos; Assembly.blockaid =
      b.Assembly.blockaid; Assembly.blockapos =
      b.Assembly.blockapos } :: (number_down (Nat.pred n0) t0)

  (** val consolidate_files :
      (string * Assembly.blockinformation) list ->
      (string * Assembly.blockinformation list) list **)

  let consolidate_files bis =
    let sorted = BlockSort.sort (combine (seq O (length bis)) bis) in
    map (fun g -> ((fst g), (number_down (length (snd g)) (snd g))))
      (group_runs (map snd sorted))
 end

module AssemblyCache =
 struct
  type readqueueentity = { rqaid : Assembly.aid_t; rqapos : n; rqrlen : 
                           n; rqfpos : n; rqchecksum : string }

  (** val rqaid : readqueueentity -> Assembly.aid_t **)

  let rqaid r =
    r.rqaid

  (** val rqapos : readqueueentity -> n **)

  let rqapos r =
    r.rqapos

  (** val rqrlen : readqueueentity -> n **)

  let rqrlen r =
    r.rqrlen

  (** val rqfpos : readqueueentity -> n **)

  let rqfpos r =
    r.rqfpos

  (** val rqchecksum : readqueueentity -> string **)

  let rqchecksum r =
    r.rqchecksum

  type readqueueresult = { readrequest : readqueueentity;
                           rresult : Cstdio.BufferPlain.buffer_t }

  (** val readrequest : readqueueresult -> readqueueentity **)

  let readrequest r =
    r.readrequest

  (** val rresult : readqueueresult -> Cstdio.BufferPlain.buffer_t **)

  let rresult r =
    r.rresult

  type writequeueentity = { qfhash : string; qfpos : n;
                            qbuffer : Cstdio.BufferPlain.buffer_t }

  (** val qfhash : writequeueentity -> string **)

  let qfhash w =
    w.qfhash

  (** val qfpos : writequeueentity -> n **)

  let qfpos w =
    w.qfpos

  (** val qbuffer : writequeueentity -> Cstdio.BufferPlain.buffer_t **)

  let qbuffer w =
    w.qbuffer

  (** val qsize : positive **)

  let qsize =
    XO (XO (XI XH))

  type readqueue =
    readqueueentity list
    (* singleton inductive, whose constructor was mkreadqueue *)

  (** val rqueue : readqueue -> readqueueentity list **)

  let rqueue r =
    r

  type writequeue =
    writequeueentity list
    (* singleton inductive, whose constructor was mkwritequeue *)

  (** val wqueue : writequeue -> writequeueentity list **)

  let wqueue w =
    w

  type assemblycache = { acenvs : Environment.EnvironmentReadable.coq_E list;
                         acsize : nat;
                         acwriteenv : Environment.EnvironmentWritable.coq_E
                                      option;
                         acconfig : Configuration.configuration;
                         acwriteq : writequeue; acreadq : readqueue;
                         acfbstore : Store.FBlockListStore.coq_R;
                         ackstore : Store.KeyListStore.coq_R;
                         acfistore : Store.FileinformationStore.coq_R }

  (** val acenvs :
      assemblycache -> Environment.EnvironmentReadable.coq_E list **)

  let acenvs a =
    a.acenvs

  (** val acsize : assemblycache -> nat **)

  let acsize a =
    a.acsize

  (** val acwriteenv :
      assemblycache -> Environment.EnvironmentWritable.coq_E option **)

  let acwriteenv a =
    a.acwriteenv

  (** val acconfig : assemblycache -> Configuration.configuration **)

  let acconfig a =
    a.acconfig

  (** val acwriteq : assemblycache -> writequeue **)

  let acwriteq a =
    a.acwriteq

  (** val acreadq : assemblycache -> readqueue **)

  let acreadq a =
    a.acreadq

  (** val acfbstore : assemblycache -> Store.FBlockListStore.coq_R **)

  let acfbstore a =
    a.acfbstore

  (** val ackstore : assemblycache -> Store.KeyListStore.coq_R **)

  let ackstore a =
    a.ackstore

  (** val acfistore : assemblycache -> Store.FileinformationStore.coq_R **)

  let acfistore a =
    a.acfistore

  (** val prepare_assemblycache :
      Configuration.configuration -> positive -> bool -> assemblycache **)

  let prepare_assemblycache c size0 writeable =
    { acenvs = []; acsize = (Coq_Pos.to_nat size0); acwriteenv =
      (if writeable
       then Some (Environment.EnvironmentWritable.initial_environment c)
       else None);
      acconfig = c; acwriteq = []; acreadq = []; acfbstore =
      (Store.FBlockListStore.init c); ackstore = (Store.KeyListStore.init c);
      acfistore = (Store.FileinformationStore.init c) }

  (** val enqueue_write_request :
      assemblycache -> writequeueentity -> bool * assemblycache **)

  let enqueue_write_request ac req =
    let filtered_var = ac.acwriteenv in
    (match filtered_var with
     | Some writeenv ->
       let wq = ac.acwriteq in
       let ln = length wq in
       if N.leb (Conversion.pos2N qsize) (Conversion.nat2N ln)
       then (false, ac)
       else (true, { acenvs = ac.acenvs; acsize = ac.acsize; acwriteenv =
              (Some writeenv); acconfig = ac.acconfig; acwriteq =
              (req :: wq); acreadq = ac.acreadq; acfbstore = ac.acfbstore;
              ackstore = ac.ackstore; acfistore = ac.acfistore })
     | None -> (false, ac))

  (** val enqueue_read_request :
      assemblycache -> readqueueentity -> bool * assemblycache **)

  let enqueue_read_request ac req =
    let rq = ac.acreadq in
    let ln = length rq in
    if N.leb (Conversion.pos2N qsize) (Conversion.nat2N ln)
    then (false, ac)
    else (true, { acenvs = ac.acenvs; acsize = ac.acsize; acwriteenv =
           ac.acwriteenv; acconfig = ac.acconfig; acwriteq = ac.acwriteq;
           acreadq = (req :: rq); acfbstore = ac.acfbstore; ackstore =
           ac.ackstore; acfistore = ac.acfistore })

  (** val try_restore_assembly :
      assemblycache -> Assembly.aid_t ->
      Environment.EnvironmentReadable.coq_E option **)

  let try_restore_assembly ac sel_aid =
    let filtered_var = Store.KeyListStore.find sel_aid ac.ackstore in
    (match filtered_var with
     | Some ki ->
       Environment.EnvironmentReadable.restore_assembly ac.acconfig sel_aid ki
     | None -> None)

  (** val set_envs :
      assemblycache -> Environment.EnvironmentReadable.coq_E list ->
      assemblycache **)

  let set_envs ac0 envs =
    { acenvs = envs; acsize = ac0.acsize; acwriteenv = ac0.acwriteenv;
      acconfig = ac0.acconfig; acwriteq = ac0.acwriteq; acreadq =
      ac0.acreadq; acfbstore = ac0.acfbstore; ackstore = ac0.ackstore;
      acfistore = ac0.acfistore }

  (** val add_fileinformation :
      assemblycache -> Filesupport.fileinformation -> assemblycache **)

  let add_fileinformation ac0 fi =
    { acenvs = ac0.acenvs; acsize = ac0.acsize; acwriteenv = ac0.acwriteenv;
      acconfig = ac0.acconfig; acwriteq = ac0.acwriteq; acreadq =
      ac0.acreadq; acfbstore = ac0.acfbstore; ackstore = ac0.ackstore;
      acfistore =
      (Store.FileinformationStore.add fi.Filesupport.fname fi ac0.acfistore) }

  (** val add_fileblockinformation :
      assemblycache -> string -> Assembly.blockinformation -> assemblycache **)

  let add_fileblockinformation ac0 fhash0 bi =
    { acenvs = ac0.acenvs; acsize = ac0.acsize; acwriteenv = ac0.acwriteenv;
      acconfig = ac0.acconfig; acwriteq = ac0.acwriteq; acreadq =
      ac0.acreadq; acfbstore =
      (Store.FBlockListStore.add fhash0 bi ac0.acfbstore); ackstore =
      ac0.ackstore; acfistore = ac0.acfistore }

  (** val ensure_assembly :
      assemblycache -> Assembly.aid_t ->
      (Environment.EnvironmentReadable.coq_E * assemblycache) option **)

  let ensure_assembly ac0 sel_aid =
    let filtered_var = ac0.acenvs in
    (match filtered_var with
     | [] ->
       let filtered_var0 = try_restore_assembly ac0 sel_aid in
       (match filtered_var0 with
        | Some env -> Some (env, (set_envs ac0 (env :: [])))
        | None -> None)
     | e1 :: r ->
       (match r with
        | [] ->
          if (=) e1.Environment.cur_assembly.Assembly.aid sel_aid
          then Some (e1, ac0)
          else let filtered_var0 = try_restore_assembly ac0 sel_aid in
               (match filtered_var0 with
                | Some env ->
                  if eqb ac0.acsize (S O)
                  then Some (env, (set_envs ac0 (env :: [])))
                  else Some (env, (set_envs ac0 (env :: (e1 :: []))))
                | None -> None)
        | e :: l ->
          let r0 = e :: l in
          if (=) e1.Environment.cur_assembly.Assembly.aid sel_aid
          then Some (e1, ac0)
          else let found =
                 filter (fun e0 ->
                   (=) e0.Environment.cur_assembly.Assembly.aid sel_aid) r0
               in
               (match found with
                | [] ->
                  let filtered_var0 = try_restore_assembly ac0 sel_aid in
                  (match filtered_var0 with
                   | Some env ->
                     let lr =
                       if leb ac0.acsize (length ac0.acenvs)
                       then removelast ac0.acenvs
                       else ac0.acenvs
                     in
                     Some (env, (set_envs ac0 (env :: lr)))
                   | None -> None)
                | efound :: _ ->
                  let r' =
                    filter (fun e0 ->
                      negb
                        ((=) e0.Environment.cur_assembly.Assembly.aid sel_aid))
                      r0
                  in
                  Some (efound, (set_envs ac0 (efound :: (e1 :: r')))))))

  (** val run_read_requests :
      assemblycache -> readqueueentity list -> readqueueresult list ->
      readqueueentity list -> (readqueueresult list * readqueueentity
      list) * assemblycache **)

  let rec run_read_requests ac0 reqs res failed =
    match reqs with
    | [] -> ((res, failed), ac0)
    | h :: r ->
      let aid0 = h.rqaid in
      let filtered_var = ensure_assembly ac0 aid0 in
      (match filtered_var with
       | Some p ->
         let (env, ac1) = p in
         let buf = Cstdio.BufferPlain.buffer_create h.rqrlen in
         let n0 =
           Assembly.assembly_get_content env.Environment.cur_buffer h.rqrlen
             h.rqapos buf
         in
         let ok =
           (&&) (N.ltb N0 n0)
             ((||) ((=) h.rqchecksum "")
               ((=) (Cstdio.BufferPlain.calc_checksum buf) h.rqchecksum))
         in
         if ok
         then run_read_requests ac1 r ({ readrequest = h; rresult =
                buf } :: res) failed
         else run_read_requests ac1 r res (h :: failed)
       | None -> run_read_requests ac0 r res (h :: failed))

  (** val run_write_requests :
      assemblycache -> writequeueentity list -> assemblycache option **)

  let rec run_write_requests ac0 reqs =
    let filtered_var = (reqs, ac0.acwriteenv) in
    let (wildcard', wildcard'0) = filtered_var in
    (match wildcard' with
     | [] -> (match wildcard'0 with
              | Some _ -> Some ac0
              | None -> None)
     | h :: r ->
       (match wildcard'0 with
        | Some writeenv ->
          let fhash0 = h.qfhash in
          let fpos = h.qfpos in
          let filtered_var0 =
            Environment.EnvironmentWritable.backup writeenv fhash0 fpos
              h.qbuffer
          in
          (match filtered_var0 with
           | Some p ->
             let (env, p0) = p in
             let (bi, kis) = p0 in
             let ackstore' =
               match kis with
               | Some p1 ->
                 let (aid0, ki) = p1 in
                 Store.KeyListStore.add aid0 ki ac0.ackstore
               | None -> ac0.ackstore
             in
             let ac1 = { acenvs = ac0.acenvs; acsize = ac0.acsize;
               acwriteenv = (Some env); acconfig = ac0.acconfig; acwriteq =
               []; acreadq = ac0.acreadq; acfbstore =
               (Store.FBlockListStore.add fhash0 bi ac0.acfbstore);
               ackstore = ackstore'; acfistore = ac0.acfistore }
             in
             run_write_requests ac1 r
           | None -> None)
        | None -> None))

  (** val iterate_read_queue_report :
      assemblycache -> (readqueueresult list * readqueueentity
      list) * assemblycache **)

  let iterate_read_queue_report ac0 =
    let filtered_var = ac0.acreadq in
    (match filtered_var with
     | [] -> (([], []), ac0)
     | r :: l ->
       let rq = r :: l in
       let ac1 = { acenvs = ac0.acenvs; acsize = ac0.acsize; acwriteenv =
         ac0.acwriteenv; acconfig = ac0.acconfig; acwriteq = ac0.acwriteq;
         acreadq = []; acfbstore = ac0.acfbstore; ackstore = ac0.ackstore;
         acfistore = ac0.acfistore }
       in
       run_read_requests ac1 rq [] [])

  (** val iterate_read_queue :
      assemblycache -> readqueueresult list * assemblycache **)

  let iterate_read_queue ac0 =
    let filtered_var = iterate_read_queue_report ac0 in
    let (p, ac1) = filtered_var in let (res, _) = p in (res, ac1)

  (** val iterate_write_queue : assemblycache -> assemblycache option **)

  let iterate_write_queue ac0 =
    let filtered_var = (ac0.acwriteenv, ac0.acwriteq) in
    let (wildcard', wq) = filtered_var in
    (match wildcard' with
     | Some _ ->
       (match wq with
        | [] -> Some ac0
        | w :: l -> let wq0 = w :: l in run_write_requests ac0 wq0)
     | None -> Some ac0)

  (** val flush : assemblycache -> assemblycache option **)

  let flush ac0 =
    let filtered_var = ac0.acwriteenv in
    (match filtered_var with
     | Some writeenv ->
       let filtered_var0 =
         Environment.EnvironmentWritable.finalise_and_recreate_assembly
           writeenv
       in
       (match filtered_var0 with
        | Some p ->
          let (env', p0) = p in
          let (aid0, ki) = p0 in
          let ackstore' = Store.KeyListStore.add aid0 ki ac0.ackstore in
          Some { acenvs = []; acsize = ac0.acsize; acwriteenv = (Some env');
          acconfig = ac0.acconfig; acwriteq = ac0.acwriteq; acreadq =
          ac0.acreadq; acfbstore = ac0.acfbstore; ackstore = ackstore';
          acfistore = ac0.acfistore }
        | None ->
          if N.eqb writeenv.Environment.cur_assembly.Assembly.apos N0
          then Some ac0
          else None)
     | None -> Some ac0)

  (** val close : assemblycache -> assemblycache option **)

  let close ac0 =
    let filtered_var = ac0.acwriteenv in
    (match filtered_var with
     | Some writeenv ->
       let filtered_var0 =
         Environment.EnvironmentWritable.finalise_assembly writeenv
       in
       (match filtered_var0 with
        | Some p ->
          let (aid0, ki) = p in
          let ackstore' = Store.KeyListStore.add aid0 ki ac0.ackstore in
          Some { acenvs = []; acsize = ac0.acsize; acwriteenv = (Some
          (Environment.EnvironmentWritable.initial_environment ac0.acconfig));
          acconfig = ac0.acconfig; acwriteq = ac0.acwriteq; acreadq =
          ac0.acreadq; acfbstore = ac0.acfbstore; ackstore = ackstore';
          acfistore = ac0.acfistore }
        | None ->
          if N.eqb writeenv.Environment.cur_assembly.Assembly.apos N0
          then Some ac0
          else None)
     | None -> Some ac0)
 end

type 'x compare2 =
| LT
| EQ
| GT

module type OrderedType =
 sig
  type t

  val compare : t -> t -> t compare2

  val eq_dec : t -> t -> bool
 end

module OrderedTypeFacts =
 functor (O:OrderedType) ->
 struct
  module TO =
   struct
    type t = O.t
   end

  module IsTO =
   struct
   end

  module OrderTac = MakeOrderTac(TO)(IsTO)

  (** val eq_dec : O.t -> O.t -> bool **)

  let eq_dec =
    O.eq_dec

  (** val lt_dec : O.t -> O.t -> bool **)

  let lt_dec x y =
    match O.compare x y with
    | LT -> true
    | _ -> false

  (** val eqb : O.t -> O.t -> bool **)

  let eqb x y =
    if eq_dec x y then true else false
 end

module KeyOrderedType =
 functor (O:OrderedType) ->
 struct
  module MO = OrderedTypeFacts(O)
 end

module String_as_OT =
 struct
  type t = string

  (** val cmp : string -> string -> comparison **)

  let cmp =
    compare1

  (** val compare : string -> string -> string compare2 **)

  let compare a b =
    match cmp a b with
    | Eq -> EQ
    | Lt -> LT
    | Gt -> GT

  (** val eq_dec : string -> string -> bool **)

  let eq_dec =
    (=)
 end

module Raw =
 functor (X:OrderedType) ->
 struct
  module MX = OrderedTypeFacts(X)

  module PX = KeyOrderedType(X)

  type key = X.t

  type 'elt t = (X.t * 'elt) list

  (** val empty : 'a1 t **)

  let empty =
    []

  (** val is_empty : 'a1 t -> bool **)

  let is_empty = function
  | [] -> true
  | _ :: _ -> false

  (** val mem : key -> 'a1 t -> bool **)

  let rec mem k = function
  | [] -> false
  | p :: l ->
    let (k', _) = p in
    (match X.compare k k' with
     | LT -> false
     | EQ -> true
     | GT -> mem k l)

  (** val find : key -> 'a1 t -> 'a1 option **)

  let rec find k = function
  | [] -> None
  | p :: s' ->
    let (k', x) = p in
    (match X.compare k k' with
     | LT -> None
     | EQ -> Some x
     | GT -> find k s')

  (** val add : key -> 'a1 -> 'a1 t -> 'a1 t **)

  let rec add k x s = match s with
  | [] -> (k, x) :: []
  | p :: l ->
    let (k', y) = p in
    (match X.compare k k' with
     | LT -> (k, x) :: s
     | EQ -> (k, x) :: l
     | GT -> (k', y) :: (add k x l))

  (** val remove : key -> 'a1 t -> 'a1 t **)

  let rec remove k s = match s with
  | [] -> []
  | p :: l ->
    let (k', x) = p in
    (match X.compare k k' with
     | LT -> s
     | EQ -> l
     | GT -> (k', x) :: (remove k l))

  (** val elements : 'a1 t -> 'a1 t **)

  let elements m =
    m

  (** val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2 **)

  let rec fold f m acc =
    match m with
    | [] -> acc
    | p :: m' -> let (k, e) = p in fold f m' (f k e acc)

  (** val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool **)

  let rec equal cmp0 m m' =
    match m with
    | [] -> (match m' with
             | [] -> true
             | _ :: _ -> false)
    | p :: l ->
      let (x, e) = p in
      (match m' with
       | [] -> false
       | p0 :: l' ->
         let (x', e') = p0 in
         (match X.compare x x' with
          | EQ -> (&&) (cmp0 e e') (equal cmp0 l l')
          | _ -> false))

  (** val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t **)

  let rec map f = function
  | [] -> []
  | p :: m' -> let (k, e) = p in (k, (f e)) :: (map f m')

  (** val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t **)

  let rec mapi f = function
  | [] -> []
  | p :: m' -> let (k, e) = p in (k, (f k e)) :: (mapi f m')

  (** val option_cons :
      key -> 'a1 option -> (key * 'a1) list -> (key * 'a1) list **)

  let option_cons k o l =
    match o with
    | Some e -> (k, e) :: l
    | None -> l

  (** val map2_l :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a3 t **)

  let rec map2_l f = function
  | [] -> []
  | p :: l -> let (k, e) = p in option_cons k (f (Some e) None) (map2_l f l)

  (** val map2_r :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a2 t -> 'a3 t **)

  let rec map2_r f = function
  | [] -> []
  | p :: l' ->
    let (k, e') = p in option_cons k (f None (Some e')) (map2_r f l')

  (** val map2 :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t **)

  let rec map2 f m = match m with
  | [] -> map2_r f
  | p :: l ->
    let (k, e) = p in
    let rec map2_aux m' = match m' with
    | [] -> map2_l f m
    | p0 :: l' ->
      let (k', e') = p0 in
      (match X.compare k k' with
       | LT -> option_cons k (f (Some e) None) (map2 f l m')
       | EQ -> option_cons k (f (Some e) (Some e')) (map2 f l l')
       | GT -> option_cons k' (f None (Some e')) (map2_aux l'))
    in map2_aux

  (** val combine : 'a1 t -> 'a2 t -> ('a1 option * 'a2 option) t **)

  let rec combine m = match m with
  | [] -> map (fun e' -> (None, (Some e')))
  | p :: l ->
    let (k, e) = p in
    let rec combine_aux m' = match m' with
    | [] -> map (fun e0 -> ((Some e0), None)) m
    | p0 :: l' ->
      let (k', e') = p0 in
      (match X.compare k k' with
       | LT -> (k, ((Some e), None)) :: (combine l m')
       | EQ -> (k, ((Some e), (Some e'))) :: (combine l l')
       | GT -> (k', (None, (Some e'))) :: (combine_aux l'))
    in combine_aux

  (** val fold_right_pair :
      ('a1 -> 'a2 -> 'a3 -> 'a3) -> ('a1 * 'a2) list -> 'a3 -> 'a3 **)

  let fold_right_pair f l i =
    fold_right (fun p -> f (fst p) (snd p)) i l

  (** val map2_alt :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t ->
      (key * 'a3) list **)

  let map2_alt f m m' =
    let m0 = combine m m' in
    let m1 = map (fun p -> f (fst p) (snd p)) m0 in
    fold_right_pair option_cons m1 []

  (** val at_least_one :
      'a1 option -> 'a2 option -> ('a1 option * 'a2 option) option **)

  let at_least_one o o' =
    match o with
    | Some _ -> Some (o, o')
    | None -> (match o' with
               | Some _ -> Some (o, o')
               | None -> None)

  (** val at_least_one_then_f :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 option -> 'a2 option ->
      'a3 option **)

  let at_least_one_then_f f o o' =
    match o with
    | Some _ -> f o o'
    | None -> (match o' with
               | Some _ -> f o o'
               | None -> None)
 end

module Make =
 functor (X:OrderedType) ->
 struct
  module Raw = Raw(X)

  module E = X

  type key = E.t

  type 'elt slist =
    'elt Raw.t
    (* singleton inductive, whose constructor was Build_slist *)

  (** val this : 'a1 slist -> 'a1 Raw.t **)

  let this s =
    s

  type 'elt t = 'elt slist

  (** val empty : 'a1 t **)

  let empty =
    Raw.empty

  (** val is_empty : 'a1 t -> bool **)

  let is_empty =
    Raw.is_empty

  (** val add : key -> 'a1 -> 'a1 t -> 'a1 t **)

  let add =
    Raw.add

  (** val find : key -> 'a1 t -> 'a1 option **)

  let find =
    Raw.find

  (** val remove : key -> 'a1 t -> 'a1 t **)

  let remove =
    Raw.remove

  (** val mem : key -> 'a1 t -> bool **)

  let mem =
    Raw.mem

  (** val map : ('a1 -> 'a2) -> 'a1 t -> 'a2 t **)

  let map =
    Raw.map

  (** val mapi : (key -> 'a1 -> 'a2) -> 'a1 t -> 'a2 t **)

  let mapi =
    Raw.mapi

  (** val map2 :
      ('a1 option -> 'a2 option -> 'a3 option) -> 'a1 t -> 'a2 t -> 'a3 t **)

  let map2 =
    Raw.map2

  (** val elements : 'a1 t -> (key * 'a1) list **)

  let elements =
    Raw.elements

  (** val cardinal : 'a1 t -> nat **)

  let cardinal =
    length

  (** val fold : (key -> 'a1 -> 'a2 -> 'a2) -> 'a1 t -> 'a2 -> 'a2 **)

  let fold =
    Raw.fold

  (** val equal : ('a1 -> 'a1 -> bool) -> 'a1 t -> 'a1 t -> bool **)

  let equal =
    Raw.equal
 end

module Distribution =
 struct
  module SMap = Make(String_as_OT)

  type copy_result =
  | Copied
  | Present
  | Retry of z
  | Failed of z

  (** val copy_result_rect :
      'a1 -> 'a1 -> (z -> 'a1) -> (z -> 'a1) -> copy_result -> 'a1 **)

  let copy_result_rect f f0 f1 f2 = function
  | Copied -> f
  | Present -> f0
  | Retry code0 -> f1 code0
  | Failed code0 -> f2 code0

  (** val copy_result_rec :
      'a1 -> 'a1 -> (z -> 'a1) -> (z -> 'a1) -> copy_result -> 'a1 **)

  let copy_result_rec f f0 f1 f2 = function
  | Copied -> f
  | Present -> f0
  | Retry code0 -> f1 code0
  | Failed code0 -> f2 code0

  (** val is_ok : copy_result -> bool **)

  let is_ok = function
  | Copied -> true
  | Present -> true
  | _ -> false

  type 'a lookup =
  | Found of 'a
  | Missing
  | Unreachable of z

  (** val lookup_rect :
      ('a1 -> 'a2) -> 'a2 -> (z -> 'a2) -> 'a1 lookup -> 'a2 **)

  let lookup_rect f f0 f1 = function
  | Found a -> f a
  | Missing -> f0
  | Unreachable code0 -> f1 code0

  (** val lookup_rec :
      ('a1 -> 'a2) -> 'a2 -> (z -> 'a2) -> 'a1 lookup -> 'a2 **)

  let lookup_rec f f0 f1 = function
  | Found a -> f a
  | Missing -> f0
  | Unreachable code0 -> f1 code0

  type direction =
  | PUT
  | GET

  (** val direction_rect : 'a1 -> 'a1 -> direction -> 'a1 **)

  let direction_rect f f0 = function
  | PUT -> f
  | GET -> f0

  (** val direction_rec : 'a1 -> 'a1 -> direction -> 'a1 **)

  let direction_rec f f0 = function
  | PUT -> f
  | GET -> f0

  type retrypolicy = { max_attempts : nat; base_delay_ms : n;
                       max_delay_ms : n; deadline_ms : n }

  (** val max_attempts : retrypolicy -> nat **)

  let max_attempts r =
    r.max_attempts

  (** val base_delay_ms : retrypolicy -> n **)

  let base_delay_ms r =
    r.base_delay_ms

  (** val max_delay_ms : retrypolicy -> n **)

  let max_delay_ms r =
    r.max_delay_ms

  (** val deadline_ms : retrypolicy -> n **)

  let deadline_ms r =
    r.deadline_ms

  (** val chunk_size : n **)

  let chunk_size =
    Assembly.chunksize_N

  type ('cONN, 'cREDS) sink = { name : string; creds : 'cREDS;
                                connection : 'cONN; localchunks : string;
                                retry : retrypolicy }

  (** val name : ('a1, 'a2) sink -> string **)

  let name s =
    s.name

  (** val creds : ('a1, 'a2) sink -> 'a2 **)

  let creds s =
    s.creds

  (** val connection : ('a1, 'a2) sink -> 'a1 **)

  let connection s =
    s.connection

  (** val localchunks : ('a1, 'a2) sink -> string **)

  let localchunks s =
    s.localchunks

  (** val retry : ('a1, 'a2) sink -> retrypolicy **)

  let retry s =
    s.retry

  module type SINK =
   sig
    type coq_K = string

    type coq_CONN

    type coq_CREDS

    type coq_Sink = (coq_CONN, coq_CREDS) sink

    val init : Configuration.configuration -> string SMap.t -> coq_Sink option

    val put : coq_K -> coq_Sink -> coq_Sink * copy_result

    val get : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val list_n : n -> coq_Sink -> coq_Sink * coq_K list

    val size : coq_K -> coq_Sink -> coq_Sink * n lookup

    val hash_range :
      coq_K -> string -> n -> n -> coq_Sink -> coq_Sink * string lookup

    val remove : coq_K -> coq_Sink -> coq_Sink * copy_result

    val put_side : coq_K -> string -> coq_Sink -> coq_Sink * copy_result

    val get_side : coq_K -> n -> string -> coq_Sink -> coq_Sink * bool lookup
   end

  (** val no_sink_dir : z **)

  let no_sink_dir =
    Zneg (XI (XO (XO (XI (XO (XI (XI (XI (XI XH)))))))))

  (** val copy_failed : z **)

  let copy_failed =
    Zneg (XO (XI (XO (XI (XO (XI (XI (XI (XI XH)))))))))

  (** val wrong_size : z **)

  let wrong_size =
    Zneg (XI (XI (XO (XI (XO (XI (XI (XI (XI XH)))))))))

  (** val mkdir_failed : z **)

  let mkdir_failed =
    Zneg (XO (XO (XI (XI (XO (XI (XI (XI (XI XH)))))))))

  (** val no_source : z **)

  let no_source =
    Zneg (XI (XO (XI (XI (XO (XI (XI (XI (XI XH)))))))))

  (** val remove_failed : z **)

  let remove_failed =
    Zneg (XO (XI (XI (XI (XO (XI (XI (XI (XI XH)))))))))

  (** val read_failed : z **)

  let read_failed =
    Zneg (XO (XO (XO (XO (XI (XI (XI (XI (XI XH)))))))))

  (** val no_result : z **)

  let no_result =
    Zneg (XI (XO (XO (XO (XI (XI (XI (XI (XI XH)))))))))

  (** val bad_hash : z **)

  let bad_hash =
    Zneg (XO (XI (XO (XO (XI (XI (XI (XI (XI XH)))))))))

  (** val hedged_out : z **)

  let hedged_out =
    Zneg (XI (XI (XO (XO (XI (XI (XI (XI (XI XH)))))))))

  (** val local_path : ('a1, 'a2) sink -> string -> string **)

  let local_path s k =
    (^) s.localchunks ((^) "/" k)

  (** val is_chunk_file : Filesystem.path -> bool **)

  let is_chunk_file p =
    (&&) (Filesystem.Path.file_exists p)
      (N.eqb (Filesystem.Path.file_size p) chunk_size)

  (** val clear_partial : Filesystem.path -> bool **)

  let clear_partial p =
    (||) (negb (Filesystem.Path.file_exists p)) (Filesystem.remove p)

  (** val ensure_parent : Filesystem.path -> bool **)

  let ensure_parent p =
    let dir = Filesystem.Path.parent p in
    (||) (Filesystem.Path.is_directory dir)
      (Filesystem.create_directories dir)

  (** val close_with : Cstdio.fptr -> string lookup -> string lookup **)

  let close_with f r =
    match Cstdio.fclose f with
    | Some _ -> r
    | None -> Unreachable read_failed

  (** val hmac_sha3_256 : string -> string -> string **)

  let hmac_sha3_256 = Elykseer_crypto.Hmac.Sha3_256.string

  (** val buffer_mac :
      string -> n -> n -> Cstdio.BufferEncrypted.buffer_t -> string **)

  let buffer_mac = fun key offset len b ->
   Elykseer_base.Curlio.mac ~key ~offset:(Conversion.n2i offset) ~length:(Conversion.n2i len)
     (String.init (Mlcpp_cstdio.Cstdio.File.Buffer.size b) (Mlcpp_cstdio.Cstdio.File.Buffer.get b))

  (** val buffer_digest :
      string -> n -> n -> Cstdio.BufferEncrypted.buffer_t -> string **)

  let buffer_digest key0 offset len b =
    if (=) key0 ""
    then Cstdio.BufferEncrypted.calc_checksum b
    else buffer_mac key0 offset len b

  (** val digest_file_range : string -> string -> n -> n -> string lookup **)

  let digest_file_range key0 p offset len =
    match Cstdio.fopen p Cstdio.read_mode with
    | Some f ->
      (match Cstdio.fseek f offset with
       | Some f' ->
         (match Cstdio.fread f' len with
          | Some p0 ->
            let (n0, b) = p0 in
            close_with f
              (if N.eqb n0 len
               then Found
                      (buffer_digest key0 offset len
                        (Cstdio.BufferEncrypted.from_buffer b))
               else Unreachable read_failed)
          | None -> close_with f (Unreachable read_failed))
       | None -> close_with f (Unreachable read_failed))
    | None -> Unreachable read_failed

  (** val hash_file_range : string -> n -> n -> string lookup **)

  let hash_file_range p offset len =
    digest_file_range "" p offset len

  (** val sample : (n -> n) -> nat -> 'a1 list -> 'a1 list **)

  let rec sample rand n0 ls =
    match n0 with
    | O -> []
    | S n' ->
      (match ls with
       | [] -> []
       | x0 :: _ ->
         let i =
           N.to_nat (N.modulo (rand (N.of_nat n0)) (N.of_nat (length ls)))
         in
         (nth i ls x0) :: (sample rand n'
                            (app (Utilities.take_list i ls)
                              (Utilities.drop_list (S i) ls))))

  (** val is_chunk_name : string -> bool **)

  let is_chunk_name n0 =
    (=) (substring (sub (length0 n0) (S (S (S (S O))))) (S (S (S (S O)))) n0)
      ".lxr"

  type fssink =
    string
    (* singleton inductive, whose constructor was mkfssink *)

  (** val fsbasepath : fssink -> string **)

  let fsbasepath f =
    f

  type fscredentials =
    string
    (* singleton inductive, whose constructor was mkfscredentials *)

  (** val fsuser : fscredentials -> string **)

  let fsuser f =
    f

  (** val fs_default_retry : retrypolicy **)

  let fs_default_retry =
    { max_attempts = (S (S O)); base_delay_ms = (Npos (XO (XO (XI (XO (XO (XI
      XH))))))); max_delay_ms = (Npos (XO (XO (XO (XI (XO (XI (XI (XI (XI
      XH)))))))))); deadline_ms = (Npos (XO (XO (XO (XO (XI (XO (XO (XO (XI
      (XI (XI (XO (XO XH)))))))))))))) }

  module FSSink =
   struct
    type coq_K = string

    type coq_CONN = fssink

    type coq_CREDS = fscredentials

    type coq_Sink = (coq_CONN, coq_CREDS) sink

    (** val init :
        Configuration.configuration -> string SMap.t -> coq_Sink option **)

    let init c s =
      match SMap.find "basepath" s with
      | Some p ->
        (match SMap.find "user" s with
         | Some u ->
           (match SMap.find "name" s with
            | Some n0 ->
              Some { name = n0; creds = u; connection = p; localchunks =
                c.Configuration.path_chunks; retry = fs_default_retry }
            | None -> None)
         | None -> None)
      | None -> None

    (** val sink_path : coq_Sink -> coq_K -> string **)

    let sink_path s k =
      (^) s.connection ((^) "/" k)

    (** val part_path : coq_Sink -> coq_K -> string **)

    let part_path s k =
      (^) (sink_path s k) ((^) "." ((^) (Utilities.sha3_256 s.name) ".part"))

    (** val atomic_copy :
        Filesystem.path -> Filesystem.path -> Filesystem.path -> copy_result **)

    let atomic_copy src tgt part =
      if negb (ensure_parent tgt)
      then Retry mkdir_failed
      else if negb (clear_partial part)
           then Failed remove_failed
           else if negb (Filesystem.copy_file src part)
                then if clear_partial part
                     then Retry copy_failed
                     else Failed remove_failed
                else if Filesystem.rename part tgt
                     then Copied
                     else Retry copy_failed

    (** val put : coq_K -> coq_Sink -> coq_Sink * copy_result **)

    let put k s =
      let base = Filesystem.Path.from_string s.connection in
      let src = Filesystem.Path.from_string (local_path s k) in
      let tgt = Filesystem.Path.from_string (sink_path s k) in
      let part = Filesystem.Path.from_string (part_path s k) in
      (s,
      (if negb (Filesystem.Path.is_directory base)
       then Failed no_sink_dir
       else if is_chunk_file tgt
            then Present
            else if negb (is_chunk_file src)
                 then Failed wrong_size
                 else atomic_copy src tgt part))

    (** val get : coq_K -> string -> coq_Sink -> coq_Sink * copy_result **)

    let get k file s =
      let base = Filesystem.Path.from_string s.connection in
      let src = Filesystem.Path.from_string (sink_path s k) in
      let tgt = Filesystem.Path.from_string file in
      (s,
      (if is_chunk_file tgt
       then Present
       else if negb (Filesystem.Path.is_directory base)
            then Failed no_sink_dir
            else if negb (Filesystem.Path.file_exists src)
                 then Failed no_source
                 else if negb (clear_partial tgt)
                      then Failed remove_failed
                      else if negb (ensure_parent tgt)
                           then Retry mkdir_failed
                           else if negb (Filesystem.copy_file src tgt)
                                then Retry copy_failed
                                else if N.eqb (Filesystem.Path.file_size tgt)
                                          chunk_size
                                     then Copied
                                     else if Filesystem.remove tgt
                                          then Failed wrong_size
                                          else Failed remove_failed))

    (** val list_keys : coq_Sink -> coq_K list **)

    let list_keys s =
      let fname0 = fun de ->
        Filesystem.Path.to_string
          (Filesystem.Path.filename (Filesystem.Direntry.as_path de))
      in
      let base = Filesystem.Path.from_string s.connection in
      Filesystem.list_directory base [] (fun d1 acc1 ->
        if negb (Filesystem.Direntry.is_directory d1)
        then acc1
        else Filesystem.list_directory (Filesystem.Direntry.as_path d1) acc1
               (fun d2 acc2 ->
               if negb (Filesystem.Direntry.is_directory d2)
               then acc2
               else Filesystem.list_directory
                      (Filesystem.Direntry.as_path d2) acc2 (fun d3 acc3 ->
                      if (&&) (Filesystem.Direntry.is_regular_file d3)
                           (is_chunk_name (fname0 d3))
                      then ((^) (fname0 d1)
                             ((^) "/" ((^) (fname0 d2) ((^) "/" (fname0 d3))))) :: acc3
                      else acc3)))

    (** val list_n : n -> coq_Sink -> coq_Sink * coq_K list **)

    let list_n n0 s =
      (s, (sample Utilities.rnd (N.to_nat n0) (list_keys s)))

    (** val size : coq_K -> coq_Sink -> coq_Sink * n lookup **)

    let size k s =
      let base = Filesystem.Path.from_string s.connection in
      let p = Filesystem.Path.from_string (sink_path s k) in
      (s,
      (if negb (Filesystem.Path.is_directory base)
       then Unreachable no_sink_dir
       else if Filesystem.Path.is_regular_file p
            then Found (Filesystem.Path.file_size p)
            else Missing))

    (** val hash_range :
        coq_K -> string -> n -> n -> coq_Sink -> coq_Sink * string lookup **)

    let hash_range k key0 offset len s =
      let base = Filesystem.Path.from_string s.connection in
      let p = Filesystem.Path.from_string (sink_path s k) in
      (s,
      (if negb (Filesystem.Path.is_directory base)
       then Unreachable no_sink_dir
       else if Filesystem.Path.is_regular_file p
            then digest_file_range key0 (sink_path s k) offset len
            else Missing))

    (** val remove : coq_K -> coq_Sink -> coq_Sink * copy_result **)

    let remove k s =
      let base = Filesystem.Path.from_string s.connection in
      let p = Filesystem.Path.from_string (sink_path s k) in
      (s,
      (if negb (Filesystem.Path.is_directory base)
       then Failed no_sink_dir
       else if negb (Filesystem.Path.file_exists p)
            then Present
            else if Filesystem.remove p then Copied else Failed remove_failed))

    (** val put_side :
        coq_K -> string -> coq_Sink -> coq_Sink * copy_result **)

    let put_side k file s =
      let base = Filesystem.Path.from_string s.connection in
      (s,
      (if negb (Filesystem.Path.is_directory base)
       then Failed no_sink_dir
       else atomic_copy (Filesystem.Path.from_string file)
              (Filesystem.Path.from_string (sink_path s k))
              (Filesystem.Path.from_string (part_path s k))))

    (** val get_side :
        coq_K -> n -> string -> coq_Sink -> coq_Sink * bool lookup **)

    let get_side k len file s =
      let base = Filesystem.Path.from_string s.connection in
      let src = Filesystem.Path.from_string (sink_path s k) in
      let tgt = Filesystem.Path.from_string file in
      (s,
      (if negb (Filesystem.Path.is_directory base)
       then Unreachable no_sink_dir
       else if negb (Filesystem.Path.is_regular_file src)
            then Missing
            else if negb (N.eqb (Filesystem.Path.file_size src) len)
                 then Found false
                 else if negb (clear_partial tgt)
                      then Unreachable remove_failed
                      else if negb (ensure_parent tgt)
                           then Unreachable mkdir_failed
                           else if Filesystem.copy_file src tgt
                                then Found true
                                else Unreachable copy_failed))
   end

  (** val is_2xx : z -> bool **)

  let is_2xx code0 =
    (&&) (Z.leb (Zpos (XO (XO (XO (XI (XO (XO (XI XH)))))))) code0)
      (Z.ltb code0 (Zpos (XO (XO (XI (XI (XO (XI (XO (XO XH))))))))))

  (** val s3_result : z -> copy_result **)

  let s3_result code0 =
    if is_2xx code0
    then Copied
    else if (||)
              ((||)
                ((||) (Z.ltb code0 Z0)
                  (Z.leb (Zpos (XO (XO (XI (XO (XI (XI (XI (XI XH)))))))))
                    code0))
                (Z.eqb code0 (Zpos (XI (XO (XI (XI (XO (XI (XO (XI
                  XH)))))))))))
              (Z.eqb code0 (Zpos (XO (XO (XO (XI (XI (XO (XO (XI XH))))))))))
         then Retry code0
         else Failed code0

  (** val http_absent : z -> bool **)

  let http_absent code0 =
    Z.eqb code0 (Zpos (XO (XO (XI (XO (XI (XO (XO (XI XH)))))))))

  (** val curl_permanent : z list **)

  let curl_permanent =
    (Zneg XH) :: ((Zneg (XI XH)) :: ((Zneg (XI (XO (XO XH)))) :: ((Zneg (XI
      (XI (XO (XO (XI XH)))))) :: ((Zneg (XO (XO (XI (XI (XI
      XH)))))) :: ((Zneg (XI (XI (XO (XO (XO (XO XH))))))) :: ((Zneg (XO (XI
      (XI (XI (XO (XO XH))))))) :: []))))))

  (** val curl_result : z -> copy_result **)

  let curl_result code0 =
    if existsb (Z.eqb code0) curl_permanent
    then Failed code0
    else s3_result code0

  (** val curl_absent : z -> bool **)

  let curl_absent code0 =
    (||) (Z.eqb code0 (Zpos (XO (XO (XI (XO (XI (XO (XO (XI XH))))))))))
      (Z.eqb code0 (Zneg (XO (XI (XI (XI (XO (XO XH))))))))

  (** val rclone_permanent : z list **)

  let rclone_permanent =
    (Zpos (XO XH)) :: ((Zpos (XI XH)) :: ((Zpos (XO (XO XH))) :: ((Zpos (XO
      (XI XH))) :: ((Zpos (XI (XI XH))) :: ((Zpos (XO (XO (XO
      XH)))) :: ((Zpos (XO (XI (XO XH)))) :: ((Zpos (XI (XI (XI (XI (XI (XI
      XH))))))) :: [])))))))

  (** val rclone_result : z -> copy_result **)

  let rclone_result code0 =
    if Z.eqb code0 Z0
    then Copied
    else if existsb (Z.eqb code0) rclone_permanent
         then Failed code0
         else Retry code0

  (** val rclone_absent : z -> bool **)

  let rclone_absent code0 =
    (||) (Z.eqb code0 (Zpos (XI XH))) (Z.eqb code0 (Zpos (XO (XO XH))))

  (** val object_lookup :
      (z -> copy_result) -> (z -> bool) -> z -> 'a1 -> 'a1 lookup **)

  let object_lookup result0 absent0 code0 a =
    if is_ok (result0 code0)
    then Found a
    else if absent0 code0 then Missing else Unreachable code0

  (** val s3_lookup : z -> 'a1 -> 'a1 lookup **)

  let s3_lookup code0 a =
    object_lookup s3_result http_absent code0 a

  (** val s3_default_retry : retrypolicy **)

  let s3_default_retry =
    { max_attempts = (S (S (S (S (S O))))); base_delay_ms = (Npos (XO (XO (XI
      (XO (XI (XI (XI (XI XH))))))))); max_delay_ms = (Npos (XO (XO (XO (XO
      (XI (XI (XO (XO (XI (XO (XI (XO (XI (XI XH)))))))))))))));
      deadline_ms = (Npos (XO (XO (XO (XO (XO (XO (XI (XI (XI (XI (XI (XO (XO
      (XI (XO (XO (XI (XO (XO XH)))))))))))))))))))) }

  module type TRANSPORT =
   sig
    type coq_CONN

    type coq_CREDS

    val init :
      Configuration.configuration -> string SMap.t -> (coq_CONN, coq_CREDS)
      sink option

    val resource : coq_CONN -> string -> string

    val put : coq_CONN -> coq_CREDS -> string -> string -> string -> z

    val get : coq_CONN -> coq_CREDS -> string -> string -> z

    val head : coq_CONN -> coq_CREDS -> string -> z * n

    val range :
      coq_CONN -> coq_CREDS -> string -> string -> n -> n -> z * (n * string)

    val delete : coq_CONN -> coq_CREDS -> string -> z

    val list : coq_CONN -> coq_CREDS -> string list

    val result : z -> copy_result

    val absent : z -> bool

    val skip_present : bool
   end

  module ObjectSink =
   functor (T:TRANSPORT) ->
   struct
    type coq_K = string

    type coq_CONN = T.coq_CONN

    type coq_CREDS = T.coq_CREDS

    type coq_Sink = (coq_CONN, coq_CREDS) sink

    (** val init :
        Configuration.configuration -> string SMap.t -> (T.coq_CONN,
        T.coq_CREDS) sink option **)

    let init =
      T.init

    (** val resource : coq_Sink -> coq_K -> string **)

    let resource s k =
      T.resource s.connection k

    (** val part_resource : coq_Sink -> coq_K -> string **)

    let part_resource s k =
      (^) (resource s k) ((^) "." ((^) (Utilities.sha3_256 s.name) ".part"))

    (** val size : coq_K -> coq_Sink -> coq_Sink * n lookup **)

    let size k s =
      let (code0, n0) = T.head s.connection s.creds (resource s k) in
      (s, (object_lookup T.result T.absent code0 n0))

    (** val held : coq_K -> coq_Sink -> bool **)

    let held k s =
      match snd (size k s) with
      | Found n0 -> N.eqb n0 chunk_size
      | _ -> false

    (** val upload : coq_K -> coq_Sink -> copy_result **)

    let upload k s =
      T.result
        (T.put s.connection s.creds (resource s k) (part_resource s k)
          (local_path s k))

    (** val put : coq_K -> coq_Sink -> coq_Sink * copy_result **)

    let put k s =
      (s,
        (if negb
              (is_chunk_file (Filesystem.Path.from_string (local_path s k)))
         then Failed wrong_size
         else if T.skip_present
              then if held k s then Present else upload k s
              else upload k s))

    (** val get : coq_K -> string -> coq_Sink -> coq_Sink * copy_result **)

    let get k file s =
      let p = Filesystem.Path.from_string file in
      (s,
      (if is_chunk_file p
       then Present
       else if negb (clear_partial p)
            then Failed remove_failed
            else (match T.result
                          (T.get s.connection s.creds (resource s k) file) with
                  | Copied ->
                    if N.eqb (Filesystem.Path.file_size p) chunk_size
                    then Copied
                    else if Filesystem.remove p
                         then Retry copy_failed
                         else Failed remove_failed
                  | x -> x)))

    (** val list_n : n -> coq_Sink -> coq_Sink * coq_K list **)

    let list_n n0 s =
      (s, (sample Utilities.rnd (N.to_nat n0) (T.list s.connection s.creds)))

    (** val hash_range :
        coq_K -> string -> n -> n -> coq_Sink -> coq_Sink * string lookup **)

    let hash_range k key0 offset len s =
      let (code0, p) =
        T.range s.connection s.creds (resource s k) key0 offset len
      in
      let (n0, h) = p in
      (s,
      (match object_lookup T.result T.absent code0 h with
       | Found h' ->
         if N.eqb n0 len then Found h' else Unreachable read_failed
       | x -> x))

    (** val delete_result : z -> copy_result **)

    let delete_result code0 =
      if is_ok (T.result code0)
      then Copied
      else if T.absent code0 then Present else T.result code0

    (** val remove : coq_K -> coq_Sink -> coq_Sink * copy_result **)

    let remove k s =
      (s,
        (match snd (size k s) with
         | Found _ ->
           delete_result (T.delete s.connection s.creds (resource s k))
         | Missing -> Present
         | Unreachable c ->
           (match T.result c with
            | Retry x -> Retry x
            | _ -> Failed c)))

    (** val send_side : coq_K -> string -> coq_Sink -> copy_result **)

    let send_side k file s =
      T.result
        (T.put s.connection s.creds (resource s k) (part_resource s k) file)

    (** val put_side :
        coq_K -> string -> coq_Sink -> coq_Sink * copy_result **)

    let put_side k file s =
      (s,
        (if negb T.skip_present
         then send_side k file s
         else (match snd (remove k s) with
               | Copied -> send_side k file s
               | Present -> send_side k file s
               | x -> x)))

    (** val get_side :
        coq_K -> n -> string -> coq_Sink -> coq_Sink * bool lookup **)

    let get_side k len file s =
      (s,
        (match snd (size k s) with
         | Found n0 ->
           if negb (N.eqb n0 len)
           then Found false
           else if negb (clear_partial (Filesystem.Path.from_string file))
                then Unreachable remove_failed
                else object_lookup T.result T.absent
                       (T.get s.connection s.creds (resource s k) file) true
         | Missing -> Missing
         | Unreachable c -> Unreachable c))
   end

  (** val split_on : char -> string -> string list **)

  let rec split_on sep s =
    (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

      (fun _ -> "" :: [])
      (fun c s' ->
      let r = split_on sep s' in
      if (=) c sep
      then "" :: r
      else (match r with
            | [] ->
              ((* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

                (c, "")) :: []
            | h :: t0 ->
              ((* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

                (c, h)) :: t0))
      s

  (** val all_chars : (char -> bool) -> string -> bool **)

  let rec all_chars f s =
    (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

      (fun _ -> true)
      (fun c s' -> (&&) (f c) (all_chars f s'))
      s

  (** val ch_dash : char **)

  let ch_dash =
    ascii_of_nat (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
      (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
      (S O)))))))))))))))))))))))))))))))))))))))))))))

  (** val ch_dot : char **)

  let ch_dot =
    ascii_of_nat (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
      (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
      (S (S O))))))))))))))))))))))))))))))))))))))))))))))

  (** val is_region : string -> bool **)

  let is_region label =
    match split_on ch_dash label with
    | [] -> false
    | cc :: rest ->
      let is_lower = fun c ->
        (&&)
          (Nat.leb (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
            (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
            (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
            (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
            (S (S (S (S (S (S (S (S (S (S (S (S
            O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
            (nat_of_ascii c))
          (Nat.leb (nat_of_ascii c) (S (S (S (S (S (S (S (S (S (S (S (S (S (S
            (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
            (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
            (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
            (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
            (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
            O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
      in
      let is_digit0 = fun c ->
        (&&)
          (Nat.leb (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
            (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
            (S (S (S (S (S (S (S
            O))))))))))))))))))))))))))))))))))))))))))))))))
            (nat_of_ascii c))
          (Nat.leb (nat_of_ascii c) (S (S (S (S (S (S (S (S (S (S (S (S (S (S
            (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
            (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
            O))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
      in
      (&&)
        ((&&)
          ((&&)
            ((&&) (Nat.leb (S (S O)) (length rest))
              (Nat.eqb (length0 cc) (S (S O))))
            (all_chars is_lower cc))
          (let digits = last rest "" in
           (&&) (negb ((=) digits "")) (all_chars is_digit0 digits)))
        (forallb (fun w -> negb ((=) w "")) rest)

  (** val extract_s3_region : string -> string **)

  let extract_s3_region host =
    match find is_region (split_on ch_dot host) with
    | Some r -> r
    | None -> "us-east-1"

  type s3sink = { s3protocol : string; s3host : string; s3port : string;
                  s3bucket : string; s3prefix : string }

  (** val s3protocol : s3sink -> string **)

  let s3protocol s =
    s.s3protocol

  (** val s3host : s3sink -> string **)

  let s3host s =
    s.s3host

  (** val s3port : s3sink -> string **)

  let s3port s =
    s.s3port

  (** val s3bucket : s3sink -> string **)

  let s3bucket s =
    s.s3bucket

  (** val s3prefix : s3sink -> string **)

  let s3prefix s =
    s.s3prefix

  type s3credentials = { s3user : string; s3password : string }

  (** val s3user : s3credentials -> string **)

  let s3user s =
    s.s3user

  (** val s3password : s3credentials -> string **)

  let s3password s =
    s.s3password

  (** val s3_put_object : s3sink -> s3credentials -> string -> string -> z **)

  let s3_put_object = fun c cr res lp ->
   Elykseer_base.S3access.put_object ~protocol:c.s3protocol ~host:c.s3host ~region:(extract_s3_region c.s3host) ~port:c.s3port
     ~user:cr.s3user ~password:cr.s3password ~resource:res ~file:lp |> Conversion.i2z

  (** val s3_get_object : s3sink -> s3credentials -> string -> string -> z **)

  let s3_get_object = fun c cr res lp ->
   Elykseer_base.S3access.get_object ~protocol:c.s3protocol ~host:c.s3host ~region:(extract_s3_region c.s3host) ~port:c.s3port
     ~user:cr.s3user ~password:cr.s3password ~resource:res ~file:lp |> Conversion.i2z

  (** val s3_list_objects :
      s3sink -> s3credentials -> string -> string list **)

  let s3_list_objects = fun c cr prefix ->
   Elykseer_base.S3access.list_objects ~protocol:c.s3protocol ~host:c.s3host ~region:(extract_s3_region c.s3host) ~port:c.s3port
     ~user:cr.s3user ~password:cr.s3password ~prefix

  (** val s3_head_object : s3sink -> s3credentials -> string -> z * n **)

  let s3_head_object = fun c cr res ->
   let code, n = Elykseer_base.S3access.head_object ~protocol:c.s3protocol ~host:c.s3host ~region:(extract_s3_region c.s3host) ~port:c.s3port
     ~user:cr.s3user ~password:cr.s3password ~resource:res in
   (Conversion.i2z code, Conversion.i2n n)

  (** val s3_get_range :
      s3sink -> s3credentials -> string -> string -> n -> n ->
      z * (n * string) **)

  let s3_get_range = fun c cr res key offset len ->
   let code, n, h = Elykseer_base.S3access.get_range ~protocol:c.s3protocol ~host:c.s3host ~region:(extract_s3_region c.s3host) ~port:c.s3port
     ~user:cr.s3user ~password:cr.s3password ~resource:res
     ~key ~offset:(Conversion.n2i offset) ~length:(Conversion.n2i len) in
   (Conversion.i2z code, (Conversion.i2n n, h))

  (** val s3_delete_object : s3sink -> s3credentials -> string -> z **)

  let s3_delete_object = fun c cr res ->
   Elykseer_base.S3access.delete_object ~protocol:c.s3protocol ~host:c.s3host ~region:(extract_s3_region c.s3host) ~port:c.s3port
     ~user:cr.s3user ~password:cr.s3password ~resource:res |> Conversion.i2z

  (** val make_sink :
      Configuration.configuration -> string SMap.t -> retrypolicy -> 'a1
      option -> 'a2 option -> ('a1, 'a2) sink option **)

  let make_sink c s policy0 conn cred =
    match SMap.find "name" s with
    | Some n0 ->
      (match conn with
       | Some x ->
         (match cred with
          | Some y ->
            Some { name = n0; creds = y; connection = x; localchunks =
              c.Configuration.path_chunks; retry = policy0 }
          | None -> None)
       | None -> None)
    | None -> None

  (** val field :
      string SMap.t -> string -> (string -> 'a1 option) -> 'a1 option **)

  let field s k f =
    match SMap.find k s with
    | Some v -> f v
    | None -> None

  module S3Transport =
   struct
    type coq_CONN = s3sink

    type coq_CREDS = s3credentials

    (** val init :
        Configuration.configuration -> string SMap.t -> (coq_CONN, coq_CREDS)
        sink option **)

    let init c s =
      make_sink c s s3_default_retry
        (field s "protocol" (fun prot ->
          field s "host" (fun h ->
            field s "port" (fun port ->
              field s "bucket" (fun b ->
                field s "prefix" (fun prefix -> Some { s3protocol = prot;
                  s3host = h; s3port = port; s3bucket = b; s3prefix =
                  prefix }))))))
        (field s "access" (fun u ->
          field s "secret" (fun p -> Some { s3user = u; s3password = p })))

    (** val resource : coq_CONN -> string -> string **)

    let resource c k =
      (^) "/" ((^) c.s3prefix ((^) "/" k))

    (** val put : coq_CONN -> coq_CREDS -> string -> string -> string -> z **)

    let put c d r _ file =
      s3_put_object c d r file

    (** val get : s3sink -> s3credentials -> string -> string -> z **)

    let get =
      s3_get_object

    (** val head : s3sink -> s3credentials -> string -> z * n **)

    let head =
      s3_head_object

    (** val range :
        s3sink -> s3credentials -> string -> string -> n -> n ->
        z * (n * string) **)

    let range =
      s3_get_range

    (** val delete : s3sink -> s3credentials -> string -> z **)

    let delete =
      s3_delete_object

    (** val list : coq_CONN -> coq_CREDS -> string list **)

    let list c d =
      s3_list_objects c d c.s3prefix

    (** val result : z -> copy_result **)

    let result =
      s3_result

    (** val absent : z -> bool **)

    let absent =
      http_absent

    (** val skip_present : bool **)

    let skip_present =
      false
   end

  module S3Sink = ObjectSink(S3Transport)

  type davsink = { davprotocol : string; davhost : string; davport : 
                   string; davbase : string }

  (** val davprotocol : davsink -> string **)

  let davprotocol d =
    d.davprotocol

  (** val davhost : davsink -> string **)

  let davhost d =
    d.davhost

  (** val davport : davsink -> string **)

  let davport d =
    d.davport

  (** val davbase : davsink -> string **)

  let davbase d =
    d.davbase

  type davcredentials = { davuser : string; davpassword : string }

  (** val davuser : davcredentials -> string **)

  let davuser d =
    d.davuser

  (** val davpassword : davcredentials -> string **)

  let davpassword d =
    d.davpassword

  (** val dav_put :
      davsink -> davcredentials -> string -> string -> string -> z **)

  let dav_put = fun c cr res part lp ->
   Elykseer_base.Davaccess.put { Elykseer_base.Davaccess.protocol = c.davprotocol; host = c.davhost; port = c.davport; user = cr.davuser; password = cr.davpassword } ~resource:res ~part ~file:lp |> Conversion.i2z

  (** val dav_get : davsink -> davcredentials -> string -> string -> z **)

  let dav_get = fun c cr res lp ->
   Elykseer_base.Davaccess.get { Elykseer_base.Davaccess.protocol = c.davprotocol; host = c.davhost; port = c.davport; user = cr.davuser; password = cr.davpassword } ~resource:res ~file:lp |> Conversion.i2z

  (** val dav_head : davsink -> davcredentials -> string -> z * n **)

  let dav_head = fun c cr res ->
   let code, n = Elykseer_base.Davaccess.head { Elykseer_base.Davaccess.protocol = c.davprotocol; host = c.davhost; port = c.davport; user = cr.davuser; password = cr.davpassword } ~resource:res in
   (Conversion.i2z code, Conversion.i2n n)

  (** val dav_range :
      davsink -> davcredentials -> string -> string -> n -> n ->
      z * (n * string) **)

  let dav_range = fun c cr res key offset len ->
   let code, n, h = Elykseer_base.Davaccess.range { Elykseer_base.Davaccess.protocol = c.davprotocol; host = c.davhost; port = c.davport; user = cr.davuser; password = cr.davpassword } ~resource:res
     ~key ~offset:(Conversion.n2i offset) ~length:(Conversion.n2i len) in
   (Conversion.i2z code, (Conversion.i2n n, h))

  (** val dav_delete : davsink -> davcredentials -> string -> z **)

  let dav_delete = fun c cr res ->
   Elykseer_base.Davaccess.delete { Elykseer_base.Davaccess.protocol = c.davprotocol; host = c.davhost; port = c.davport; user = cr.davuser; password = cr.davpassword } ~resource:res |> Conversion.i2z

  (** val dav_list : davsink -> davcredentials -> string list **)

  let dav_list = fun c cr ->
   Elykseer_base.Davaccess.list { Elykseer_base.Davaccess.protocol = c.davprotocol; host = c.davhost; port = c.davport; user = cr.davuser; password = cr.davpassword } ~base:c.davbase

  module DavTransport =
   struct
    type coq_CONN = davsink

    type coq_CREDS = davcredentials

    (** val init :
        Configuration.configuration -> string SMap.t -> (coq_CONN, coq_CREDS)
        sink option **)

    let init c s =
      make_sink c s s3_default_retry
        (field s "protocol" (fun prot ->
          field s "host" (fun h ->
            field s "port" (fun port ->
              field s "basepath" (fun b -> Some { davprotocol = prot;
                davhost = h; davport = port; davbase = b })))))
        (field s "user" (fun u ->
          field s "password" (fun p -> Some { davuser = u; davpassword = p })))

    (** val resource : coq_CONN -> string -> string **)

    let resource c k =
      (^) c.davbase ((^) "/" k)

    (** val put :
        davsink -> davcredentials -> string -> string -> string -> z **)

    let put =
      dav_put

    (** val get : davsink -> davcredentials -> string -> string -> z **)

    let get =
      dav_get

    (** val head : davsink -> davcredentials -> string -> z * n **)

    let head =
      dav_head

    (** val range :
        davsink -> davcredentials -> string -> string -> n -> n ->
        z * (n * string) **)

    let range =
      dav_range

    (** val delete : davsink -> davcredentials -> string -> z **)

    let delete =
      dav_delete

    (** val list : davsink -> davcredentials -> string list **)

    let list =
      dav_list

    (** val result : z -> copy_result **)

    let result =
      s3_result

    (** val absent : z -> bool **)

    let absent =
      http_absent

    (** val skip_present : bool **)

    let skip_present =
      false
   end

  module DavSink = ObjectSink(DavTransport)

  type sftpsink = { sftphost : string; sftpport : string; sftpbase : 
                    string; sftpknownhosts : string }

  (** val sftphost : sftpsink -> string **)

  let sftphost s =
    s.sftphost

  (** val sftpport : sftpsink -> string **)

  let sftpport s =
    s.sftpport

  (** val sftpbase : sftpsink -> string **)

  let sftpbase s =
    s.sftpbase

  (** val sftpknownhosts : sftpsink -> string **)

  let sftpknownhosts s =
    s.sftpknownhosts

  type sftpcredentials = { sftpuser : string; sftpkeyfile : string;
                           sftppassphrase : string; sftppassword : string }

  (** val sftpuser : sftpcredentials -> string **)

  let sftpuser s =
    s.sftpuser

  (** val sftpkeyfile : sftpcredentials -> string **)

  let sftpkeyfile s =
    s.sftpkeyfile

  (** val sftppassphrase : sftpcredentials -> string **)

  let sftppassphrase s =
    s.sftppassphrase

  (** val sftppassword : sftpcredentials -> string **)

  let sftppassword s =
    s.sftppassword

  (** val sftp_put :
      sftpsink -> sftpcredentials -> string -> string -> string -> z **)

  let sftp_put = fun c cr res part lp ->
   Elykseer_base.Sftpaccess.put { Elykseer_base.Sftpaccess.host = c.sftphost; port = c.sftpport; known_hosts = c.sftpknownhosts; user = cr.sftpuser; keyfile = cr.sftpkeyfile; passphrase = cr.sftppassphrase; password = cr.sftppassword } ~resource:res ~part ~file:lp |> Conversion.i2z

  (** val sftp_get : sftpsink -> sftpcredentials -> string -> string -> z **)

  let sftp_get = fun c cr res lp ->
   Elykseer_base.Sftpaccess.get { Elykseer_base.Sftpaccess.host = c.sftphost; port = c.sftpport; known_hosts = c.sftpknownhosts; user = cr.sftpuser; keyfile = cr.sftpkeyfile; passphrase = cr.sftppassphrase; password = cr.sftppassword } ~resource:res ~file:lp |> Conversion.i2z

  (** val sftp_head : sftpsink -> sftpcredentials -> string -> z * n **)

  let sftp_head = fun c cr res ->
   let code, n = Elykseer_base.Sftpaccess.head { Elykseer_base.Sftpaccess.host = c.sftphost; port = c.sftpport; known_hosts = c.sftpknownhosts; user = cr.sftpuser; keyfile = cr.sftpkeyfile; passphrase = cr.sftppassphrase; password = cr.sftppassword } ~resource:res in
   (Conversion.i2z code, Conversion.i2n n)

  (** val sftp_range :
      sftpsink -> sftpcredentials -> string -> string -> n -> n ->
      z * (n * string) **)

  let sftp_range = fun c cr res key offset len ->
   let code, n, h = Elykseer_base.Sftpaccess.range { Elykseer_base.Sftpaccess.host = c.sftphost; port = c.sftpport; known_hosts = c.sftpknownhosts; user = cr.sftpuser; keyfile = cr.sftpkeyfile; passphrase = cr.sftppassphrase; password = cr.sftppassword } ~resource:res
     ~key ~offset:(Conversion.n2i offset) ~length:(Conversion.n2i len) in
   (Conversion.i2z code, (Conversion.i2n n, h))

  (** val sftp_delete : sftpsink -> sftpcredentials -> string -> z **)

  let sftp_delete = fun c cr res ->
   Elykseer_base.Sftpaccess.delete { Elykseer_base.Sftpaccess.host = c.sftphost; port = c.sftpport; known_hosts = c.sftpknownhosts; user = cr.sftpuser; keyfile = cr.sftpkeyfile; passphrase = cr.sftppassphrase; password = cr.sftppassword } ~resource:res |> Conversion.i2z

  (** val sftp_list : sftpsink -> sftpcredentials -> string list **)

  let sftp_list = fun c cr ->
   Elykseer_base.Sftpaccess.list { Elykseer_base.Sftpaccess.host = c.sftphost; port = c.sftpport; known_hosts = c.sftpknownhosts; user = cr.sftpuser; keyfile = cr.sftpkeyfile; passphrase = cr.sftppassphrase; password = cr.sftppassword } ~base:c.sftpbase

  module SftpTransport =
   struct
    type coq_CONN = sftpsink

    type coq_CREDS = sftpcredentials

    (** val init :
        Configuration.configuration -> string SMap.t -> (coq_CONN, coq_CREDS)
        sink option **)

    let init c s =
      make_sink c s s3_default_retry
        (field s "host" (fun h ->
          field s "port" (fun port ->
            field s "basepath" (fun b ->
              field s "known-hosts" (fun kh -> Some { sftphost = h;
                sftpport = port; sftpbase = b; sftpknownhosts = kh })))))
        (field s "user" (fun u ->
          field s "identity-file" (fun i ->
            field s "passphrase" (fun pp ->
              field s "password" (fun p -> Some { sftpuser = u; sftpkeyfile =
                i; sftppassphrase = pp; sftppassword = p })))))

    (** val resource : coq_CONN -> string -> string **)

    let resource c k =
      (^) c.sftpbase ((^) "/" k)

    (** val put :
        sftpsink -> sftpcredentials -> string -> string -> string -> z **)

    let put =
      sftp_put

    (** val get : sftpsink -> sftpcredentials -> string -> string -> z **)

    let get =
      sftp_get

    (** val head : sftpsink -> sftpcredentials -> string -> z * n **)

    let head =
      sftp_head

    (** val range :
        sftpsink -> sftpcredentials -> string -> string -> n -> n ->
        z * (n * string) **)

    let range =
      sftp_range

    (** val delete : sftpsink -> sftpcredentials -> string -> z **)

    let delete =
      sftp_delete

    (** val list : sftpsink -> sftpcredentials -> string list **)

    let list =
      sftp_list

    (** val result : z -> copy_result **)

    let result =
      curl_result

    (** val absent : z -> bool **)

    let absent =
      curl_absent

    (** val skip_present : bool **)

    let skip_present =
      false
   end

  module SftpSink = ObjectSink(SftpTransport)

  type rclonesink = { rcremote : string; rcpath : string; rcconfig : string }

  (** val rcremote : rclonesink -> string **)

  let rcremote r =
    r.rcremote

  (** val rcpath : rclonesink -> string **)

  let rcpath r =
    r.rcpath

  (** val rcconfig : rclonesink -> string **)

  let rcconfig r =
    r.rcconfig

  (** val rclone_put :
      rclonesink -> unit -> string -> string -> string -> z **)

  let rclone_put = fun c _ res part lp ->
   Elykseer_base.Rcloneaccess.put { Elykseer_base.Rcloneaccess.config = c.rcconfig } ~resource:res ~part ~file:lp |> Conversion.i2z

  (** val rclone_get : rclonesink -> unit -> string -> string -> z **)

  let rclone_get = fun c _ res lp ->
   Elykseer_base.Rcloneaccess.get { Elykseer_base.Rcloneaccess.config = c.rcconfig } ~resource:res ~file:lp |> Conversion.i2z

  (** val rclone_head : rclonesink -> unit -> string -> z * n **)

  let rclone_head = fun c _ res ->
   let code, n = Elykseer_base.Rcloneaccess.head { Elykseer_base.Rcloneaccess.config = c.rcconfig } ~resource:res in
   (Conversion.i2z code, Conversion.i2n n)

  (** val rclone_range :
      rclonesink -> unit -> string -> string -> n -> n -> z * (n * string) **)

  let rclone_range = fun c _ res key offset len ->
   let code, n, h = Elykseer_base.Rcloneaccess.range { Elykseer_base.Rcloneaccess.config = c.rcconfig } ~resource:res
     ~key ~offset:(Conversion.n2i offset) ~length:(Conversion.n2i len) in
   (Conversion.i2z code, (Conversion.i2n n, h))

  (** val rclone_delete : rclonesink -> unit -> string -> z **)

  let rclone_delete = fun c _ res ->
   Elykseer_base.Rcloneaccess.delete { Elykseer_base.Rcloneaccess.config = c.rcconfig } ~resource:res |> Conversion.i2z

  (** val rclone_list : rclonesink -> unit -> string list **)

  let rclone_list = fun c _ ->
   Elykseer_base.Rcloneaccess.list { Elykseer_base.Rcloneaccess.config = c.rcconfig } ~base:(c.rcremote ^ ":" ^ c.rcpath)

  module RcloneTransport =
   struct
    type coq_CONN = rclonesink

    type coq_CREDS = unit

    (** val init :
        Configuration.configuration -> string SMap.t -> (coq_CONN, coq_CREDS)
        sink option **)

    let init c s =
      make_sink c s s3_default_retry
        (field s "remote" (fun r ->
          field s "path" (fun p ->
            field s "config" (fun f -> Some { rcremote = r; rcpath = p;
              rcconfig = f }))))
        (Some ())

    (** val resource : coq_CONN -> string -> string **)

    let resource c k =
      (^) c.rcremote
        ((^) ":" (if (=) c.rcpath "" then k else (^) c.rcpath ((^) "/" k)))

    (** val put : rclonesink -> unit -> string -> string -> string -> z **)

    let put =
      rclone_put

    (** val get : rclonesink -> unit -> string -> string -> z **)

    let get =
      rclone_get

    (** val head : rclonesink -> unit -> string -> z * n **)

    let head =
      rclone_head

    (** val range :
        rclonesink -> unit -> string -> string -> n -> n -> z * (n * string) **)

    let range =
      rclone_range

    (** val delete : rclonesink -> unit -> string -> z **)

    let delete =
      rclone_delete

    (** val list : rclonesink -> unit -> string list **)

    let list =
      rclone_list

    (** val result : z -> copy_result **)

    let result =
      rclone_result

    (** val absent : z -> bool **)

    let absent =
      rclone_absent

    (** val skip_present : bool **)

    let skip_present =
      false
   end

  module RcloneSink = ObjectSink(RcloneTransport)

  type imapsink = { imapprotocol : string; imaphost : string;
                    imapport : string; imapmailbox : string;
                    imapprefix : string }

  (** val imapprotocol : imapsink -> string **)

  let imapprotocol i =
    i.imapprotocol

  (** val imaphost : imapsink -> string **)

  let imaphost i =
    i.imaphost

  (** val imapport : imapsink -> string **)

  let imapport i =
    i.imapport

  (** val imapmailbox : imapsink -> string **)

  let imapmailbox i =
    i.imapmailbox

  (** val imapprefix : imapsink -> string **)

  let imapprefix i =
    i.imapprefix

  type imapcredentials = { imapuser : string; imappassword : string }

  (** val imapuser : imapcredentials -> string **)

  let imapuser i =
    i.imapuser

  (** val imappassword : imapcredentials -> string **)

  let imappassword i =
    i.imappassword

  (** val imap_put : imapsink -> imapcredentials -> string -> string -> z **)

  let imap_put = fun c cr res lp ->
   Elykseer_base.Imapaccess.put { Elykseer_base.Imapaccess.protocol = c.imapprotocol; host = c.imaphost; port = c.imapport; mailbox = c.imapmailbox; user = cr.imapuser; password = cr.imappassword } ~subject:res ~file:lp |> Conversion.i2z

  (** val imap_get : imapsink -> imapcredentials -> string -> string -> z **)

  let imap_get = fun c cr res lp ->
   Elykseer_base.Imapaccess.get { Elykseer_base.Imapaccess.protocol = c.imapprotocol; host = c.imaphost; port = c.imapport; mailbox = c.imapmailbox; user = cr.imapuser; password = cr.imappassword } ~subject:res ~file:lp |> Conversion.i2z

  (** val imap_head : imapsink -> imapcredentials -> string -> z * n **)

  let imap_head = fun c cr res ->
   let code, n = Elykseer_base.Imapaccess.head { Elykseer_base.Imapaccess.protocol = c.imapprotocol; host = c.imaphost; port = c.imapport; mailbox = c.imapmailbox; user = cr.imapuser; password = cr.imappassword } ~subject:res in
   (Conversion.i2z code, Conversion.i2n n)

  (** val imap_range :
      imapsink -> imapcredentials -> string -> string -> n -> n ->
      z * (n * string) **)

  let imap_range = fun c cr res key offset len ->
   let code, n, h = Elykseer_base.Imapaccess.range { Elykseer_base.Imapaccess.protocol = c.imapprotocol; host = c.imaphost; port = c.imapport; mailbox = c.imapmailbox; user = cr.imapuser; password = cr.imappassword } ~subject:res
     ~key ~offset:(Conversion.n2i offset) ~length:(Conversion.n2i len) in
   (Conversion.i2z code, (Conversion.i2n n, h))

  (** val imap_delete : imapsink -> imapcredentials -> string -> z **)

  let imap_delete = fun c cr res ->
   Elykseer_base.Imapaccess.delete { Elykseer_base.Imapaccess.protocol = c.imapprotocol; host = c.imaphost; port = c.imapport; mailbox = c.imapmailbox; user = cr.imapuser; password = cr.imappassword } ~subject:res |> Conversion.i2z

  (** val imap_list : imapsink -> imapcredentials -> string list **)

  let imap_list = fun c cr ->
   Elykseer_base.Imapaccess.list { Elykseer_base.Imapaccess.protocol = c.imapprotocol; host = c.imaphost; port = c.imapport; mailbox = c.imapmailbox; user = cr.imapuser; password = cr.imappassword } ~prefix:c.imapprefix

  module ImapTransport =
   struct
    type coq_CONN = imapsink

    type coq_CREDS = imapcredentials

    (** val init :
        Configuration.configuration -> string SMap.t -> (coq_CONN, coq_CREDS)
        sink option **)

    let init c s =
      make_sink c s { max_attempts = (S (S (S (S O)))); base_delay_ms = (Npos
        (XO (XO (XO (XI (XO (XI (XI (XI (XI XH)))))))))); max_delay_ms =
        (Npos (XO (XO (XO (XO (XI (XI (XO (XO (XI (XO (XI (XO (XI (XI
        XH))))))))))))))); deadline_ms = (Npos (XO (XO (XO (XO (XO (XI (XO
        (XI (XI (XI (XO (XI (XI (XI (XO (XI (XI (XO (XI
        XH)))))))))))))))))))) }
        (field s "protocol" (fun prot ->
          field s "host" (fun h ->
            field s "port" (fun port ->
              field s "mailbox" (fun m ->
                field s "prefix" (fun prefix -> Some { imapprotocol = prot;
                  imaphost = h; imapport = port; imapmailbox = m;
                  imapprefix = prefix }))))))
        (field s "user" (fun u ->
          field s "password" (fun p -> Some { imapuser = u; imappassword =
            p })))

    (** val resource : coq_CONN -> string -> string **)

    let resource c k =
      (^) "[" ((^) c.imapprefix ((^) "/" ((^) k "]")))

    (** val put : coq_CONN -> coq_CREDS -> string -> string -> string -> z **)

    let put c d r _ file =
      imap_put c d r file

    (** val get : imapsink -> imapcredentials -> string -> string -> z **)

    let get =
      imap_get

    (** val head : imapsink -> imapcredentials -> string -> z * n **)

    let head =
      imap_head

    (** val range :
        imapsink -> imapcredentials -> string -> string -> n -> n ->
        z * (n * string) **)

    let range =
      imap_range

    (** val delete : imapsink -> imapcredentials -> string -> z **)

    let delete =
      imap_delete

    (** val list : imapsink -> imapcredentials -> string list **)

    let list =
      imap_list

    (** val result : z -> copy_result **)

    let result =
      curl_result

    (** val absent : z -> bool **)

    let absent =
      curl_absent

    (** val skip_present : bool **)

    let skip_present =
      true
   end

  module ImapSink = ObjectSink(ImapTransport)

  type sink_type =
  | S3 of S3Sink.coq_Sink
  | FS of FSSink.coq_Sink
  | DAV of DavSink.coq_Sink
  | SFTP of SftpSink.coq_Sink
  | RCLONE of RcloneSink.coq_Sink
  | IMAP of ImapSink.coq_Sink

  (** val sink_type_rect :
      (S3Sink.coq_Sink -> 'a1) -> (FSSink.coq_Sink -> 'a1) ->
      (DavSink.coq_Sink -> 'a1) -> (SftpSink.coq_Sink -> 'a1) ->
      (RcloneSink.coq_Sink -> 'a1) -> (ImapSink.coq_Sink -> 'a1) -> sink_type
      -> 'a1 **)

  let sink_type_rect f f0 f1 f2 f3 f4 = function
  | S3 s0 -> f s0
  | FS s0 -> f0 s0
  | DAV s0 -> f1 s0
  | SFTP s0 -> f2 s0
  | RCLONE s0 -> f3 s0
  | IMAP s0 -> f4 s0

  (** val sink_type_rec :
      (S3Sink.coq_Sink -> 'a1) -> (FSSink.coq_Sink -> 'a1) ->
      (DavSink.coq_Sink -> 'a1) -> (SftpSink.coq_Sink -> 'a1) ->
      (RcloneSink.coq_Sink -> 'a1) -> (ImapSink.coq_Sink -> 'a1) -> sink_type
      -> 'a1 **)

  let sink_type_rec f f0 f1 f2 f3 f4 = function
  | S3 s0 -> f s0
  | FS s0 -> f0 s0
  | DAV s0 -> f1 s0
  | SFTP s0 -> f2 s0
  | RCLONE s0 -> f3 s0
  | IMAP s0 -> f4 s0

  (** val sink_name : sink_type -> string **)

  let sink_name = function
  | S3 x -> x.name
  | FS x -> x.name
  | DAV x -> x.name
  | SFTP x -> x.name
  | RCLONE x -> x.name
  | IMAP x -> x.name

  (** val chunk_key_of_cid : string -> string **)

  let chunk_key_of_cid cid =
    let n0 = length0 cid in
    (^) (substring (sub n0 (S (S O))) (S (S O)) cid)
      ((^) "/"
        ((^) (substring (sub n0 (S (S (S (S O))))) (S (S O)) cid)
          ((^) "/" ((^) cid ".lxr"))))

  (** val enumerate_chunk_keys :
      Configuration.configuration -> Assembly.aid_t -> Nchunks.t -> string
      list **)

  let enumerate_chunk_keys c aid0 nchunks0 =
    map (fun cid -> chunk_key_of_cid (Assembly.chunk_identifier c aid0 cid))
      (Utilities.make_list (Nchunks.to_positive nchunks0))

  (** val distribute_aux : 'a1 list -> nat list -> 'a1 list list **)

  let rec distribute_aux rep = function
  | [] -> []
  | w :: ws' ->
    (Utilities.take_list w rep) :: (distribute_aux
                                     (Utilities.drop_list w rep) ws')

  (** val distribute_by_weight : 'a1 list -> n list -> 'a1 list list **)

  let distribute_by_weight ks ws0 =
    let n0 = length ks in
    let ws = map (fun w -> Nat.min (N.to_nat w) n0) ws0 in
    distribute_aux (concat (repeat ks (length ws))) ws

  (** val valid_weights : nat -> n -> n list -> bool **)

  let valid_weights nsinks n0 ws =
    (&&) (Nat.eqb (length ws) nsinks) (N.leb n0 (fold_right N.add N0 ws))

  (** val plan :
      'a1 list -> n list -> 'a2 list -> ('a1 * 'a2 list) list option **)

  let plan sinks ws ks =
    if valid_weights (length sinks) (N.of_nat (length ks)) ws
    then Some (combine sinks (distribute_by_weight ks ws))
    else None

  (** val held_by : string -> (string * string list) -> bool **)

  let held_by n0 e =
    existsb ((=) n0) (snd e)

  (** val unheld :
      ('a1 -> string) -> 'a1 list -> (string * string list) list -> string
      list **)

  let unheld sname sinks hs =
    map fst
      (filter (fun e -> negb (existsb (fun s -> held_by (sname s) e) sinks))
        hs)

  (** val is_chunk_answer : n lookup -> bool **)

  let is_chunk_answer = function
  | Found n0 -> N.eqb n0 chunk_size
  | _ -> false

  (** val answered : n lookup -> bool **)

  let answered = function
  | Unreachable _ -> false
  | _ -> true

  (** val ask :
      ('a1 -> string -> n lookup) -> 'a1 list -> string list ->
      (string * ('a1 * n lookup) list) list **)

  let ask size0 sinks ks =
    map (fun k -> (k, (map (fun s -> (s, (size0 s k))) sinks))) ks

  (** val holders :
      ('a1 -> string) -> (string * ('a1 * n lookup) list) list ->
      (string * string list) list **)

  let holders sname a =
    map (fun e -> ((fst e),
      (map (fun sa -> sname (fst sa))
        (filter (fun sa -> is_chunk_answer (snd sa)) (snd e)))))
      a

  (** val all_answered : (string * ('a1 * n lookup) list) list -> bool **)

  let all_answered a =
    forallb (fun e -> forallb (fun sa -> answered (snd sa)) (snd e)) a

  (** val delay : retrypolicy -> nat -> n **)

  let delay p a =
    N.min p.max_delay_ms
      (N.mul p.base_delay_ms (N.pow (Npos (XO XH)) (N.of_nat a)))

  (** val max_att : retrypolicy -> nat **)

  let max_att p =
    Nat.max (S O) p.max_attempts

  type ('snk, 'ky) entry = { e_sink : 'snk; e_key : 'ky; e_attempt : 
                             nat; e_first : n; e_due : n; e_last : z }

  (** val e_sink : ('a1, 'a2) entry -> 'a1 **)

  let e_sink e =
    e.e_sink

  (** val e_key : ('a1, 'a2) entry -> 'a2 **)

  let e_key e =
    e.e_key

  (** val e_attempt : ('a1, 'a2) entry -> nat **)

  let e_attempt e =
    e.e_attempt

  (** val e_first : ('a1, 'a2) entry -> n **)

  let e_first e =
    e.e_first

  (** val e_due : ('a1, 'a2) entry -> n **)

  let e_due e =
    e.e_due

  (** val e_last : ('a1, 'a2) entry -> z **)

  let e_last e =
    e.e_last

  type ('snk, 'ky) final = { f_sink : 'snk; f_key : 'ky; f_attempts : 
                             nat; f_result : copy_result }

  (** val f_sink : ('a1, 'a2) final -> 'a1 **)

  let f_sink f =
    f.f_sink

  (** val f_key : ('a1, 'a2) final -> 'a2 **)

  let f_key f =
    f.f_key

  (** val f_attempts : ('a1, 'a2) final -> nat **)

  let f_attempts f =
    f.f_attempts

  (** val f_result : ('a1, 'a2) final -> copy_result **)

  let f_result f =
    f.f_result

  type 'snk event = { v_sink : 'snk; v_attempt : nat; v_start : n; v_first : n }

  (** val v_sink : 'a1 event -> 'a1 **)

  let v_sink e =
    e.v_sink

  (** val v_attempt : 'a1 event -> nat **)

  let v_attempt e =
    e.v_attempt

  (** val v_start : 'a1 event -> n **)

  let v_start e =
    e.v_start

  (** val v_first : 'a1 event -> n **)

  let v_first e =
    e.v_first

  (** val initial_queue : ('a1 * 'a2 list) list -> ('a1, 'a2) entry list **)

  let initial_queue p =
    flat_map (fun sg ->
      map (fun k -> { e_sink = (fst sg); e_key = k; e_attempt = O; e_first =
        N0; e_due = N0; e_last = Z0 }) (snd sg))
      p

  (** val pick :
      ('a1, 'a2) entry list -> (('a1, 'a2) entry * ('a1, 'a2) entry list)
      option **)

  let rec pick = function
  | [] -> None
  | e :: r ->
    (match pick r with
     | Some p ->
       let (m, r') = p in
       if N.ltb m.e_due e.e_due then Some (m, (e :: r')) else Some (e, r)
     | None -> Some (e, []))

  (** val give_up : ('a1, 'a2) entry -> ('a1, 'a2) final **)

  let give_up e =
    { f_sink = e.e_sink; f_key = e.e_key; f_attempts = e.e_attempt;
      f_result = (Failed e.e_last) }

  type ('snk, 'ky) decision =
  | Requeue of ('snk, 'ky) entry
  | Final of ('snk, 'ky) final

  (** val decision_rect :
      (('a1, 'a2) entry -> 'a3) -> (('a1, 'a2) final -> 'a3) -> ('a1, 'a2)
      decision -> 'a3 **)

  let decision_rect f f0 = function
  | Requeue e -> f e
  | Final f1 -> f0 f1

  (** val decision_rec :
      (('a1, 'a2) entry -> 'a3) -> (('a1, 'a2) final -> 'a3) -> ('a1, 'a2)
      decision -> 'a3 **)

  let decision_rec f f0 = function
  | Requeue e -> f e
  | Final f1 -> f0 f1

  (** val decide :
      ('a1 -> retrypolicy) -> ('a1, 'a2) entry -> n -> n -> copy_result ->
      ('a1, 'a2) decision **)

  let decide policy0 e first t' r =
    let pol = policy0 e.e_sink in
    let a = S e.e_attempt in
    (match r with
     | Retry c ->
       let due = N.add t' (delay pol e.e_attempt) in
       if (&&) (Nat.ltb a (max_att pol))
            (N.leb due (N.add first pol.deadline_ms))
       then Requeue { e_sink = e.e_sink; e_key = e.e_key; e_attempt = a;
              e_first = first; e_due = due; e_last = c }
       else Final { f_sink = e.e_sink; f_key = e.e_key; f_attempts = a;
              f_result = (Failed c) }
     | _ ->
       Final { f_sink = e.e_sink; f_key = e.e_key; f_attempts = a; f_result =
         r })

  (** val schedule :
      ('a1 -> retrypolicy) -> ('a3 -> 'a1 -> 'a2 -> 'a3 * copy_result) ->
      ('a3 -> 'a3 * n) -> ('a3 -> n -> 'a3 * n) -> nat -> 'a3 -> ('a1, 'a2)
      entry list -> ('a1, 'a2) final list -> 'a1 event list -> ('a3 * ('a1,
      'a2) final list) * 'a1 event list **)

  let rec schedule policy0 copy0 now sleep_until0 fuel st q fs log0 =
    match fuel with
    | O -> ((st, (app (rev fs) (map give_up q))), (rev log0))
    | S fuel' ->
      (match pick q with
       | Some p ->
         let (e, q') = p in
         let (st1, t0) = sleep_until0 st e.e_due in
         let first = if Nat.eqb e.e_attempt O then t0 else e.e_first in
         if N.ltb (N.add first (policy0 e.e_sink).deadline_ms) t0
         then schedule policy0 copy0 now sleep_until0 fuel' st1 q'
                ((give_up e) :: fs) log0
         else let (st2, r) = copy0 st1 e.e_sink e.e_key in
              let ev = { v_sink = e.e_sink; v_attempt = (S e.e_attempt);
                v_start = t0; v_first = first }
              in
              let (st3, t') = now st2 in
              (match decide policy0 e first t' r with
               | Requeue e' ->
                 schedule policy0 copy0 now sleep_until0 fuel' st3
                   (app q' (e' :: [])) fs (ev :: log0)
               | Final f ->
                 schedule policy0 copy0 now sleep_until0 fuel' st3 q'
                   (f :: fs) (ev :: log0))
       | None -> ((st, (rev fs)), (rev log0)))

  (** val fuel_for : ('a1 -> retrypolicy) -> ('a1, 'a2) entry list -> nat **)

  let fuel_for policy0 q =
    S (list_sum (map (fun e -> max_att (policy0 e.e_sink)) q))

  (** val run_plan :
      ('a1 -> retrypolicy) -> ('a3 -> 'a1 -> 'a2 -> 'a3 * copy_result) ->
      ('a3 -> 'a3 * n) -> ('a3 -> n -> 'a3 * n) -> 'a3 -> ('a1 * 'a2 list)
      list -> ('a3 * ('a1, 'a2) final list) * 'a1 event list **)

  let run_plan policy0 copy0 now sleep_until0 st p =
    let q = initial_queue p in
    schedule policy0 copy0 now sleep_until0 (fuel_for policy0 q) st q [] []

  (** val distribution_ok : ('a1, 'a2) final list -> bool **)

  let distribution_ok fs =
    forallb (fun f -> is_ok f.f_result) fs

  (** val sk_e : ('a1, 'a2) entry -> 'a1 * 'a2 **)

  let sk_e e =
    (e.e_sink, e.e_key)

  (** val sk_f : ('a1, 'a2) final -> 'a1 * 'a2 **)

  let sk_f f =
    (f.f_sink, f.f_key)

  (** val remaining : ('a1 -> retrypolicy) -> ('a1, 'a2) entry -> nat **)

  let remaining policy0 e =
    sub (max_att (policy0 e.e_sink)) e.e_attempt

  (** val sink_policy : sink_type -> retrypolicy **)

  let sink_policy = function
  | S3 x -> x.retry
  | FS x -> x.retry
  | DAV x -> x.retry
  | SFTP x -> x.retry
  | RCLONE x -> x.retry
  | IMAP x -> x.retry

  (** val put_chunk : sink_type -> string -> copy_result **)

  let put_chunk s k =
    match s with
    | S3 x -> snd (S3Sink.put k x)
    | FS x -> snd (FSSink.put k x)
    | DAV x -> snd (DavSink.put k x)
    | SFTP x -> snd (SftpSink.put k x)
    | RCLONE x -> snd (RcloneSink.put k x)
    | IMAP x -> snd (ImapSink.put k x)

  (** val get_file : sink_type -> string -> string -> copy_result **)

  let get_file s k file =
    match s with
    | S3 x -> snd (S3Sink.get k file x)
    | FS x -> snd (FSSink.get k file x)
    | DAV x -> snd (DavSink.get k file x)
    | SFTP x -> snd (SftpSink.get k file x)
    | RCLONE x -> snd (RcloneSink.get k file x)
    | IMAP x -> snd (ImapSink.get k file x)

  type measurement = { m_sink : string; m_result : copy_result; m_us : 
                       n; m_lat_us : n }

  (** val m_sink : measurement -> string **)

  let m_sink m =
    m.m_sink

  (** val m_result : measurement -> copy_result **)

  let m_result m =
    m.m_result

  (** val m_us : measurement -> n **)

  let m_us m =
    m.m_us

  (** val m_lat_us : measurement -> n **)

  let m_lat_us m =
    m.m_lat_us

  (** val timed : (unit -> 'a1) -> 'a1 * (n * n) **)

  let timed = fun f -> Elykseer_base.Parallel.timed Conversion.i2n f

  (** val parallel_map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

  let parallel_map = fun f l -> Elykseer_base.Parallel.map f l

  (** val race :
      n -> ('a1 -> bool) -> (n -> 'a1) -> (unit -> 'a1) -> (unit -> 'a1) ->
      'a1 * 'a1 option **)

  let race = fun after ok cancelled f g ->
   Elykseer_base.Parallel.race (Conversion.n2i after) ok (fun us -> cancelled (Conversion.i2n us)) f g

  (** val is_hedged_out : copy_result -> bool **)

  let is_hedged_out = function
  | Failed c -> Z.eqb c hedged_out
  | _ -> false

  (** val settled : copy_result -> copy_result **)

  let settled r = match r with
  | Retry c -> Failed c
  | _ -> r

  type world = measurement list * (sink_type, string) final list

  (** val attempt :
      (sink_type -> string -> copy_result) -> sink_type -> string -> unit ->
      copy_result * (n * n) **)

  let attempt copy0 s k _ =
    timed (fun _ -> copy0 s k)

  (** val given_up : n -> copy_result * (n * n) **)

  let given_up us =
    ((Failed hedged_out), (us, N0))

  (** val note :
      sink_type -> (copy_result * (n * n)) -> measurement list -> measurement
      list **)

  let note s x ms =
    { m_sink = (sink_name s); m_result = (fst x); m_us = (fst (snd x));
      m_lat_us = (snd (snd x)) } :: ms

  (** val measured :
      (sink_type -> string -> copy_result) -> (sink_type -> string ->
      (n * sink_type) option) -> world -> sink_type -> string ->
      world * copy_result **)

  let measured copy0 hedge_for w s k =
    match hedge_for s k with
    | Some p ->
      let (after, b) = p in
      let (x, other) =
        race after (fun x -> is_ok (fst x)) given_up (attempt copy0 s k)
          (attempt copy0 b k)
      in
      (match other with
       | Some y ->
         if is_hedged_out (fst y)
         then (((note s x (fst w)), (snd w)), (fst x))
         else (((note b y (note s x (fst w))), ({ f_sink = b; f_key = k;
                f_attempts = (S O); f_result =
                (settled (fst y)) } :: (snd w))), (fst x))
       | None -> (((note s x (fst w)), (snd w)), (fst x)))
    | None ->
      let x = attempt copy0 s k () in (((note s x (fst w)), (snd w)), (fst x))

  (** val run_group :
      (sink_type -> string -> copy_result) -> (sink_type -> string ->
      (n * sink_type) option) -> (sink_type * string list) -> (sink_type,
      string) final list * measurement list **)

  let run_group copy0 hedge_for sg =
    let (p, _) =
      run_plan sink_policy (measured copy0 hedge_for) (fun w -> (w,
        (Utilities.now_ms ()))) (fun w due -> (w,
        (Utilities.sleep_until due))) ([], []) (sg :: [])
    in
    let (w, fs) = p in ((app fs (rev (snd w))), (rev (fst w)))

  (** val has_work : (sink_type * string list) -> bool **)

  let has_work sg =
    match snd sg with
    | [] -> false
    | _ :: _ -> true

  (** val run_all :
      (sink_type -> string -> copy_result) -> (sink_type -> string ->
      (n * sink_type) option) -> (sink_type * string list) list ->
      (sink_type, string) final list * measurement list **)

  let run_all copy0 hedge_for p =
    let rs = parallel_map (run_group copy0 hedge_for) (filter has_work p) in
    ((flat_map fst rs), (flat_map snd rs))

  (** val planned :
      (sink_type * string list) list -> (sink_type * string) list **)

  let planned p =
    flat_map (fun sg -> map (fun k -> ((fst sg), k)) (snd sg)) p

  (** val no_hedge : sink_type -> string -> (n * sink_type) option **)

  let no_hedge _ _ =
    None

  (** val sink_size : sink_type -> string -> n lookup **)

  let sink_size s k =
    match s with
    | S3 x -> snd (S3Sink.size k x)
    | FS x -> snd (FSSink.size k x)
    | DAV x -> snd (DavSink.size k x)
    | SFTP x -> snd (SftpSink.size k x)
    | RCLONE x -> snd (RcloneSink.size k x)
    | IMAP x -> snd (ImapSink.size k x)

  (** val sink_digest :
      sink_type -> string -> string -> n -> n -> string lookup **)

  let sink_digest s k key0 offset len =
    match s with
    | S3 x -> snd (S3Sink.hash_range k key0 offset len x)
    | FS x -> snd (FSSink.hash_range k key0 offset len x)
    | DAV x -> snd (DavSink.hash_range k key0 offset len x)
    | SFTP x -> snd (SftpSink.hash_range k key0 offset len x)
    | RCLONE x -> snd (RcloneSink.hash_range k key0 offset len x)
    | IMAP x -> snd (ImapSink.hash_range k key0 offset len x)

  (** val sink_hash_range : sink_type -> string -> n -> n -> string lookup **)

  let sink_hash_range s k offset len =
    sink_digest s k "" offset len

  (** val sink_put_side : sink_type -> string -> string -> copy_result **)

  let sink_put_side s k file =
    match s with
    | S3 x -> snd (S3Sink.put_side k file x)
    | FS x -> snd (FSSink.put_side k file x)
    | DAV x -> snd (DavSink.put_side k file x)
    | SFTP x -> snd (SftpSink.put_side k file x)
    | RCLONE x -> snd (RcloneSink.put_side k file x)
    | IMAP x -> snd (ImapSink.put_side k file x)

  (** val sink_get_side :
      sink_type -> string -> n -> string -> bool lookup **)

  let sink_get_side s k len file =
    match s with
    | S3 x -> snd (S3Sink.get_side k len file x)
    | FS x -> snd (FSSink.get_side k len file x)
    | DAV x -> snd (DavSink.get_side k len file x)
    | SFTP x -> snd (SftpSink.get_side k len file x)
    | RCLONE x -> snd (RcloneSink.get_side k len file x)
    | IMAP x -> snd (ImapSink.get_side k len file x)

  (** val sink_transient : sink_type -> z -> bool **)

  let sink_transient s code0 =
    match match s with
          | S3 _ -> S3Transport.result code0
          | FS _ -> Retry code0
          | DAV _ -> DavTransport.result code0
          | SFTP _ -> SftpTransport.result code0
          | RCLONE _ -> RcloneTransport.result code0
          | IMAP _ -> ImapTransport.result code0 with
    | Retry _ -> true
    | _ -> false

  (** val sink_remove : sink_type -> string -> copy_result **)

  let sink_remove s k =
    match s with
    | S3 x -> snd (S3Sink.remove k x)
    | FS x -> snd (FSSink.remove k x)
    | DAV x -> snd (DavSink.remove k x)
    | SFTP x -> snd (SftpSink.remove k x)
    | RCLONE x -> snd (RcloneSink.remove k x)
    | IMAP x -> snd (ImapSink.remove k x)

  (** val restore_ok : string list -> ('a1, string) final list -> bool **)

  let restore_ok ks fs =
    forallb (fun k ->
      existsb (fun f -> (&&) ((=) f.f_key k) (is_ok f.f_result)) fs) ks

  (** val segment_size : n **)

  let segment_size =
    Npos (XO (XO (XO (XO (XO (XO (XO (XO (XO (XO (XO (XO (XO (XO
      XH))))))))))))))

  (** val segments : n **)

  let segments =
    Npos (XO (XO (XO (XO XH))))

  type probe_mode =
  | ProbeExists
  | ProbeRange of n * string
  | ProbeFull of string

  (** val probe_mode_rect :
      'a1 -> (n -> string -> 'a1) -> (string -> 'a1) -> probe_mode -> 'a1 **)

  let probe_mode_rect f f0 f1 = function
  | ProbeExists -> f
  | ProbeRange (segment, sha3) -> f0 segment sha3
  | ProbeFull sha3 -> f1 sha3

  (** val probe_mode_rec :
      'a1 -> (n -> string -> 'a1) -> (string -> 'a1) -> probe_mode -> 'a1 **)

  let probe_mode_rec f f0 f1 = function
  | ProbeExists -> f
  | ProbeRange (segment, sha3) -> f0 segment sha3
  | ProbeFull sha3 -> f1 sha3

  type probe_result =
  | Healthy
  | Lost
  | WrongSize
  | Damaged
  | NoAnswer of z

  (** val probe_result_rect :
      'a1 -> 'a1 -> 'a1 -> 'a1 -> (z -> 'a1) -> probe_result -> 'a1 **)

  let probe_result_rect f f0 f1 f2 f3 = function
  | Healthy -> f
  | Lost -> f0
  | WrongSize -> f1
  | Damaged -> f2
  | NoAnswer code0 -> f3 code0

  (** val probe_result_rec :
      'a1 -> 'a1 -> 'a1 -> 'a1 -> (z -> 'a1) -> probe_result -> 'a1 **)

  let probe_result_rec f f0 f1 f2 f3 = function
  | Healthy -> f
  | Lost -> f0
  | WrongSize -> f1
  | Damaged -> f2
  | NoAnswer code0 -> f3 code0

  (** val probe_data : probe_mode -> ((n * n) * string) option **)

  let probe_data = function
  | ProbeExists -> None
  | ProbeRange (i, h) -> Some (((N.mul i segment_size), segment_size), h)
  | ProbeFull h -> Some ((N0, chunk_size), h)

  (** val probe :
      n lookup -> (n -> n -> string lookup) -> probe_mode -> probe_result **)

  let probe size0 hash m =
    match size0 with
    | Found n0 ->
      if negb (N.eqb n0 chunk_size)
      then WrongSize
      else (match probe_data m with
            | Some p ->
              let (p0, expected) = p in
              let (offset, len) = p0 in
              (match hash offset len with
               | Found h -> if (=) h expected then Healthy else Damaged
               | Missing -> Lost
               | Unreachable c -> NoAnswer c)
            | None -> Healthy)
    | Missing -> Lost
    | Unreachable c -> NoAnswer c

  (** val probe_bytes : probe_mode -> probe_result -> n **)

  let probe_bytes m = function
  | Healthy ->
    (match probe_data m with
     | Some p -> let (p0, _) = p in let (_, len) = p0 in len
     | None -> N0)
  | Damaged ->
    (match probe_data m with
     | Some p -> let (p0, _) = p in let (_, len) = p0 in len
     | None -> N0)
  | _ -> N0

  (** val remember : probe_result -> probe_result -> probe_result **)

  let remember old new0 =
    match old with
    | Damaged -> (match new0 with
                  | NoAnswer _ -> Damaged
                  | _ -> new0)
    | _ -> new0

  (** val is_healthy : probe_result -> bool **)

  let is_healthy = function
  | Healthy -> true
  | _ -> false

  (** val at_risk : (string * probe_result list) list -> string list **)

  let at_risk cs =
    map fst (filter (fun e -> negb (existsb is_healthy (snd e))) cs)

  (** val chunk_tag_key : string -> string -> string **)

  let chunk_tag_key aid0 k =
    hmac_sha3_256 aid0 ((^) "lxr chunk tag v1" k)

  (** val tag_name : string -> string **)

  let tag_name k =
    (^) k ".tag"

  (** val tag_ranges : (n * n) list **)

  let tag_ranges =
    (N0,
      chunk_size) :: (map (fun i -> ((N.mul (N.of_nat i) segment_size),
                       segment_size)) (seq O (N.to_nat segments)))

  (** val tags_size : n **)

  let tags_size =
    Npos (XO (XO (XO (XO (XO (XO (XI (XO (XO (XO XH))))))))))

  (** val tag_at : string -> nat -> string **)

  let tag_at tags i =
    substring
      (mul (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))) i)
      (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
      (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
      (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
      O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))) tags

  (** val make_tags : string -> string -> (n * n) list -> string option **)

  let rec make_tags key0 p = function
  | [] -> Some ""
  | p0 :: r ->
    let (offset, len) = p0 in
    (match digest_file_range key0 p offset len with
     | Found t0 ->
       (match make_tags key0 p r with
        | Some ts -> Some ((^) t0 ts)
        | None -> None)
     | _ -> None)

  (** val write_file : string -> string -> bool **)

  let write_file = Elykseer_base.Curlio.write_new

  (** val read_file : string -> string option **)

  let read_file = Elykseer_base.Curlio.read_file

  (** val discard : string -> copy_result -> copy_result **)

  let discard tmp r =
    if clear_partial (Filesystem.Path.from_string tmp)
    then r
    else Failed remove_failed

  (** val sink_local : sink_type -> string -> string **)

  let sink_local s k =
    match s with
    | S3 x -> local_path x k
    | FS x -> local_path x k
    | DAV x -> local_path x k
    | SFTP x -> local_path x k
    | RCLONE x -> local_path x k
    | IMAP x -> local_path x k

  (** val put_tags : sink_type -> string -> string -> copy_result **)

  let put_tags s k key0 =
    let local = sink_local s k in
    let tmp =
      (^) local ((^) "." ((^) (Utilities.sha3_256 (sink_name s)) ".tag.part"))
    in
    (match make_tags key0 local tag_ranges with
     | Some tags ->
       if negb (clear_partial (Filesystem.Path.from_string tmp))
       then Failed remove_failed
       else if negb (write_file tmp tags)
            then Failed copy_failed
            else discard tmp (sink_put_side s (tag_name k) tmp)
     | None -> Failed read_failed)

  (** val get_tags : sink_type -> string -> string -> string lookup **)

  let get_tags s k tmp =
    match sink_get_side s (tag_name k) tags_size tmp with
    | Found a ->
      if a
      then (match read_file tmp with
            | Some tags ->
              if clear_partial (Filesystem.Path.from_string tmp)
              then Found tags
              else Unreachable remove_failed
            | None -> Unreachable read_failed)
      else Found ""
    | Missing -> Missing
    | Unreachable c -> if sink_transient s c then Unreachable c else Missing

  (** val tag_mode : n option -> string -> probe_mode **)

  let tag_mode segment tags =
    match segment with
    | Some i -> ProbeRange (i, (tag_at tags (S (N.to_nat i))))
    | None -> ProbeFull (tag_at tags O)

  (** val probe_tagged :
      n lookup -> (unit -> string lookup) -> (n -> n -> string lookup) -> n
      option -> probe_result * bool **)

  let probe_tagged size0 tags hash segment =
    match probe size0 hash ProbeExists with
    | Healthy ->
      (match tags () with
       | Found t0 -> ((probe size0 hash (tag_mode segment t0)), true)
       | Missing -> (Healthy, false)
       | Unreachable c -> ((NoAnswer c), false))
    | x -> (x, false)

  (** val has_hash : string -> string -> bool **)

  let has_hash p sha3 =
    match hash_file_range p N0 chunk_size with
    | Found h -> (=) h sha3
    | _ -> false

  (** val taggable : string -> string -> string -> bool **)

  let taggable key0 sha3 local =
    (&&)
      ((&&) (negb ((=) key0 ""))
        (is_chunk_file (Filesystem.Path.from_string local)))
      ((||) ((=) sha3 "") (has_hash local sha3))

  (** val put_tagged :
      (string -> string) -> (string -> string) -> sink_type -> string ->
      copy_result **)

  let put_tagged tagkey expected s k =
    match put_chunk s k with
    | Copied ->
      let r = Copied in
      if negb (taggable (tagkey k) (expected k) (sink_local s k))
      then r
      else (match put_tags s k (tagkey k) with
            | Copied -> r
            | Present -> r
            | x -> x)
    | Present ->
      let r = Present in
      if negb (taggable (tagkey k) (expected k) (sink_local s k))
      then r
      else (match put_tags s k (tagkey k) with
            | Copied -> r
            | Present -> r
            | x -> x)
    | x -> x

  (** val run :
      (string -> string) -> (string -> string) -> (sink_type * string list)
      list -> (sink_type, string) final list * measurement list **)

  let run tagkey expected p =
    run_all (put_tagged tagkey expected) no_hedge p

  (** val chunk_challenge_key : string -> string -> string -> string **)

  let chunk_challenge_key aid0 k i =
    hmac_sha3_256 aid0 ((^) "lxr challenge v1" ((^) k i))

  (** val challenges_kept : n **)

  let challenges_kept =
    Npos (XO (XO (XO (XO XH))))

  (** val new_challenges : n -> n -> n -> n list **)

  let new_challenges last0 now unused =
    map (fun j -> N.add (N.max (N.add last0 (Npos XH)) now) (N.of_nat j))
      (seq O (N.to_nat (N.sub challenges_kept unused)))

  (** val make_challenges :
      string -> string -> string -> string -> string list ->
      (string * string) list **)

  let make_challenges aid0 k sha3 local numbers = match numbers with
  | [] -> []
  | _ :: _ ->
    if negb (has_hash local sha3)
    then []
    else flat_map (fun i ->
           match digest_file_range (chunk_challenge_key aid0 k i) local N0
                   chunk_size with
           | Found t0 -> (i, t0) :: []
           | _ -> []) numbers

  (** val respond : sink_type -> string -> string -> n lookup * string **)

  let respond s k key0 =
    match sink_size s k with
    | Found n0 ->
      if negb (N.eqb n0 chunk_size)
      then ((Found n0), "")
      else (match sink_digest s k key0 N0 chunk_size with
            | Found t0 -> ((Found n0), t0)
            | Missing -> (Missing, "")
            | Unreachable c -> ((Unreachable c), ""))
    | x -> (x, "")

  (** val challenge_verdict : n lookup -> string -> string -> probe_result **)

  let challenge_verdict size0 mac expected =
    probe size0 (fun _ _ -> Found mac) (ProbeFull expected)

  type candidate = { c_id : n; c_hashed : bool; c_damaged : bool;
                     c_sampled : n; c_full : n; c_lot : n }

  (** val c_id : candidate -> n **)

  let c_id c =
    c.c_id

  (** val c_hashed : candidate -> bool **)

  let c_hashed c =
    c.c_hashed

  (** val c_damaged : candidate -> bool **)

  let c_damaged c =
    c.c_damaged

  (** val c_sampled : candidate -> n **)

  let c_sampled c =
    c.c_sampled

  (** val c_full : candidate -> n **)

  let c_full c =
    c.c_full

  (** val c_lot : candidate -> n **)

  let c_lot c =
    c.c_lot

  type depth =
  | ByExists
  | ByRange
  | ByFull

  (** val depth_rect : 'a1 -> 'a1 -> 'a1 -> depth -> 'a1 **)

  let depth_rect f f0 f1 = function
  | ByExists -> f
  | ByRange -> f0
  | ByFull -> f1

  (** val depth_rec : 'a1 -> 'a1 -> 'a1 -> depth -> 'a1 **)

  let depth_rec f f0 f1 = function
  | ByExists -> f
  | ByRange -> f0
  | ByFull -> f1

  module KeyOrder =
   struct
    type t = n * candidate

    (** val leb : t -> t -> bool **)

    let leb x y =
      N.leb (fst x) (fst y)
   end

  module KeySort = Sort(KeyOrder)

  (** val by_key : (candidate -> n) -> candidate list -> candidate list **)

  let by_key key0 cs =
    map snd (KeySort.sort (map (fun c -> ((key0 c), c)) cs))

  (** val quota : n -> n -> nat **)

  let quota ppm n0 =
    N.to_nat
      (N.min n0
        (N.div
          (N.add (N.mul ppm n0) (Npos (XI (XI (XI (XI (XI (XI (XO (XO (XO (XI
            (XO (XO (XO (XO (XI (XO (XI (XI (XI XH)))))))))))))))))))))
          (Npos (XO (XO (XO (XO (XO (XO (XI (XO (XO (XI (XO (XO (XO (XO (XI
          (XO (XI (XI (XI XH))))))))))))))))))))))

  (** val first_by :
      (candidate -> n) -> nat -> candidate list -> candidate list * candidate
      list **)

  let first_by key0 k cs =
    let s = by_key key0 cs in ((firstn k s), (skipn k s))

  (** val pick_some :
      (candidate -> n) -> nat -> candidate list -> candidate list * candidate
      list **)

  let pick_some age k cs =
    let (old, r) = first_by age k cs in
    let (drawn, others) =
      first_by (fun c -> c.c_lot)
        (quota (Npos (XO (XO (XO (XO (XO (XI (XO (XI (XO (XI (XI (XO (XO (XO
          (XO (XI XH))))))))))))))))) (N.of_nat k))
        r
    in
    ((app old drawn), others)

  (** val select : n -> n -> candidate list -> (candidate * depth) list **)

  let select full_ppm range_ppm cs =
    let hashed = filter (fun c -> c.c_hashed) cs in
    let n0 = N.of_nat (length hashed) in
    let (f, r) =
      pick_some (fun c -> c.c_full) (quota full_ppm n0)
        (filter (fun c -> negb c.c_damaged) hashed)
    in
    let (g, s) = pick_some (fun c -> c.c_sampled) (quota range_ppm n0) r in
    app
      (map (fun c -> (c, ByFull))
        (app (filter (fun c -> c.c_damaged) hashed) f))
      (app (map (fun c -> (c, ByRange)) g)
        (map (fun c -> (c, ByExists))
          (app s (filter (fun c -> negb c.c_hashed) cs))))

  (** val segment_of : candidate -> n **)

  let segment_of c =
    N.modulo c.c_lot segments

  type local_state =
  | LocalReady
  | LocalAbsent
  | LocalDiffers of string
  | LocalUnreadable

  (** val local_state_rect :
      'a1 -> 'a1 -> (string -> 'a1) -> 'a1 -> local_state -> 'a1 **)

  let local_state_rect f f0 f1 f2 = function
  | LocalReady -> f
  | LocalAbsent -> f0
  | LocalDiffers h -> f1 h
  | LocalUnreadable -> f2

  (** val local_state_rec :
      'a1 -> 'a1 -> (string -> 'a1) -> 'a1 -> local_state -> 'a1 **)

  let local_state_rec f f0 f1 f2 = function
  | LocalReady -> f
  | LocalAbsent -> f0
  | LocalDiffers h -> f1 h
  | LocalUnreadable -> f2

  (** val local_chunk : string -> string -> local_state **)

  let local_chunk p sha3 =
    if negb (is_chunk_file (Filesystem.Path.from_string p))
    then LocalAbsent
    else if (=) sha3 ""
         then LocalReady
         else (match hash_file_range p N0 chunk_size with
               | Found h -> if (=) h sha3 then LocalReady else LocalDiffers h
               | _ -> LocalUnreadable)

  (** val part_file : string -> sink_type -> string -> string **)

  let part_file tag s target =
    (^) target
      ((^) "."
        ((^) tag ((^) "." ((^) (Utilities.sha3_256 (sink_name s)) ".part"))))

  (** val install : string -> string -> string -> copy_result **)

  let install tmp target sha3 =
    let src = Filesystem.Path.from_string tmp in
    let tgt = Filesystem.Path.from_string target in
    (match local_chunk target sha3 with
     | LocalReady -> discard tmp Present
     | LocalAbsent ->
       if Filesystem.rename src tgt
       then Copied
       else discard tmp (Failed copy_failed)
     | LocalDiffers h ->
       if negb
            (Filesystem.rename tgt
              (Filesystem.Path.from_string
                ((^) target ((^) "." ((^) h ".corrupt")))))
       then discard tmp (Failed copy_failed)
       else if Filesystem.rename src tgt
            then Copied
            else discard tmp (Failed copy_failed)
     | LocalUnreadable -> discard tmp (Failed read_failed))

  (** val check_tags :
      sink_type -> string -> string -> string -> copy_result **)

  let check_tags s k key0 tmp =
    if (=) key0 ""
    then Copied
    else (match get_tags s k ((^) tmp ".tag.part") with
          | Found tags ->
            (match digest_file_range key0 tmp N0 chunk_size with
             | Found t0 ->
               if (=) t0 (tag_at tags O) then Copied else Failed bad_hash
             | _ -> Failed read_failed)
          | Missing -> Copied
          | Unreachable c -> Retry c)

  (** val check_received :
      string -> string -> sink_type -> string -> string -> copy_result **)

  let check_received sha3 key0 s k tmp =
    if (=) sha3 ""
    then check_tags s k key0 tmp
    else if has_hash tmp sha3 then Copied else Failed bad_hash

  (** val get_verified :
      string -> (string -> string) -> (string -> string) -> sink_type ->
      string -> copy_result **)

  let get_verified tag expected tagkey s k =
    let target = sink_local s k in
    let tmp = part_file tag s target in
    (match get_file s k tmp with
     | Copied ->
       (match check_received (expected k) (tagkey k) s k tmp with
        | Copied -> install tmp target (expected k)
        | Present -> install tmp target (expected k)
        | x -> discard tmp x)
     | Present ->
       (match check_received (expected k) (tagkey k) s k tmp with
        | Copied -> install tmp target (expected k)
        | Present -> install tmp target (expected k)
        | x -> discard tmp x)
     | x -> discard tmp x)

  (** val needs_repair : probe_result -> bool **)

  let needs_repair = function
  | Healthy -> false
  | NoAnswer _ -> false
  | _ -> true

  (** val probe_full : sink_type -> string -> string -> probe_result **)

  let probe_full s k sha3 =
    probe (sink_size s k) (sink_hash_range s k) (ProbeFull sha3)

  (** val rewrite : sink_type -> string -> string -> string -> copy_result **)

  let rewrite s k sha3 key0 =
    match put_chunk s k with
    | Copied ->
      (match probe_full s k sha3 with
       | Healthy ->
         if (=) key0 ""
         then Copied
         else (match put_tags s k key0 with
               | Present -> Copied
               | x -> x)
       | NoAnswer c -> Retry c
       | _ -> Retry bad_hash)
    | Present ->
      (match probe_full s k sha3 with
       | Healthy ->
         if (=) key0 ""
         then Copied
         else (match put_tags s k key0 with
               | Present -> Copied
               | x -> x)
       | NoAnswer c -> Retry c
       | _ -> Retry bad_hash)
    | x -> x

  (** val repair_copy :
      (string -> string) -> (string -> string) -> sink_type -> string ->
      copy_result **)

  let repair_copy expected tagkey s k =
    let sha3 = expected k in
    if (=) sha3 ""
    then Failed bad_hash
    else if negb (has_hash (sink_local s k) sha3)
         then Failed bad_hash
         else (match probe_full s k sha3 with
               | Healthy -> Present
               | Lost -> rewrite s k sha3 (tagkey k)
               | NoAnswer c -> Retry c
               | _ ->
                 (match sink_remove s k with
                  | Copied -> rewrite s k sha3 (tagkey k)
                  | Present -> rewrite s k sha3 (tagkey k)
                  | x -> x))

  (** val repair :
      (string -> string) -> (string -> string) -> (sink_type * string list)
      list -> (sink_type, string) final list * measurement list **)

  let repair expected tagkey p =
    run_all (repair_copy expected tagkey) no_hedge p

  module DurationOrder =
   struct
    type t = n

    (** val leb : t -> t -> bool **)

    let leb =
      N.leb
   end

  module DurationSort = Sort(DurationOrder)

  type stats = { st_lat_us : n; st_bw : n; st_samples : n; st_ok : n;
                 st_failed : n; st_consec : n; st_recent : n list }

  (** val st_lat_us : stats -> n **)

  let st_lat_us s =
    s.st_lat_us

  (** val st_bw : stats -> n **)

  let st_bw s =
    s.st_bw

  (** val st_samples : stats -> n **)

  let st_samples s =
    s.st_samples

  (** val st_ok : stats -> n **)

  let st_ok s =
    s.st_ok

  (** val st_failed : stats -> n **)

  let st_failed s =
    s.st_failed

  (** val st_consec : stats -> n **)

  let st_consec s =
    s.st_consec

  (** val st_recent : stats -> n list **)

  let st_recent s =
    s.st_recent

  (** val no_stats : stats **)

  let no_stats =
    { st_lat_us = N0; st_bw = N0; st_samples = N0; st_ok = N0; st_failed =
      N0; st_consec = N0; st_recent = [] }

  (** val ewma : n -> n -> n **)

  let ewma old new0 =
    N.div (N.add (N.mul (Npos (XO (XO XH))) old) new0) (Npos (XI (XO XH)))

  (** val bandwidth : n -> n -> n **)

  let bandwidth us lat =
    N.div
      (N.mul chunk_size (Npos (XO (XO (XO (XO (XO (XO (XI (XO (XO (XI (XO (XO
        (XO (XO (XI (XO (XI (XI (XI XH)))))))))))))))))))))
      (N.max (Npos XH) (N.sub us lat))

  (** val recent_max : nat **)

  let recent_max =
    S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
      O)))))))))))))))))))

  (** val recent : n -> n list -> n list **)

  let recent us l =
    firstn recent_max (us :: l)

  (** val failure : stats -> stats **)

  let failure s =
    { st_lat_us = s.st_lat_us; st_bw = s.st_bw; st_samples = s.st_samples;
      st_ok = s.st_ok; st_failed = (N.add s.st_failed (Npos XH)); st_consec =
      (N.add s.st_consec (Npos XH)); st_recent = s.st_recent }

  (** val observe_abandoned : stats -> n -> stats **)

  let observe_abandoned s us =
    let bw = bandwidth us N0 in
    let first = N.eqb s.st_samples N0 in
    { st_lat_us = s.st_lat_us; st_bw =
    (if first
     then bw
     else if N.ltb bw s.st_bw then ewma s.st_bw bw else s.st_bw);
    st_samples = (N.add s.st_samples (Npos XH)); st_ok = s.st_ok; st_failed =
    s.st_failed; st_consec = s.st_consec; st_recent =
    (recent us s.st_recent) }

  (** val observe : stats -> measurement -> stats **)

  let observe s m =
    match m.m_result with
    | Copied ->
      let lat = N.min m.m_lat_us m.m_us in
      let bw = bandwidth m.m_us lat in
      let first = N.eqb s.st_samples N0 in
      { st_lat_us = (if first then lat else ewma s.st_lat_us lat); st_bw =
      (if first then bw else ewma s.st_bw bw); st_samples =
      (N.add s.st_samples (Npos XH)); st_ok = (N.add s.st_ok (Npos XH));
      st_failed = s.st_failed; st_consec = N0; st_recent =
      (recent m.m_us s.st_recent) }
    | Present -> s
    | Retry _ -> failure s
    | Failed c ->
      if Z.eqb c hedged_out then observe_abandoned s m.m_us else failure s

  (** val half_life_s : n **)

  let half_life_s =
    Npos (XO (XO (XO (XO (XO (XO (XO (XI (XO (XI (XO (XI (XI (XI (XO (XO (XI
      (XO (XO XH)))))))))))))))))))

  (** val aged : n -> stats -> stats **)

  let aged age_s s =
    { st_lat_us = s.st_lat_us; st_bw = s.st_bw; st_samples =
      (N.shiftr s.st_samples (N.div age_s half_life_s)); st_ok = s.st_ok;
      st_failed = s.st_failed; st_consec = s.st_consec; st_recent =
      s.st_recent }

  (** val p95_min : nat **)

  let p95_min =
    S (S (S (S (S O))))

  (** val p95 : stats -> n option **)

  let p95 s =
    let l = DurationSort.sort s.st_recent in
    let n0 = length l in
    if Nat.ltb n0 p95_min
    then None
    else nth_error l
           (sub
             (Nat.div
               (add
                 (mul n0 (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                   (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                   (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                   (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                   (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                   (S (S
                   O))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
                 (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                 (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                 (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                 (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                 (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                 O))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
               (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
               (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
               (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
               (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
               (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
               O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
             (S O))

  (** val prior_weight : n **)

  let prior_weight =
    Npos (XI XH)

  (** val blend : n -> n -> n -> n **)

  let blend prior measured0 samples =
    N.div (N.add (N.mul prior_weight prior) (N.mul samples measured0))
      (N.add prior_weight samples)

  type gate =
  | Closed
  | HalfOpen
  | Open

  (** val gate_rect : 'a1 -> 'a1 -> 'a1 -> gate -> 'a1 **)

  let gate_rect f f0 f1 = function
  | Closed -> f
  | HalfOpen -> f0
  | Open -> f1

  (** val gate_rec : 'a1 -> 'a1 -> 'a1 -> gate -> 'a1 **)

  let gate_rec f f0 f1 = function
  | Closed -> f
  | HalfOpen -> f0
  | Open -> f1

  (** val max_consecutive : n **)

  let max_consecutive =
    Npos (XI XH)

  (** val backoff_s : n **)

  let backoff_s =
    Npos (XO (XO (XI (XI (XO (XI (XO (XO XH))))))))

  (** val breaker : n -> stats -> gate **)

  let breaker age_s s =
    if N.ltb s.st_consec max_consecutive
    then Closed
    else if N.ltb age_s backoff_s then Open else HalfOpen

  type source = { src_name : string; src_prior_lat_us : n; src_prior_bw : 
                  n; src_egress : n; src_get : n; src_stats : stats;
                  src_age_s : n }

  (** val src_name : source -> string **)

  let src_name s =
    s.src_name

  (** val src_prior_lat_us : source -> n **)

  let src_prior_lat_us s =
    s.src_prior_lat_us

  (** val src_prior_bw : source -> n **)

  let src_prior_bw s =
    s.src_prior_bw

  (** val src_egress : source -> n **)

  let src_egress s =
    s.src_egress

  (** val src_get : source -> n **)

  let src_get s =
    s.src_get

  (** val src_stats : source -> stats **)

  let src_stats s =
    s.src_stats

  (** val src_age_s : source -> n **)

  let src_age_s s =
    s.src_age_s

  (** val update_source : measurement list -> source -> source **)

  let update_source ms s =
    match filter (fun m -> (=) m.m_sink s.src_name) ms with
    | [] -> s
    | m :: l ->
      { src_name = s.src_name; src_prior_lat_us = s.src_prior_lat_us;
        src_prior_bw = s.src_prior_bw; src_egress = s.src_egress; src_get =
        s.src_get; src_stats = (fold_left observe (m :: l) s.src_stats);
        src_age_s = N0 }

  (** val transfer_us : source -> n **)

  let transfer_us s =
    let st = s.src_stats in
    N.add (blend s.src_prior_lat_us st.st_lat_us st.st_samples)
      (N.div
        (N.mul chunk_size (Npos (XO (XO (XO (XO (XO (XO (XI (XO (XO (XI (XO
          (XO (XO (XO (XI (XO (XI (XI (XI XH)))))))))))))))))))))
        (N.max (Npos XH) (blend s.src_prior_bw st.st_bw st.st_samples)))

  (** val money_us : n -> source -> n **)

  let money_us time_value s =
    N.div
      (N.mul time_value
        (N.add (N.mul chunk_size s.src_egress)
          (N.mul s.src_get (Npos (XO (XO (XO (XO (XO (XO (XI (XO (XO (XI (XO
            (XO (XO (XO (XI (XO (XI (XI (XI XH)))))))))))))))))))))))
      (Npos (XO (XO (XO (XO (XO (XO (XO (XO (XO (XI (XO (XI (XO (XO (XI (XI
      (XO (XI (XO (XI (XI (XO (XO (XI (XI (XI (XO (XI (XI
      XH))))))))))))))))))))))))))))))

  (** val score : n -> source -> n -> n **)

  let score time_value s load0 =
    N.mul
      (N.add (N.mul (N.add load0 (Npos XH)) (transfer_us s))
        (money_us time_value s))
      (N.add (Npos XH) s.src_stats.st_consec)

  module CountOrder =
   struct
    type t = nat * (string * string list)

    (** val leb : t -> t -> bool **)

    let leb x y =
      Nat.leb (fst x) (fst y)
   end

  module CountSort = Sort(CountOrder)

  type hedge = { h_key : string; h_sink : string; h_after_us : n;
                 h_backup : string }

  (** val h_key : hedge -> string **)

  let h_key h =
    h.h_key

  (** val h_sink : hedge -> string **)

  let h_sink h =
    h.h_sink

  (** val h_after_us : hedge -> n **)

  let h_after_us h =
    h.h_after_us

  (** val h_backup : hedge -> string **)

  let h_backup h =
    h.h_backup

  (** val candidates_of :
      source list -> (string * string list) -> source list **)

  let candidates_of srcs c =
    filter (fun s -> held_by s.src_name c) srcs

  (** val load :
      ((string * string list) * string option) list -> string -> n **)

  let load a n0 =
    N.of_nat
      (length
        (filter (fun e ->
          match snd e with
          | Some m -> (=) m n0
          | None -> false) a))

  (** val allowed :
      ((string * string list) * string option) list -> source -> bool **)

  let allowed a s =
    match breaker s.src_age_s s.src_stats with
    | Closed -> true
    | HalfOpen -> N.eqb (load a s.src_name) N0
    | Open -> false

  (** val usable :
      ((string * string list) * string option) list -> source list -> source
      list **)

  let usable a cs =
    match filter (allowed a) cs with
    | [] -> cs
    | s :: l -> s :: l

  (** val best :
      n -> ((string * string list) * string option) list -> source list ->
      source option **)

  let rec best time_value a = function
  | [] -> None
  | s :: r ->
    (match best time_value a r with
     | Some b ->
       if N.ltb (score time_value b (load a b.src_name))
            (score time_value s (load a s.src_name))
       then Some b
       else Some s
     | None -> Some s)

  (** val min_samples : n **)

  let min_samples =
    Npos (XI XH)

  (** val explore_ppm : n **)

  let explore_ppm =
    Npos (XO (XO (XO (XO (XI (XO (XI (XO (XI (XI (XO (XO (XO (XO (XI
      XH)))))))))))))))

  (** val select_source :
      n -> bool -> ((string * string list) * string option) list -> n ->
      source list -> source option **)

  let select_source time_value explore a r u =
    if negb explore
    then best time_value a u
    else (match find (fun s ->
                  N.ltb (N.add s.src_stats.st_samples (load a s.src_name))
                    min_samples)
                  u with
          | Some s -> Some s
          | None ->
            (match best time_value a u with
             | Some b ->
               let others =
                 filter (fun s -> negb ((=) s.src_name b.src_name)) u
               in
               if N.ltb
                    (N.modulo r (Npos (XO (XO (XO (XO (XO (XO (XI (XO (XO (XI
                      (XO (XO (XO (XO (XI (XO (XI (XI (XI
                      XH)))))))))))))))))))))
                    explore_ppm
               then (match nth_error others
                             (N.to_nat
                               (N.modulo
                                 (N.div r (Npos (XO (XO (XO (XO (XO (XO (XI
                                   (XO (XO (XI (XO (XO (XO (XO (XI (XO (XI
                                   (XI (XI XH)))))))))))))))))))))
                                 (N.of_nat (length others)))) with
                     | Some o -> Some o
                     | None -> Some b)
               else Some b
             | None -> None))

  (** val assign_one :
      n -> bool -> (string -> n) -> source list -> ((string * string
      list) * string option) list -> (string * string list) ->
      (string * string list) * string option **)

  let assign_one time_value explore lot srcs a c =
    (c,
      (option_map (fun s -> s.src_name)
        (select_source time_value explore a (lot (fst c))
          (usable a (candidates_of srcs c)))))

  (** val fewest_first :
      source list -> (string * string list) list -> (string * string list)
      list **)

  let fewest_first srcs cs =
    map snd
      (CountSort.sort
        (map (fun c -> ((length (candidates_of srcs c)), c)) cs))

  (** val assign :
      n -> bool -> (string -> n) -> source list -> (string * string list)
      list -> ((string * string list) * string option) list **)

  let assign time_value explore lot srcs cs =
    fold_left (fun a c ->
      app a ((assign_one time_value explore lot srcs a c) :: []))
      (fewest_first srcs cs) []

  (** val backup_of :
      n -> source list -> ((string * string list) * string option) list ->
      (string * string list) -> string -> string option **)

  let backup_of time_value srcs a c primary =
    option_map (fun s -> s.src_name)
      (best time_value a
        (filter (allowed a)
          (filter (fun s -> negb ((=) s.src_name primary))
            (candidates_of srcs c))))

  (** val hedge_after : source -> n option **)

  let hedge_after s =
    option_map (N.mul (Npos (XO XH))) (p95 s.src_stats)

  (** val hedges :
      n -> source list -> ((string * string list) * string option) list ->
      hedge list **)

  let hedges time_value srcs a =
    flat_map (fun e ->
      match snd e with
      | Some n0 ->
        (match find (fun s -> (=) s.src_name n0) srcs with
         | Some s ->
           (match hedge_after s with
            | Some t0 ->
              (match backup_of time_value srcs a (fst e) n0 with
               | Some b ->
                 { h_key = (fst (fst e)); h_sink = n0; h_after_us = t0;
                   h_backup = b } :: []
               | None -> [])
            | None -> [])
         | None -> [])
      | None -> []) a

  (** val grouped :
      ('a1 -> string) -> 'a1 list -> ((string * string list) * string option)
      list -> ('a1 * string list) list **)

  let grouped sname sinks a =
    map (fun s -> (s,
      (map (fun e -> fst (fst e))
        (filter (fun e ->
          match snd e with
          | Some n0 -> (=) n0 (sname s)
          | None -> false) a))))
      sinks

  (** val fetched : ('a1, string) final list -> string -> bool **)

  let fetched fs k =
    existsb (fun f -> (&&) ((=) f.f_key k) (is_ok f.f_result)) fs

  (** val left_over :
      ('a1, string) final list -> ((string * string list) * string option)
      list -> (string * string list) list **)

  let left_over fs a =
    flat_map (fun e ->
      match snd e with
      | Some n0 ->
        if fetched fs (fst (fst e))
        then []
        else ((fst (fst e)),
               (filter (fun h -> negb ((=) h n0)) (snd (fst e)))) :: []
      | None -> []) a

  (** val fetch :
      ('a1 -> string) -> (hedge list -> ('a1 * string list) list -> ('a1,
      string) final list * measurement list) -> 'a1 list -> n -> bool ->
      (string -> n) -> nat -> source list -> (string * string list) list ->
      ('a1, string) final list -> measurement list -> ('a1, string) final
      list * measurement list **)

  let rec fetch sname round sinks time_value explore lot fuel srcs todo fs ms =
    match fuel with
    | O -> (fs, ms)
    | S fuel' ->
      (match todo with
       | [] -> (fs, ms)
       | _ :: _ ->
         let a = assign time_value explore lot srcs todo in
         let (fs1, ms1) =
           round (hedges time_value srcs a) (grouped sname sinks a)
         in
         fetch sname round sinks time_value explore lot fuel'
           (map (update_source ms1) srcs) (left_over fs1 a) (app fs fs1)
           (app ms ms1))

  (** val weight : (string * string list) list -> nat **)

  let weight cs =
    list_sum (map (fun c -> S (length (snd c))) cs)

  (** val hedge_lookup :
      sink_type list -> hedge list -> sink_type -> string -> (n * sink_type)
      option **)

  let hedge_lookup sinks h s k =
    match find (fun x -> (&&) ((=) x.h_key k) ((=) x.h_sink (sink_name s))) h with
    | Some x ->
      option_map (fun b -> (x.h_after_us, b))
        (find (fun b -> (=) (sink_name b) x.h_backup) sinks)
    | None -> None

  (** val get_chunks :
      string -> n -> bool -> (string -> n) -> (string -> string) -> (string
      -> string) -> sink_type list -> source list -> (string * string list)
      list -> (sink_type, string) final list * measurement list **)

  let get_chunks tag time_value explore lot expected tagkey sinks srcs todo =
    fetch sink_name (fun h ->
      run_all (get_verified tag expected tagkey) (hedge_lookup sinks h))
      sinks time_value explore lot (S (weight todo)) srcs todo [] []
 end

module Processor =
 struct
  type processor = { config : Configuration.configuration;
                     cache : AssemblyCache.assemblycache }

  (** val config : processor -> Configuration.configuration **)

  let config p =
    p.config

  (** val cache : processor -> AssemblyCache.assemblycache **)

  let cache p =
    p.cache

  (** val cache_sz : positive **)

  let cache_sz =
    XI XH

  (** val prepare_processor :
      Configuration.configuration -> bool -> processor **)

  let prepare_processor c writeable =
    { config = c; cache =
      (AssemblyCache.prepare_assemblycache c cache_sz writeable) }

  (** val update_cache :
      processor -> AssemblyCache.assemblycache -> processor **)

  let update_cache this0 ac =
    { config = this0.config; cache = ac }

  (** val backup_block :
      processor -> AssemblyCache.writequeueentity -> processor option **)

  let backup_block this0 wqe =
    let filtered_var = AssemblyCache.enqueue_write_request this0.cache wqe in
    let (b, cache') = filtered_var in
    if b
    then Some (update_cache this0 cache')
    else let filtered_var0 = AssemblyCache.iterate_write_queue this0.cache in
         (match filtered_var0 with
          | Some cache'0 ->
            let filtered_var1 =
              AssemblyCache.enqueue_write_request cache'0 wqe
            in
            let (b0, cache'') = filtered_var1 in
            if b0 then Some (update_cache this0 cache'') else None
          | None -> None)

  (** val run_write_requests : processor -> processor option **)

  let run_write_requests this0 =
    let filtered_var = AssemblyCache.iterate_write_queue this0.cache in
    (match filtered_var with
     | Some cache' -> Some (update_cache this0 cache')
     | None -> None)

  (** val close : processor -> processor option **)

  let close this0 =
    let filtered_var = AssemblyCache.close this0.cache in
    (match filtered_var with
     | Some ac -> Some (update_cache this0 ac)
     | None -> None)

  (** val block_sz : n **)

  let block_sz =
    Npos (XO (XO (XO (XO (XO (XO (XO (XO (XO (XO (XO (XO (XO (XO (XO
      XH)))))))))))))))

  (** val read_block :
      Cstdio.fptr -> Assembly.blockinformation -> Cstdio.BufferPlain.buffer_t
      option **)

  let read_block fptr0 fb =
    match Cstdio.fread fptr0 fb.Assembly.blocksize with
    | Some p ->
      let (nread, b) = p in
      if N.eqb nread fb.Assembly.blocksize
      then Some (Cstdio.BufferPlain.from_buffer b)
      else None
    | None -> None

  (** val rec_file_backup_inner :
      Assembly.blockinformation list -> processor -> string -> Cstdio.fptr ->
      (bool * processor) option **)

  let rec rec_file_backup_inner tgtfbs this0 fhash0 fptr0 =
    match tgtfbs with
    | [] -> Some (true, this0)
    | fb :: tgtfbs' ->
      Tracer.optionalTrace this0.config.Configuration.trace
        (Cstdio.fseek fptr0 fb.Assembly.filepos) Tracer.Coq_warning (Some
        ((^) "failed to fseek in file: " fhash0)) (fun _ -> Some (false,
        this0)) Tracer.Coq_info None (fun fptr' ->
        Tracer.optionalTrace this0.config.Configuration.trace
          (read_block fptr0 fb) Tracer.Coq_warning (Some
          ((^) "failed to read block (file changed during backup?) of file: "
            fhash0))
          (fun _ -> Some (false, this0)) Tracer.Coq_info None (fun b' ->
          let found =
            if (=) fb.Assembly.bchecksum ""
            then false
            else let chksum = Cstdio.BufferPlain.calc_checksum b' in
                 (=) chksum fb.Assembly.bchecksum
          in
          let filtered_var =
            Tracer.conditionalTrace this0.config.Configuration.trace found
              Tracer.Coq_debug (Some
              ((^) "identical block found with id = "
                (Conversion.i2s (Conversion.p2i fb.Assembly.blockid))))
              (fun _ ->
              let ac' =
                AssemblyCache.add_fileblockinformation this0.cache fhash0 fb
              in
              Some (update_cache this0 ac')) Tracer.Coq_debug None (fun _ ->
              let wqe = { AssemblyCache.qfhash = fhash0;
                AssemblyCache.qfpos = fb.Assembly.filepos;
                AssemblyCache.qbuffer = b' }
              in
              backup_block this0 wqe)
          in
          (match filtered_var with
           | Some this' -> rec_file_backup_inner tgtfbs' this' fhash0 fptr'
           | None -> None)))

  (** val open_file_backup :
      processor -> Filesupport.fileinformation -> Assembly.blockinformation
      list -> processor option **)

  let open_file_backup this0 fi tgtfbs =
    Tracer.optionalTrace this0.config.Configuration.trace
      (Cstdio.fopen fi.Filesupport.fname Cstdio.read_mode) Tracer.Coq_warning
      (Some ((^) "failed to open file: " fi.Filesupport.fname)) (fun _ ->
      Some this0) Tracer.Coq_info None (fun fptr0 ->
      let filtered_var =
        rec_file_backup_inner tgtfbs this0 fi.Filesupport.fhash fptr0
      in
      (match filtered_var with
       | Some p ->
         let (complete, proc') = p in
         let closed =
           let filtered_var0 = Cstdio.fclose fptr0 in
           (match filtered_var0 with
            | Some _ -> true
            | None -> false)
         in
         Tracer.conditionalTrace this0.config.Configuration.trace
           ((&&) complete closed) Tracer.Coq_info (Some
           ((^) "block backup succeeded of file: " fi.Filesupport.fname))
           (fun _ -> Some
           (update_cache proc'
             (AssemblyCache.add_fileinformation proc'.cache fi)))
           Tracer.Coq_warning (Some
           ((^) "block backup failed of file: " fi.Filesupport.fname))
           (fun _ -> Some proc')
       | None -> None))

  (** val internal_restore_to :
      processor -> Cstdio.fptr -> AssemblyCache.readqueueresult list -> n **)

  let internal_restore_to this0 fptr0 lrres =
    fold_left (fun acc rres ->
      let filtered_var =
        Tracer.optionalTrace this0.config.Configuration.trace
          (Cstdio.fseek fptr0
            rres.AssemblyCache.readrequest.AssemblyCache.rqfpos)
          Tracer.Coq_warning (Some
          ((^) "failed to fseek to position: "
            (Conversion.i2s
              (Conversion.n2i
                rres.AssemblyCache.readrequest.AssemblyCache.rqfpos))))
          (fun _ -> None) Tracer.Coq_info None (fun fptr' ->
          let filtered_var =
            Cstdio.fwrite fptr'
              rres.AssemblyCache.readrequest.AssemblyCache.rqrlen
              (Cstdio.BufferPlain.to_buffer rres.AssemblyCache.rresult)
          in
          (match filtered_var with
           | Some n0 -> Some (N.add n0 acc)
           | None -> None))
      in
      (match filtered_var with
       | Some k -> k
       | None -> N0))
      lrres N0

  (** val restore_block_to :
      processor -> Cstdio.fptr -> AssemblyCache.assemblycache ->
      Assembly.blockinformation -> n * AssemblyCache.assemblycache **)

  let restore_block_to this0 fptr0 ac block =
    let rreq = { AssemblyCache.rqaid = block.Assembly.blockaid;
      AssemblyCache.rqapos = block.Assembly.blockapos; AssemblyCache.rqrlen =
      block.Assembly.blocksize; AssemblyCache.rqfpos =
      block.Assembly.filepos; AssemblyCache.rqchecksum =
      block.Assembly.bchecksum }
    in
    let filtered_var = AssemblyCache.enqueue_read_request ac rreq in
    let (b, ac') = filtered_var in
    if b
    then (N0, ac')
    else let (lrres, ac'') = AssemblyCache.iterate_read_queue ac' in
         let n0 = internal_restore_to this0 fptr0 lrres in
         let (_, ac''') = AssemblyCache.enqueue_read_request ac'' rreq in
         if N.ltb N0 n0 then (n0, ac''') else (N0, ac''')

  (** val restore_file_to :
      processor -> Cstdio.fptr -> Assembly.blockinformation list ->
      n * AssemblyCache.assemblycache **)

  let restore_file_to this0 fptr0 blocks =
    let filtered_var =
      fold_left (fun pat block ->
        let (acc, ac) = pat in
        let (n0, ac') = restore_block_to this0 fptr0 ac block in
        ((N.add acc n0), ac')) blocks (N0, this0.cache)
    in
    let (res, ac') = filtered_var in
    let (lrres, ac'') = AssemblyCache.iterate_read_queue ac' in
    let n0 = internal_restore_to this0 fptr0 lrres in ((N.add n0 res), ac'')

  (** val prepare_blocks' :
      nat -> positive -> n -> n -> Assembly.blockinformation list ->
      Assembly.blockinformation list **)

  let rec prepare_blocks' fuel bid fpos fsz agg =
    match fuel with
    | O -> rev agg
    | S fuel' ->
      let bsz = if N.ltb block_sz fsz then block_sz else fsz in
      let blocks' =
        if N.ltb N0 bsz
        then { Assembly.blockid = bid; Assembly.bchecksum = "";
               Assembly.blocksize = bsz; Assembly.filepos = fpos;
               Assembly.blockaid = ""; Assembly.blockapos = N0 } :: agg
        else agg
      in
      prepare_blocks' fuel' (Coq_Pos.add bid XH) (N.add fpos bsz)
        (N.sub fsz bsz) blocks'

  (** val zip_blocks :
      Assembly.blockinformation list -> Assembly.blockinformation list ->
      Assembly.blockinformation list -> Assembly.blockinformation list **)

  let rec zip_blocks newbs curbs agg =
    match newbs with
    | [] -> rev agg
    | h :: r ->
      let filtered_var =
        match curbs with
        | [] -> (h, [])
        | h' :: r' ->
          if (&&) (N.eqb h.Assembly.blocksize h'.Assembly.blocksize)
               (N.eqb h.Assembly.filepos h'.Assembly.filepos)
          then ({ Assembly.blockid = h.Assembly.blockid; Assembly.bchecksum =
                 h'.Assembly.bchecksum; Assembly.blocksize =
                 h'.Assembly.blocksize; Assembly.filepos =
                 h'.Assembly.filepos; Assembly.blockaid =
                 h'.Assembly.blockaid; Assembly.blockapos =
                 h'.Assembly.blockapos }, r')
          else (h, r')
      in
      let (newb, r') = filtered_var in zip_blocks r r' (newb :: agg)

  (** val prepare_blocks :
      Assembly.blockinformation list -> n -> Assembly.blockinformation list **)

  let prepare_blocks curbs fsz =
    let n_blocks =
      N.add (Npos XH)
        (N.div (N.sub (N.add fsz (N.div block_sz (Npos (XO XH)))) (Npos XH))
          block_sz)
    in
    let newbs = prepare_blocks' (N.to_nat n_blocks) XH N0 fsz [] in
    (match curbs with
     | [] -> newbs
     | _ :: _ -> zip_blocks newbs curbs [])

  (** val file_backup :
      processor -> (string -> string option) -> (string ->
      Assembly.blockinformation list) -> Filesystem.path -> processor option **)

  let file_backup this0 find_fchecksum find_fblocks fp =
    let fn = Filesystem.Path.to_string fp in
    let fi = Filesupport.get_file_information this0.config fn in
    let found =
      let filtered_var = find_fchecksum fi.Filesupport.fhash in
      (match filtered_var with
       | Some fchecksum' -> (=) fchecksum' fi.Filesupport.fchecksum
       | None -> false)
    in
    let filtered_var =
      Tracer.conditionalTrace this0.config.Configuration.trace found
        Tracer.Coq_info (Some
        ((^) "file content checksum identical to meta data: " fn)) (fun _ ->
        Some (Some this0)) Tracer.Coq_info None (fun _ ->
        let curbs = find_fblocks fi.Filesupport.fhash in
        let tgtbs = prepare_blocks curbs fi.Filesupport.fsize in
        let filtered_var = open_file_backup this0 fi tgtbs in
        (match filtered_var with
         | Some proc1 -> Some (run_write_requests proc1)
         | None -> Some None))
    in
    (match filtered_var with
     | Some res -> res
     | None -> Some this0)

  (** val file_restore :
      processor -> Filesystem.path -> Filesystem.path ->
      Assembly.blockinformation list -> n * processor **)

  let file_restore this0 basep fp blocks =
    let targetp = Filesystem.Path.append basep fp in
    let filtered_var =
      Tracer.conditionalTrace this0.config.Configuration.trace
        (Filesystem.Path.file_exists targetp) Tracer.Coq_warning (Some
        ((^) "file already exist: " (Filesystem.Path.to_string targetp)))
        (fun _ -> Some (N0, this0)) Tracer.Coq_info (Some
        ((^) "restoring file "
          ((^) (Filesystem.Path.to_string fp)
            ((^) " from "
              ((^)
                (Conversion.i2s
                  (Conversion.n2i (Conversion.nat2N (length blocks))))
                " blocks")))))
        (fun _ ->
        let dirp = Filesystem.Path.parent targetp in
        let mkdir =
          if Filesystem.Path.is_directory dirp
          then true
          else Filesystem.create_directories dirp
        in
        if mkdir
        then Tracer.optionalTrace this0.config.Configuration.trace
               (Cstdio.fopen (Filesystem.Path.to_string targetp)
                 Cstdio.write_new_mode)
               Tracer.Coq_warning (Some
               ((^) "failed to open file: "
                 (Filesystem.Path.to_string targetp)))
               (fun _ -> None) Tracer.Coq_info None (fun fptr0 ->
               let filtered_var = restore_file_to this0 fptr0 blocks in
               let (n0, ac') = filtered_var in
               let proc' = update_cache this0 ac' in
               let filtered_var0 = Cstdio.fclose fptr0 in
               (match filtered_var0 with
                | Some _ -> Some (n0, proc')
                | None -> Some (N0, proc')))
        else None)
    in
    (match filtered_var with
     | Some res -> res
     | None -> (N0, this0))

  (** val list_directory_entries :
      Filesystem.path -> Filesystem.path list * Filesystem.path list **)

  let list_directory_entries fp =
    Filesystem.list_directory fp ([], []) (fun de pat ->
      let (lfiles, ldirs) = pat in
      if Filesystem.Direntry.is_symlink de
      then (lfiles, ldirs)
      else if Filesystem.Direntry.is_directory de
           then let defp = Filesystem.Direntry.as_path de in
                (lfiles, (defp :: ldirs))
           else if Filesystem.Direntry.is_regular_file de
                then let defp = Filesystem.Direntry.as_path de in
                     ((defp :: lfiles), ldirs)
                else (lfiles, ldirs))
 end

module Version =
 struct
  (** val major : string **)

  let major =
    "0"

  (** val minor : string **)

  let minor =
    "12"

  (** val build : string **)

  let build =
    "0"

  (** val version : string **)

  let version =
    (^) major ((^) "." ((^) minor ((^) "." build)))
 end

module Paths =
 struct
  (** val contains : char -> string -> bool **)

  let rec contains c s =
    (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

      (fun _ -> false)
      (fun c' s' -> (||) ((=) c' c) (contains c s'))
      s

  (** val split : string -> string list **)

  let rec split s =
    (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

      (fun _ -> "" :: [])
      (fun c s' ->
      let r = split s' in
      if (=) c '/'
      then "" :: r
      else (match r with
            | [] ->
              ((* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

                (c, "")) :: []
            | h :: t0 ->
              ((* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

                (c, h)) :: t0))
      s

  (** val join : string list -> string **)

  let join l =
    String.concat "/" l

  (** val keep_component : string -> bool **)

  let keep_component p =
    (&&) (negb ((=) p "")) (negb ((=) p "."))

  (** val components : string -> string list **)

  let components s =
    filter keep_component (split s)

  type relpath =
  | RelOk of string
  | RelDotDot
  | RelEmpty

  (** val relpath_rect : (string -> 'a1) -> 'a1 -> 'a1 -> relpath -> 'a1 **)

  let relpath_rect f f0 f1 = function
  | RelOk p -> f p
  | RelDotDot -> f0
  | RelEmpty -> f1

  (** val relpath_rec : (string -> 'a1) -> 'a1 -> 'a1 -> relpath -> 'a1 **)

  let relpath_rec f f0 f1 = function
  | RelOk p -> f p
  | RelDotDot -> f0
  | RelEmpty -> f1

  (** val restore_relpath : string -> relpath **)

  let restore_relpath fname0 =
    let parts = components fname0 in
    if existsb ((=) "..") parts
    then RelDotDot
    else (match parts with
          | [] -> RelEmpty
          | _ :: _ -> RelOk (join parts))

  (** val ends_slash : string -> bool **)

  let rec ends_slash s =
    (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

      (fun _ -> false)
      (fun c s' ->
      (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

        (fun _ -> (=) c '/')
        (fun _ _ -> ends_slash s')
        s')
      s

  (** val with_slash : string -> string **)

  let with_slash base =
    if ends_slash base then base else (^) base "/"

  (** val is_below : string -> string -> bool **)

  let is_below base p =
    (||) ((=) p base)
      ((fun s1 s2 ->
     let l1 = String.length s1 and l2 = String.length s2 in
     l1 <= l2 && String.sub s2 0 l1 = s1)
        (with_slash base) p)

  (** val norm_dir : string -> string option **)

  let norm_dir path0 =
    match restore_relpath path0 with
    | RelOk p -> Some p
    | RelDotDot -> None
    | RelEmpty -> Some ""

  (** val split_dir : string -> string * string **)

  let split_dir p =
    let l = split p in ((join (removelast l)), (last l ""))
 end

module SinkRules =
 struct
  (** val code : char -> nat **)

  let code =
    nat_of_ascii

  (** val lower : char -> char **)

  let lower c =
    if (&&)
         (Nat.leb (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
           (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
           (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
           (S
           O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
           (code c))
         (Nat.leb (code c) (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
           (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
           (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
           (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
           (S (S (S (S (S (S (S
           O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
    then ascii_of_nat
           (add (code c) (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
             (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
             O)))))))))))))))))))))))))))))))))
    else c

  (** val lowercase : string -> string **)

  let rec lowercase s =
    (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

      (fun _ -> "")
      (fun c s' ->
      (* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

      ((lower c), (lowercase s')))
      s

  (** val printable : char -> bool **)

  let printable c =
    (&&)
      (Nat.leb (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S O))))))))))))))))))))))))))))))))
        (code c))
      (negb
        (Nat.eqb (code c) (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
          (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
          (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
          (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
          (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
          (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
          O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

  (** val str_forall : (char -> bool) -> string -> bool **)

  let rec str_forall f s =
    (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

      (fun _ -> true)
      (fun c s' -> (&&) (f c) (str_forall f s'))
      s

  (** val is_digit : char -> bool **)

  let is_digit c =
    (&&)
      (Nat.leb (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S O))))))))))))))))))))))))))))))))))))))))))))))))
        (code c))
      (Nat.leb (code c) (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        O))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

  (** val is_lower_letter : char -> bool **)

  let is_lower_letter c =
    (&&)
      (Nat.leb (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S
        O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
        (code c))
      (Nat.leb (code c) (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S
        O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

  (** val is_local_host : string -> bool **)

  let is_local_host host =
    let h = lowercase host in
    (||) ((||) ((||) ((=) h "localhost") ((=) h "::1")) ((=) h "[::1]"))
      ((fun s1 s2 ->
     let l1 = String.length s1 and l2 = String.length s2 in
     l1 <= l2 && String.sub s2 0 l1 = s1)
        "127." h)

  type protocol_check =
  | ProtoOk
  | ProtoClear
  | ProtoUnsupported

  (** val protocol_check_rect : 'a1 -> 'a1 -> 'a1 -> protocol_check -> 'a1 **)

  let protocol_check_rect f f0 f1 = function
  | ProtoOk -> f
  | ProtoClear -> f0
  | ProtoUnsupported -> f1

  (** val protocol_check_rec : 'a1 -> 'a1 -> 'a1 -> protocol_check -> 'a1 **)

  let protocol_check_rec f f0 f1 = function
  | ProtoOk -> f
  | ProtoClear -> f0
  | ProtoUnsupported -> f1

  (** val check_protocol :
      string -> string -> bool -> string -> string -> protocol_check **)

  let check_protocol secure plain insecure host protocol =
    let p = lowercase protocol in
    if (=) p secure
    then ProtoOk
    else if (=) p plain
         then if (||) insecure (is_local_host host)
              then ProtoOk
              else ProtoClear
         else ProtoUnsupported

  (** val host_char : char -> bool **)

  let host_char c =
    (||)
      ((||)
        ((||)
          ((||)
            ((||)
              ((||)
                ((||)
                  ((||) (is_lower_letter c)
                    ((&&)
                      (Nat.leb (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                        (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                        O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
                        (code c))
                      (Nat.leb (code c) (S (S (S (S (S (S (S (S (S (S (S (S
                        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
                        (S (S (S (S (S (S
                        O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
                  (is_digit c))
                ((=) c '.'))
              ((=) c '-'))
            ((=) c ':'))
          ((=) c '['))
        ((=) c ']'))
      ((=) c '_')

  (** val valid_host : string -> bool **)

  let valid_host h =
    (&&)
      ((&&) (negb ((=) h ""))
        (negb
          ((fun s1 s2 ->
     let l1 = String.length s1 and l2 = String.length s2 in
     l1 <= l2 && String.sub s2 0 l1 = s1)
            "-" h)))
      (str_forall host_char h)

  (** val valid_port : string -> bool **)

  let valid_port p =
    (&&) ((&&) (negb ((=) p "")) (Nat.leb (length0 p) (S (S (S (S (S O)))))))
      (str_forall is_digit p)

  (** val valid_path : string -> bool **)

  let valid_path p =
    str_forall (fun c ->
      (&&) ((&&) (printable c) (negb ((=) c '"'))) (negb ((=) c '\\'))) p

  (** val valid_remote : string -> bool **)

  let valid_remote r =
    (&&)
      ((&&) (negb ((=) r ""))
        (negb
          ((fun s1 s2 ->
     let l1 = String.length s1 and l2 = String.length s2 in
     l1 <= l2 && String.sub s2 0 l1 = s1)
            "-" r)))
      (str_forall printable r)

  (** val valid_prefix : string -> bool **)

  let valid_prefix p =
    (&&) (valid_path p)
      (str_forall (fun c ->
        (&&)
          ((&&)
            (Nat.ltb (code c) (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
              (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
              (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
              (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
              (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
              (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
              (S (S (S (S (S (S (S
              O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
            (negb ((=) c '[')))
          (negb ((=) c ']')))
        p)

  (** val resolve_secret :
      (string -> string option) -> string option -> string option -> string
      option **)

  let resolve_secret getenv env_name inline =
    match env_name with
    | Some var -> getenv var
    | None -> inline

  (** val has_inline_secret : string option -> string option -> bool **)

  let has_inline_secret env_name inline =
    match env_name with
    | Some _ -> false
    | None -> (match inline with
               | Some _ -> true
               | None -> false)

  (** val config_mode_ok : bool -> bool -> n -> bool **)

  let config_mode_ok insecure inline_secrets perm =
    negb
      ((&&) ((&&) inline_secrets (negb insecure))
        (negb (N.eqb (N.coq_land perm (Npos (XI (XI (XI (XI (XI XH))))))) N0)))

  (** val max_max_attempts : z **)

  let max_max_attempts =
    Zpos (XO (XO (XI (XO (XO (XI XH))))))

  (** val retry_int_ok : bool -> z -> bool **)

  let retry_int_ok is_attempts i =
    (&&) (Z.leb Z0 i) ((||) (negb is_attempts) (Z.leb i max_max_attempts))

  (** val with_retry :
      Distribution.retrypolicy -> z option -> z option -> z option -> z
      option -> Distribution.retrypolicy **)

  let with_retry p attempts base_delay max_delay deadline =
    let n0 = fun o d -> match o with
                        | Some i -> Z.to_N i
                        | None -> d in
    { Distribution.max_attempts =
    (match attempts with
     | Some i -> Z.to_nat i
     | None -> p.Distribution.max_attempts);
    Distribution.base_delay_ms =
    (n0 base_delay p.Distribution.base_delay_ms); Distribution.max_delay_ms =
    (n0 max_delay p.Distribution.max_delay_ms); Distribution.deadline_ms =
    (n0 deadline p.Distribution.deadline_ms) }

  (** val unique_names_from :
      ('a1 -> string) -> string list -> 'a1 option list -> 'a1 option list **)

  let rec unique_names_from name0 seen0 = function
  | [] -> []
  | o :: t0 ->
    (match o with
     | Some s ->
       if existsb ((=) (name0 s)) seen0
       then None :: (unique_names_from name0 seen0 t0)
       else (Some s) :: (unique_names_from name0 ((name0 s) :: seen0) t0)
     | None -> None :: (unique_names_from name0 seen0 t0))

  (** val unique_names :
      ('a1 -> string) -> 'a1 option list -> 'a1 option list **)

  let unique_names name0 l =
    unique_names_from name0 [] l

  (** val names_of : ('a1 -> string) -> 'a1 option list -> string list **)

  let names_of name0 l =
    flat_map (fun o -> match o with
                       | Some s -> (name0 s) :: []
                       | None -> []) l
 end

module KeyringRules =
 struct
  (** val in_range : nat -> nat -> char -> bool **)

  let in_range lo hi c =
    (&&) (Nat.leb lo (SinkRules.code c)) (Nat.leb (SinkRules.code c) hi)

  (** val is_hex : char -> bool **)

  let is_hex c =
    (||)
      ((||) (SinkRules.is_digit c)
        (in_range (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
          (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
          (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
          (S
          O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
          (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
          (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
          (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
          (S (S (S (S
          O))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
          c))
      (in_range (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S
        O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S
        O))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
        c)

  (** val upper : char -> char **)

  let upper c =
    if in_range (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
         (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
         (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
         (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
         (S (S (S (S (S (S (S (S
         O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
         (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
         (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
         (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
         (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
         (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
         (S (S (S (S (S (S (S
         O))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
         c
    then ascii_of_nat
           (sub (SinkRules.code c) (S (S (S (S (S (S (S (S (S (S (S (S (S (S
             (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
             O)))))))))))))))))))))))))))))))))
    else c

  (** val uppercase : string -> string **)

  let rec uppercase s =
    (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

      (fun _ -> "")
      (fun c s' ->
      (* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

      ((upper c), (uppercase s')))
      s

  (** val is_blank : char -> bool **)

  let is_blank c =
    match SinkRules.code c with
    | O -> false
    | S n0 ->
      (match n0 with
       | O -> false
       | S n1 ->
         (match n1 with
          | O -> false
          | S n2 ->
            (match n2 with
             | O -> false
             | S n3 ->
               (match n3 with
                | O -> false
                | S n4 ->
                  (match n4 with
                   | O -> false
                   | S n5 ->
                     (match n5 with
                      | O -> false
                      | S n6 ->
                        (match n6 with
                         | O -> false
                         | S n7 ->
                           (match n7 with
                            | O -> false
                            | S n8 ->
                              (match n8 with
                               | O -> true
                               | S n9 ->
                                 (match n9 with
                                  | O -> true
                                  | S n10 ->
                                    (match n10 with
                                     | O -> false
                                     | S n11 ->
                                       (match n11 with
                                        | O -> true
                                        | S n12 ->
                                          (match n12 with
                                           | O -> true
                                           | S n13 ->
                                             (match n13 with
                                              | O -> false
                                              | S n14 ->
                                                (match n14 with
                                                 | O -> false
                                                 | S n15 ->
                                                   (match n15 with
                                                    | O -> false
                                                    | S n16 ->
                                                      (match n16 with
                                                       | O -> false
                                                       | S n17 ->
                                                         (match n17 with
                                                          | O -> false
                                                          | S n18 ->
                                                            (match n18 with
                                                             | O -> false
                                                             | S n19 ->
                                                               (match n19 with
                                                                | O -> false
                                                                | S n20 ->
                                                                  (match n20 with
                                                                   | O ->
                                                                    false
                                                                   | S n21 ->
                                                                    (match n21 with
                                                                    | O ->
                                                                    false
                                                                    | S n22 ->
                                                                    (match n22 with
                                                                    | O ->
                                                                    false
                                                                    | S n23 ->
                                                                    (match n23 with
                                                                    | O ->
                                                                    false
                                                                    | S n24 ->
                                                                    (match n24 with
                                                                    | O ->
                                                                    false
                                                                    | S n25 ->
                                                                    (match n25 with
                                                                    | O ->
                                                                    false
                                                                    | S n26 ->
                                                                    (match n26 with
                                                                    | O ->
                                                                    false
                                                                    | S n27 ->
                                                                    (match n27 with
                                                                    | O ->
                                                                    false
                                                                    | S n28 ->
                                                                    (match n28 with
                                                                    | O ->
                                                                    false
                                                                    | S n29 ->
                                                                    (match n29 with
                                                                    | O ->
                                                                    false
                                                                    | S n30 ->
                                                                    (match n30 with
                                                                    | O ->
                                                                    false
                                                                    | S n31 ->
                                                                    (match n31 with
                                                                    | O ->
                                                                    true
                                                                    | S _ ->
                                                                    false))))))))))))))))))))))))))))))))

  (** val drop_blanks : string -> string **)

  let rec drop_blanks s =
    (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

      (fun _ -> "")
      (fun c s' -> if is_blank c then drop_blanks s' else s)
      s

  (** val trim_right : string -> string **)

  let rec trim_right s =
    (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

      (fun _ -> "")
      (fun c s' ->
      let r = trim_right s' in
      if (&&) ((=) r "") (is_blank c)
      then ""
      else (* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

             (c, r))
      s

  (** val trim : string -> string **)

  let trim s =
    trim_right (drop_blanks s)

  (** val remove_spaces : string -> string **)

  let rec remove_spaces s =
    (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

      (fun _ -> "")
      (fun c s' ->
      if (=) c ' '
      then remove_spaces s'
      else (* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

             (c, (remove_spaces s')))
      s

  (** val fingerprint_clean : string -> string **)

  let fingerprint_clean s =
    remove_spaces (trim s)

  (** val is_hex_string : string -> bool **)

  let is_hex_string s =
    SinkRules.str_forall is_hex s

  (** val fingerprint : string -> string option **)

  let fingerprint s =
    let c = fingerprint_clean s in
    if (&&) (is_hex_string c)
         ((||)
           (Nat.eqb (length0 c) (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
             (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
             (S (S (S (S O)))))))))))))))))))))))))))))))))))))))))
           (Nat.eqb (length0 c) (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
             (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
             (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
             (S (S (S (S (S (S (S
             O))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
    then Some (uppercase c)
    else None

  (** val is_upper_hex : char -> bool **)

  let is_upper_hex c =
    (||) (SinkRules.is_digit c)
      (in_range (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        O))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))) (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
        O))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
        c)

  (** val insert_uniq : string -> string list -> string list **)

  let rec insert_uniq x l = match l with
  | [] -> x :: []
  | y :: t0 ->
    (match compare1 x y with
     | Eq -> l
     | Lt -> x :: l
     | Gt -> y :: (insert_uniq x t0))

  (** val sort_uniq : string list -> string list **)

  let sort_uniq l =
    fold_right insert_uniq [] l

  type recipients_result =
  | RecOk of string list
  | RecBad of string
  | RecFew

  (** val recipients_result_rect :
      (string list -> 'a1) -> (string -> 'a1) -> 'a1 -> recipients_result ->
      'a1 **)

  let recipients_result_rect f f0 f1 = function
  | RecOk fingerprints -> f fingerprints
  | RecBad input -> f0 input
  | RecFew -> f1

  (** val recipients_result_rec :
      (string list -> 'a1) -> (string -> 'a1) -> 'a1 -> recipients_result ->
      'a1 **)

  let recipients_result_rec f f0 f1 = function
  | RecOk fingerprints -> f fingerprints
  | RecBad input -> f0 input
  | RecFew -> f1

  (** val first_bad : string list -> string option **)

  let rec first_bad = function
  | [] -> None
  | s :: t0 ->
    (match fingerprint s with
     | Some _ -> first_bad t0
     | None -> Some s)

  (** val fingerprints_of : string list -> string list **)

  let fingerprints_of l =
    flat_map (fun s ->
      match fingerprint s with
      | Some f -> f :: []
      | None -> []) l

  (** val recipient_list : string list -> recipients_result **)

  let recipient_list l =
    match first_bad l with
    | Some s -> RecBad s
    | None ->
      let fprs = sort_uniq (fingerprints_of l) in
      if Nat.ltb (length fprs) (S (S O)) then RecFew else RecOk fprs

  type payload = { p_version : string; p_my_id : string; p_kid : string;
                   p_data_key : string; p_name_key : string;
                   p_recipients : string list }

  (** val p_version : payload -> string **)

  let p_version p =
    p.p_version

  (** val p_my_id : payload -> string **)

  let p_my_id p =
    p.p_my_id

  (** val p_kid : payload -> string **)

  let p_kid p =
    p.p_kid

  (** val p_data_key : payload -> string **)

  let p_data_key p =
    p.p_data_key

  (** val p_name_key : payload -> string **)

  let p_name_key p =
    p.p_name_key

  (** val p_recipients : payload -> string list **)

  let p_recipients p =
    p.p_recipients

  type kr_result =
  | KrOk of string * string * string list
  | KrErr of string

  (** val kr_result_rect :
      (string -> string -> string list -> 'a1) -> (string -> 'a1) ->
      kr_result -> 'a1 **)

  let kr_result_rect f f0 = function
  | KrOk (data_key, name_key, recipients) -> f data_key name_key recipients
  | KrErr msg -> f0 msg

  (** val kr_result_rec :
      (string -> string -> string list -> 'a1) -> (string -> 'a1) ->
      kr_result -> 'a1 **)

  let kr_result_rec f f0 = function
  | KrOk (data_key, name_key, recipients) -> f data_key name_key recipients
  | KrErr msg -> f0 msg

  (** val keyring_version : string **)

  let keyring_version =
    "1"

  (** val hex_key : string -> string -> string option **)

  let hex_key what s =
    if (&&)
         (Nat.eqb (length0 s) (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
           (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
           (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
           (S (S (S (S
           O)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
         (is_hex_string s)
    then None
    else Some ((^) what " is damaged")

  (** val check_payload : string -> string -> payload -> kr_result **)

  let check_payload my_id0 kid p =
    if negb ((=) p.p_version keyring_version)
    then KrErr "unknown version of the keyring"
    else if negb ((=) p.p_my_id my_id0)
         then KrErr "the keyring belongs to another identity"
         else if negb ((=) p.p_kid kid)
              then KrErr "the keyring does not match its key id"
              else (match hex_key "the data key" p.p_data_key with
                    | Some e -> KrErr e
                    | None ->
                      (match hex_key "the name key" p.p_name_key with
                       | Some e -> KrErr e
                       | None ->
                         KrOk (p.p_data_key, p.p_name_key, p.p_recipients)))

  (** val load_keyring :
      (string -> string -> payload option) -> string -> string -> string ->
      string -> kr_result **)

  let load_keyring verify my_id0 kid signer message =
    match verify signer message with
    | Some p -> check_payload my_id0 kid p
    | None -> KrErr "cannot read the keyring"
 end

module RelchunksRules =
 struct
  type copy = { csink : string; cstored : string }

  (** val csink : copy -> string **)

  let csink c =
    c.csink

  (** val cstored : copy -> string **)

  let cstored c =
    c.cstored

  type challenge = { cnumber : z; cexpected : string }

  (** val cnumber : challenge -> z **)

  let cnumber c =
    c.cnumber

  (** val cexpected : challenge -> string **)

  let cexpected c =
    c.cexpected

  type chunk = { ccid : z; ckey : string; csha3 : string;
                 csegments : string list; ccopies : copy list; clast : 
                 z; cchallenges : challenge list }

  (** val ccid : chunk -> z **)

  let ccid c =
    c.ccid

  (** val ckey : chunk -> string **)

  let ckey c =
    c.ckey

  (** val csha3 : chunk -> string **)

  let csha3 c =
    c.csha3

  (** val csegments : chunk -> string list **)

  let csegments c =
    c.csegments

  (** val ccopies : chunk -> copy list **)

  let ccopies c =
    c.ccopies

  (** val clast : chunk -> z **)

  let clast c =
    c.clast

  (** val cchallenges : chunk -> challenge list **)

  let cchallenges c =
    c.cchallenges

  (** val has_sink : string -> copy list -> bool **)

  let has_sink s l =
    existsb (fun d -> (=) d.csink s) l

  (** val merge_chunk : chunk -> chunk -> chunk option **)

  let merge_chunk o f =
    let ho = o.csha3 in
    let hf = f.csha3 in
    if (&&) ((&&) (negb ((=) ho "")) (negb ((=) hf ""))) (negb ((=) ho hf))
    then None
    else let hs = if (=) ho "" then (hf, f.csegments) else (ho, o.csegments)
         in
         let added =
           filter (fun c -> negb (has_sink c.csink o.ccopies)) f.ccopies
         in
         Some { ccid = o.ccid; ckey = o.ckey; csha3 = (fst hs); csegments =
         (snd hs); ccopies = (app o.ccopies added); clast = o.clast;
         cchallenges = o.cchallenges }

  (** val find_key : string -> chunk list -> chunk option **)

  let find_key k l =
    find (fun o -> (=) o.ckey k) l

  (** val merge_step :
      chunk list -> (chunk list * string list) -> chunk -> chunk
      list * string list **)

  let merge_step old st f =
    match find_key f.ckey old with
    | Some o ->
      (match merge_chunk o f with
       | Some c -> ((c :: (fst st)), (snd st))
       | None -> ((o :: (fst st)), (o.ckey :: (snd st))))
    | None -> ((f :: (fst st)), (snd st))

  (** val insert_cid : chunk -> chunk list -> chunk list **)

  let rec insert_cid c l = match l with
  | [] -> c :: []
  | h :: t0 -> if Z.ltb c.ccid h.ccid then c :: l else h :: (insert_cid c t0)

  (** val sort_cid : chunk list -> chunk list **)

  let sort_cid l =
    fold_left (fun acc c -> insert_cid c acc) l []

  (** val merge : chunk list -> chunk list -> chunk list * string list **)

  let merge old fresh =
    let st = fold_left (merge_step old) fresh ([], []) in
    let kept =
      filter (fun o -> negb (existsb (fun f -> (=) f.ckey o.ckey) fresh)) old
    in
    ((sort_cid (app kept (fst st))), (rev (snd st)))

  (** val step_result : chunk list -> chunk -> chunk **)

  let step_result old f =
    match find_key f.ckey old with
    | Some o -> (match merge_chunk o f with
                 | Some c -> c
                 | None -> o)
    | None -> f

  (** val step_conflict : chunk list -> chunk -> string list **)

  let step_conflict old f =
    match find_key f.ckey old with
    | Some o ->
      (match merge_chunk o f with
       | Some _ -> []
       | None -> o.ckey :: [])
    | None -> []

  (** val take_challenge :
      string -> chunk list -> (challenge * chunk list) option **)

  let rec take_challenge key0 = function
  | [] -> None
  | c :: t0 ->
    if (=) c.ckey key0
    then (match c.cchallenges with
          | [] -> None
          | first :: rest ->
            Some (first, ({ ccid = c.ccid; ckey = c.ckey; csha3 = c.csha3;
              csegments = c.csegments; ccopies = c.ccopies; clast = c.clast;
              cchallenges = rest } :: t0)))
    else (match take_challenge key0 t0 with
          | Some p -> let (ch, t') = p in Some (ch, (c :: t'))
          | None -> None)

  (** val extend_challenges : chunk -> challenge list -> chunk **)

  let extend_challenges c made =
    { ccid = c.ccid; ckey = c.ckey; csha3 = c.csha3; csegments = c.csegments;
      ccopies = c.ccopies; clast =
      (fold_left (fun m x -> Z.max m x.cnumber) made c.clast); cchallenges =
      (app c.cchallenges made) }

  (** val sinks_of : string -> chunk list -> string list **)

  let sinks_of key0 l =
    flat_map (fun c ->
      if (=) c.ckey key0 then map (fun c0 -> c0.csink) c.ccopies else []) l
 end

module ReaderRules =
 struct
  (** val cover : z -> (z * z) list -> z option **)

  let rec cover at_ = function
  | [] -> Some at_
  | p0 :: t0 ->
    let (p, n0) = p0 in if Z.eqb p at_ then cover (Z.add at_ n0) t0 else None

  (** val positive_lengths : (z * z) list -> bool **)

  let positive_lengths l =
    forallb (fun b -> Z.ltb Z0 (snd b)) l

  (** val covers : z -> (z * z) list -> bool **)

  let covers size0 l =
    (&&) (positive_lengths l)
      (match cover Z0 l with
       | Some e -> Z.eqb e size0
       | None -> false)

  (** val total : (z * z) list -> z **)

  let rec total = function
  | [] -> Z0
  | p :: t0 -> let (_, n0) = p in Z.add n0 (total t0)

  (** val read_len : z -> z -> z -> z **)

  let read_len size0 off len =
    Z.max Z0 (Z.min len (Z.sub size0 off))

  (** val plan : (z * z) list -> z -> z -> z -> (z * z) list **)

  let rec plan bs off len filled =
    match bs with
    | [] -> []
    | p0 :: t0 ->
      let (p, n0) = p0 in
      if Z.eqb filled len
      then []
      else let skip = Z.sub (Z.add off filled) p in
           let k = Z.min (Z.sub len filled) (Z.sub n0 skip) in
           ((Z.add p skip), k) :: (plan t0 off len (Z.add filled k))

  (** val search : (nat -> z) -> z -> nat -> nat -> nat -> nat **)

  let rec search pos off fuel lo hi =
    match fuel with
    | O -> lo
    | S f ->
      if Nat.leb hi lo
      then lo
      else let mid = Nat.div (add (add lo hi) (S O)) (S (S O)) in
           if Z.leb (pos mid) off
           then search pos off f mid hi
           else search pos off f lo (sub mid (S O))
 end

module PolicyRules =
 struct
  (** val clean_aux : string list -> string list -> string list **)

  let rec clean_aux comps stack =
    match comps with
    | [] -> rev stack
    | c :: t0 ->
      if (||) ((=) c "") ((=) c ".")
      then clean_aux t0 stack
      else if (=) c ".."
           then clean_aux t0 (tl stack)
           else clean_aux t0 (c :: stack)

  (** val clean_stack : string -> string list **)

  let clean_stack p =
    clean_aux (Paths.split p) []

  (** val clean_sub : string -> string **)

  let clean_sub p =
    Paths.join (clean_stack p)

  (** val valid_glob : string -> bool **)

  let valid_glob g =
    SinkRules.str_forall (fun c ->
      (&&) ((&&) (negb ((=) c '?')) (negb ((=) c '[')))
        (negb
          ((=) c
            (ascii_of_nat (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
              (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
              (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
              (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S (S
              (S (S (S (S (S (S (S (S (S (S (S (S
              O))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
      g

  (** val glob_match : string -> string -> bool **)

  let rec glob_match p s =
    (* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

      (fun _ -> (=) s "")
      (fun c p' ->
      if (=) c '*'
      then let rec star s0 =
             (||) (glob_match p' s0)
               ((* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

                  (fun _ -> false)
                  (fun d s' -> (&&) (negb ((=) d '/')) (star s'))
                  s0)
           in star s
      else ((* If this appears, you're using String internals. Please don't *)
 (fun f0 f1 s ->
    let l = String.length s in
    if l = 0 then f0 () else f1 (String.get s 0) (String.sub s 1 (l-1)))

              (fun _ -> false)
              (fun d s' -> (&&) ((=) c d) (glob_match p' s'))
              s))
      p

  type policy = { pol_repository : string; pol_namespaces : string list;
                  pol_snapshots : string list; pol_subpaths : string list }

  (** val pol_repository : policy -> string **)

  let pol_repository p =
    p.pol_repository

  (** val pol_namespaces : policy -> string list **)

  let pol_namespaces p =
    p.pol_namespaces

  (** val pol_snapshots : policy -> string list **)

  let pol_snapshots p =
    p.pol_snapshots

  (** val pol_subpaths : policy -> string list **)

  let pol_subpaths p =
    p.pol_subpaths

  (** val ns_ok : string list -> string -> bool **)

  let ns_ok nss ns =
    existsb (fun n0 -> (||) ((=) n0 ns) ((=) n0 "*")) nss

  (** val snapshot_ok : string list -> string -> bool **)

  let snapshot_ok globs snapshot =
    match globs with
    | [] -> true
    | _ :: _ -> existsb (fun g -> glob_match g snapshot) globs

  (** val subpath_ok : string list -> string -> bool **)

  let subpath_ok prefixes sub0 =
    match prefixes with
    | [] -> true
    | _ :: _ ->
      existsb (fun p0 ->
        let p = clean_sub p0 in
        (||) ((||) ((=) p "") ((=) sub0 p))
          ((fun s1 s2 ->
     let l1 = String.length s1 and l2 = String.length s2 in
     l1 <= l2 && String.sub s2 0 l1 = s1)
            ((^) p "/") sub0))
        prefixes

  (** val policy_valid : policy -> bool **)

  let policy_valid p =
    forallb valid_glob p.pol_snapshots

  (** val allowed :
      policy list -> string -> string -> string -> string -> bool **)

  let allowed policies repository namespace snapshot subpath =
    let sub0 = clean_sub subpath in
    existsb (fun p ->
      (&&)
        ((&&)
          ((&&) ((&&) (policy_valid p) ((=) p.pol_repository repository))
            (ns_ok p.pol_namespaces namespace))
          (snapshot_ok p.pol_snapshots snapshot))
        (subpath_ok p.pol_subpaths sub0))
      policies
 end

module ListingRules =
 struct
  type ('e, 'k) seen =
  | Seen of 'e
  | Keep of 'k

  (** val seen_rect :
      ('a1 -> 'a3) -> ('a2 -> 'a3) -> ('a1, 'a2) seen -> 'a3 **)

  let seen_rect f f0 = function
  | Seen e -> f e
  | Keep k -> f0 k

  (** val seen_rec :
      ('a1 -> 'a3) -> ('a2 -> 'a3) -> ('a1, 'a2) seen -> 'a3 **)

  let seen_rec f f0 = function
  | Seen e -> f e
  | Keep k -> f0 k

  (** val decide :
      ('a1 -> 'a2) -> ('a2 -> 'a2 -> bool) -> bool -> 'a1 option -> ('a1,
      'a2) seen option -> 'a1 option **)

  let decide ekind keq walked prev s =
    let unseen = if walked then None else prev in
    (match s with
     | Some s0 ->
       (match s0 with
        | Seen e -> Some e
        | Keep k ->
          (match prev with
           | Some p -> if keq (ekind p) k then Some p else unseen
           | None -> unseen))
     | None -> unseen)

  (** val dir_gone : ('a1 -> bool) -> 'a1 -> 'a1 option -> bool **)

  let dir_gone is_dir old now =
    (&&) (is_dir old)
      (match now with
       | Some e -> negb (is_dir e)
       | None -> true)

  type 'a state =
  | Absent
  | Listed of 'a
  | Damaged

  (** val state_rect : 'a2 -> ('a1 -> 'a2) -> 'a2 -> 'a1 state -> 'a2 **)

  let state_rect f f0 f1 = function
  | Absent -> f
  | Listed l -> f0 l
  | Damaged -> f1

  (** val state_rec : 'a2 -> ('a1 -> 'a2) -> 'a2 -> 'a1 state -> 'a2 **)

  let state_rec f f0 f1 = function
  | Absent -> f
  | Listed l -> f0 l
  | Damaged -> f1

  type action =
  | NoWrite
  | Write
  | Refuse

  (** val action_rect : 'a1 -> 'a1 -> 'a1 -> action -> 'a1 **)

  let action_rect f f0 f1 = function
  | NoWrite -> f
  | Write -> f0
  | Refuse -> f1

  (** val action_rec : 'a1 -> 'a1 -> 'a1 -> action -> 'a1 **)

  let action_rec f f0 f1 = function
  | NoWrite -> f
  | Write -> f0
  | Refuse -> f1

  (** val plan : bool -> ('a1 -> bool) -> 'a1 state -> action **)

  let plan repair0 same = function
  | Absent -> Write
  | Listed l -> if same l then NoWrite else Write
  | Damaged -> if repair0 then Write else Refuse
 end
