From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.

(**md **Indexed upper values agree with a positional layer scan.**
Keys below represent a (series, X) pair. Payloads are opaque so lookup preserves the
actual rounded stack values. A layer emits one key per observed X. *)
Section Upper.
Context {A : Type}.
Fixpoint materialize (keys : list nat) (values : list A) : nat -> option A :=
  match keys, values with
  | k::ks, v::vs => let rest := materialize ks vs in
                    fun q => if Nat.eqb k q then Some v else rest q
  | _, _ => fun _ => None
  end.
Fixpoint position (q : nat) (keys : list nat) : nat :=
  match keys with [] => 0 | k::ks => if Nat.eqb k q then 0 else S (position q ks) end.
(**md **Materialized lookup agrees with the upper value at the scanned position.**
A missing query indexes one past the last value. *)
Theorem stacked_upper_lookup keys values q :
  length keys = length values ->
  materialize keys values q = nth_error values (position q keys).
Proof.
  revert values. induction keys as [|k ks IH]; intros [|v vs] H; try discriminate; simpl; auto.
  destruct (Nat.eqb k q); simpl; auto.
Qed.
End Upper.

(**md **The composite (series, X) index uses the final layer's positional upper value.**
The series sequence is the order returned by stack layout, after any permutation. *)
Theorem stacked_series_x_lookup {A : Type} series xs (layers : list (list A)) s x row :
  length series = length layers ->
  nth_error layers (position s series) = Some row ->
  length xs = length row ->
  option_map (fun lookup => lookup x)
    (materialize series (map (materialize xs) layers) s) =
  Some (nth_error row (position x xs)).
Proof.
  intros Hlen Hrow Hwidth.
  rewrite stacked_upper_lookup by (rewrite map_length; exact Hlen).
  rewrite nth_error_map, Hrow. simpl. rewrite stacked_upper_lookup by exact Hwidth.
  reflexivity.
Qed.

(**md **Preparing the closing edge preserves ray-crossing parity.**
The crossing predicate includes the exact orientation and Y-straddle tests. *)
Section Lasso.
Context {P : Type}.
Fixpoint adjacent (a : P) (rest : list P) :=
  match rest with [] => [] | b::bs => (a,b)::adjacent b bs end.
Fixpoint closed_edges (first a : P) (rest : list P) :=
  match rest with [] => [(a,first)] | b::bs => (a,b)::closed_edges first b bs end.
Lemma closure_exact first a rest :
  closed_edges first a rest = adjacent a (rest ++ [first]).
Proof. revert a. induction rest; intros; simpl; congruence. Qed.
(**md **The prepared edge fold agrees with the closed-list crossing parity.**
Both folds use the same per-edge predicate. *)
Theorem prepared_lasso_parity (cross : P*P -> bool) first a b rest :
  fold_left (fun inside edge => xorb inside (cross edge)) (closed_edges first first (a::b::rest)) false =
  fold_left (fun inside edge => xorb inside (cross edge)) (adjacent first ((a::b::rest) ++ [first])) false.
Proof. rewrite closure_exact. reflexivity. Qed.
End Lasso.

(**md **Hover uses the last matching target, including a target with no IDs.**
The accumulator is replaced even when that ID list is empty. *)
Theorem hover_last_hit {A : Type} (hit : A -> bool) (ids : A -> list nat) targets current :
  fold_left (fun acc t => if hit t then ids t else acc) targets current =
  match rev (filter hit targets) with [] => current | t::_ => ids t end.
Proof.
  revert current. induction targets as [|t ts IH]; intro current; simpl; auto.
  destruct (hit t); simpl; rewrite IH; destruct (rev (filter hit ts)); reflexivity.
Qed.

(**md **Binary search finds precisely the matching index in the sorted interval.**
Natural ranks model ordinal ID comparisons on the finite array plus the query. *)
Fixpoint ordinal_search (key : nat -> nat) (q fuel lo hi : nat) : option nat :=
  match fuel with
  | 0 => None
  | S f =>
      if lo <? hi then
        let mid := lo + (hi-lo)/2 in
        match Nat.compare (key mid) q with
        | Eq => Some mid | Lt => ordinal_search key q f (S mid) hi
        | Gt => ordinal_search key q f lo mid
        end
      else None
  end.
(**md **Binary search returns the unique matching index in the half-open interval.**
The fuel bounds the number of remaining comparisons. *)
Theorem ordinal_search_exact key q n
  (sorted : forall i j, i < j -> j < n -> key i < key j) fuel lo hi i :
  hi <= n -> hi-lo <= fuel ->
  (ordinal_search key q fuel lo hi = Some i <-> lo <= i < hi /\ key i = q).
Proof.
  revert lo hi. induction fuel as [|f IH]; intros lo hi Hn Hfuel; cbn [ordinal_search].
  - split; [discriminate|lia].
  - destruct (lo <? hi) eqn:Hbounds; [apply Nat.ltb_lt in Hbounds | apply Nat.ltb_ge in Hbounds; split; [discriminate|lia]].
    set (m := lo + (hi-lo)/2).
    assert (lo <= m < hi) as Hm by (unfold m; pose proof (Nat.div_lt (hi-lo) 2 ltac:(lia) ltac:(lia)); lia).
    destruct (Nat.compare (key m) q) eqn:C.
    + apply Nat.compare_eq in C. split; [intro H; injection H as H; subst i; split; assumption|].
      intros [[L U] E]. assert (i=m) by
        (destruct (Nat.lt_trichotomy i m) as [H|[H|H]]; auto;
         [pose proof (sorted i m H ltac:(lia)) | pose proof (sorted m i H ltac:(lia))]; lia).
      congruence.
    + apply Nat.compare_lt_iff in C. rewrite IH by lia.
      split; [lia|]. intros [[L U] E]. assert (m<i) by
        (destruct (Nat.lt_trichotomy i m) as [H|[H|H]]; [pose proof (sorted i m H ltac:(lia))|subst|]; lia).
      lia.
    + apply Nat.compare_gt_iff in C. rewrite IH by lia.
      split; [lia|]. intros [[L U] E]. assert (i<m) by
        (destruct (Nat.lt_trichotomy i m) as [H|[H|H]]; [|subst|pose proof (sorted m i H ltac:(lia))]; lia).
      lia.
Qed.

(**md **The unique sorted-array search returns the same optional index as a linear scan.**
Both return None for missing IDs. *)
Corollary ordinal_search_eq_find key q n
  (sorted : forall i j, i < j -> j < n -> key i < key j) :
  ordinal_search key q n 0 n = find (fun i => Nat.eqb (key i) q) (seq 0 n).
Proof.
  pose proof (fun i => ordinal_search_exact key q n sorted n 0 n i ltac:(lia) ltac:(lia)) as exact_index.
  destruct (find _ _) as [i|] eqn:H.
  - apply find_some in H as [Hin Heq]. apply in_seq in Hin. apply Nat.eqb_eq in Heq.
    apply exact_index. lia.
  - destruct (ordinal_search key q n 0 n) as [i|] eqn:E; auto.
    destruct (proj1 (exact_index i) eq_refl) as [Hin Heq].
    pose proof (find_none _ _ H i (proj2 (in_seq n 0 i) ltac:(lia))) as C.
    apply Nat.eqb_neq in C. contradiction.
Qed.
