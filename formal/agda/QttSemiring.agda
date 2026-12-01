{-# OPTIONS --safe --without-K --cubical-compatible #-}
-- SPDX-License-Identifier: MPL-2.0
-- SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath)
--
-- QttSemiring.agda
-- ════════════════
-- The QTT quantity semiring {0, 1, ω}: the Agda source of truth for the
-- theory statements of `formal/QttSemiring.v` (PROOF-POLICY §1; obligation
-- P-4 of docs/PROOF-NEEDS.adoc). The Rocq file is this source's Rocq leg.
-- The statement-by-statement comparison is in `formal/agda/README.adoc`.
--
-- Contents, in the order of the Rocq file:
--   * `quant`, context addition `qplus`, scaling `qmult`;
--   * the twelve semiring laws, by exhaustive case analysis;
--   * the usage order 0 ≤ 1 ≤ ω, as `rank p ≤ rank q`;
--   * the affine facts: 1 + 1 = ω, which exceeds the affine bound `≤ 1`;
--   * the bridge `qof (m + n) ≡ qplus (qof m) (qof n)`: occurrences add.
--
-- What is modelled: the algebra only. Nothing here mentions
-- `lib/quantity.ml`; that the tables below equal `q_add` / `q_mul` there is
-- a separate (engineering) claim, held by inspection today.
--
-- Checked with exactly `agda --safe --without-K --cubical-compatible`
-- (`just -f formal/justfile check-agda`). `--safe` refuses postulates.
--
-- The import cone is this file plus `Agda.Builtin.Nat` and
-- `Agda.Builtin.Equality` (and `Agda.Builtin.Bool`, which the former
-- imports). No agda-stdlib. The logic (⊥, ⊤, ¬, ×, ≤) is defined here so that
-- no library enters the cone.

module QttSemiring where

open import Agda.Builtin.Nat using (zero; suc; _+_) renaming (Nat to ℕ)
open import Agda.Builtin.Equality using (_≡_; refl)

------------------------------------------------------------------------
-- Logic

data ⊥ : Set where

record ⊤ : Set where
  constructor tt

infix 3 ¬_
¬_ : Set → Set
¬ A = A → ⊥

infixr 2 _×_
infixr 4 _,_
record _×_ (A B : Set) : Set where
  constructor _,_
  field
    fst : A
    snd : B

-- The order on ℕ, with the constructors of Rocq's `le` (`le_n`, `le_S`), so
-- that `qle` below unfolds to the same inductive family as in the Rocq leg.
infix 4 _≤_
data _≤_ (n : ℕ) : ℕ → Set where
  le-n : n ≤ n
  le-S : ∀ {m} → n ≤ m → n ≤ suc m

≤-trans : ∀ {l m n} → l ≤ m → m ≤ n → l ≤ n
≤-trans p le-n     = p
≤-trans p (le-S q) = le-S (≤-trans p q)

0≤ : ∀ n → 0 ≤ n
0≤ zero    = le-n
0≤ (suc n) = le-S (0≤ n)

-- The same order, computed by recursion. It is used only to refute a closed
-- instance (`2 ≤ 1` below) without matching on `_≤_` at a non-variable
-- index: under --cubical-compatible that match needs injectivity of `suc`
-- and draws the UnsupportedIndexedMatch warning. Every match on `_≤_` in
-- this file is at variable indices.
Le : ℕ → ℕ → Set
Le zero    n       = ⊤
Le (suc m) zero    = ⊥
Le (suc m) (suc n) = Le m n

Le-refl : ∀ n → Le n n
Le-refl zero    = tt
Le-refl (suc n) = Le-refl n

Le-step : ∀ m n → Le m n → Le m (suc n)
Le-step zero    n       l = tt
Le-step (suc m) zero    ()
Le-step (suc m) (suc n) l = Le-step m n l

≤→Le : ∀ {m n} → m ≤ n → Le m n
≤→Le {m} le-n         = Le-refl m
≤→Le {m} (le-S {n} p) = Le-step m n (≤→Le p)

------------------------------------------------------------------------
-- The carrier and its two operations

data quant : Set where
  Zero One Omega : quant

-- Context addition: how usages combine when a variable is used in two
-- places. 1 + 1 = ω is the crux: two linear uses exceed the affine bound.
qplus : quant → quant → quant
qplus Zero  q     = q
qplus One   Zero  = One
qplus One   One   = Omega
qplus One   Omega = Omega
qplus Omega q     = Omega

-- Scaling: how a usage is multiplied when it passes through a binder of a
-- given multiplicity.
qmult : quant → quant → quant
qmult Zero  q     = Zero
qmult One   q     = q
qmult Omega Zero  = Zero
qmult Omega One   = Omega
qmult Omega Omega = Omega

------------------------------------------------------------------------
-- Semiring laws (exhaustive case analysis)

qplus-0-l : ∀ q → qplus Zero q ≡ q
qplus-0-l q = refl

qplus-0-r : ∀ q → qplus q Zero ≡ q
qplus-0-r Zero  = refl
qplus-0-r One   = refl
qplus-0-r Omega = refl

qplus-comm : ∀ p q → qplus p q ≡ qplus q p
qplus-comm Zero  Zero  = refl
qplus-comm Zero  One   = refl
qplus-comm Zero  Omega = refl
qplus-comm One   Zero  = refl
qplus-comm One   One   = refl
qplus-comm One   Omega = refl
qplus-comm Omega Zero  = refl
qplus-comm Omega One   = refl
qplus-comm Omega Omega = refl

qplus-assoc : ∀ p q r → qplus p (qplus q r) ≡ qplus (qplus p q) r
qplus-assoc Zero  q     r     = refl
qplus-assoc One   Zero  r     = refl
qplus-assoc One   One   Zero  = refl
qplus-assoc One   One   One   = refl
qplus-assoc One   One   Omega = refl
qplus-assoc One   Omega r     = refl
qplus-assoc Omega q     r     = refl

qmult-0-l : ∀ q → qmult Zero q ≡ Zero
qmult-0-l q = refl

qmult-0-r : ∀ q → qmult q Zero ≡ Zero
qmult-0-r Zero  = refl
qmult-0-r One   = refl
qmult-0-r Omega = refl

qmult-1-l : ∀ q → qmult One q ≡ q
qmult-1-l q = refl

qmult-1-r : ∀ q → qmult q One ≡ q
qmult-1-r Zero  = refl
qmult-1-r One   = refl
qmult-1-r Omega = refl

qmult-comm : ∀ p q → qmult p q ≡ qmult q p
qmult-comm Zero  Zero  = refl
qmult-comm Zero  One   = refl
qmult-comm Zero  Omega = refl
qmult-comm One   Zero  = refl
qmult-comm One   One   = refl
qmult-comm One   Omega = refl
qmult-comm Omega Zero  = refl
qmult-comm Omega One   = refl
qmult-comm Omega Omega = refl

qmult-assoc : ∀ p q r → qmult p (qmult q r) ≡ qmult (qmult p q) r
qmult-assoc Zero  q     r     = refl
qmult-assoc One   q     r     = refl
qmult-assoc Omega Zero  r     = refl
qmult-assoc Omega One   Zero  = refl
qmult-assoc Omega One   One   = refl
qmult-assoc Omega One   Omega = refl
qmult-assoc Omega Omega Zero  = refl
qmult-assoc Omega Omega One   = refl
qmult-assoc Omega Omega Omega = refl

qdistrib-l : ∀ p q r → qmult p (qplus q r) ≡ qplus (qmult p q) (qmult p r)
qdistrib-l Zero  q     r     = refl
qdistrib-l One   q     r     = refl
qdistrib-l Omega Zero  Zero  = refl
qdistrib-l Omega Zero  One   = refl
qdistrib-l Omega Zero  Omega = refl
qdistrib-l Omega One   Zero  = refl
qdistrib-l Omega One   One   = refl
qdistrib-l Omega One   Omega = refl
qdistrib-l Omega Omega Zero  = refl
qdistrib-l Omega Omega One   = refl
qdistrib-l Omega Omega Omega = refl

qdistrib-r : ∀ p q r → qmult (qplus p q) r ≡ qplus (qmult p r) (qmult q r)
qdistrib-r Zero  q     r     = refl
qdistrib-r One   Zero  Zero  = refl
qdistrib-r One   Zero  One   = refl
qdistrib-r One   Zero  Omega = refl
qdistrib-r One   One   Zero  = refl
qdistrib-r One   One   One   = refl
qdistrib-r One   One   Omega = refl
qdistrib-r One   Omega Zero  = refl
qdistrib-r One   Omega One   = refl
qdistrib-r One   Omega Omega = refl
qdistrib-r Omega Zero  Zero  = refl
qdistrib-r Omega Zero  One   = refl
qdistrib-r Omega Zero  Omega = refl
qdistrib-r Omega One   Zero  = refl
qdistrib-r Omega One   One   = refl
qdistrib-r Omega One   Omega = refl
qdistrib-r Omega Omega Zero  = refl
qdistrib-r Omega Omega One   = refl
qdistrib-r Omega Omega Omega = refl

------------------------------------------------------------------------
-- The usage order 0 ≤ 1 ≤ ω

rank : quant → ℕ
rank Zero  = 0
rank One   = 1
rank Omega = 2

qle : quant → quant → Set
qle p q = rank p ≤ rank q

qle-refl : ∀ q → qle q q
qle-refl q = le-n

qle-trans : ∀ p q r → qle p q → qle q r → qle p r
qle-trans p q r = ≤-trans

qle-zero-min : ∀ q → qle Zero q
qle-zero-min q = 0≤ (rank q)

qle-omega-max : ∀ q → qle q Omega
qle-omega-max Zero  = le-S (le-S le-n)
qle-omega-max One   = le-S le-n
qle-omega-max Omega = le-n

------------------------------------------------------------------------
-- The affine facts

-- Using a linear (1) value twice overflows to ω: it exceeds the affine
-- bound `≤ 1`. This is the algebraic heart of "a linear value is used once".
linear-used-twice : qplus One One ≡ Omega
linear-used-twice = refl

affine-bound-exceeded : ¬ qle (qplus One One) One
affine-bound-exceeded p = ≤→Le p

-- Erased (0) variables contribute nothing and absorb under scaling.
erased-scales-away : ∀ q → qmult Zero q ≡ Zero
erased-scales-away q = refl

------------------------------------------------------------------------
-- Bridge: occurrence counts abstract to quantities

qof : ℕ → quant
qof 0             = Zero
qof 1             = One
qof (suc (suc n)) = Omega

-- `qof` is a homomorphism on addition: occurrences add under `qplus`. A
-- variable used m times in `f` and n times in `a` is used m + n times in
-- `f a`, which abstracts to `qplus`; if both are 1, the total is ω.
qof-plus : ∀ m n → qof (m + n) ≡ qplus (qof m) (qof n)
qof-plus 0             0             = refl
qof-plus 0             1             = refl
qof-plus 0             (suc (suc n)) = refl
qof-plus 1             0             = refl
qof-plus 1             1             = refl
qof-plus 1             (suc (suc n)) = refl
qof-plus (suc (suc m)) n             = refl

qof-linear-twice : (qof 1 ≡ One) × (qof (1 + 1) ≡ Omega)
qof-linear-twice = refl , refl
