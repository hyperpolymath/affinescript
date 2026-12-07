{-# OPTIONS --safe --without-K --cubical-compatible #-}
-- SPDX-License-Identifier: MPL-2.0
-- SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath)
--
-- CnoSharedRead.agda
-- ══════════════════
-- EXPERIMENT (owner hypothesis, 2026-12-07): "a shared borrow is a Certified
-- Null Effect (CNO) on the borrowed place". Record:
-- `CNO-SHARED-READ-EXPERIMENT.adoc` in this directory. This module is a toy
-- MODEL. It proves nothing about `lib/borrow.ml` or `lib/quantity.ml`.
--
-- Under the v1 ruling for #553 (option E) there are no `&` expressions; the
-- v1 analogue of a shared borrow is a `ref`-mode parameter. So the model is a
-- callee body that receives ONE place `x` (the argument) in `ref` mode, and a
-- caller that passes `x` by `ref` or by `own`.
--
-- Contents
--   1. Commands and a big-step semantics returning done / stuck / loops.
--   2. The absolute-zero CNO, mirrored over this state (`IsCNOₗ`), and the
--      weakened, place-relative notion `NullOn` actually needed for a read.
--      `rd-not-cno`: the tiny read is NOT a CNO (it writes its result), the
--      mirror of absolute-zero's own `load-not-cno`.
--   3. The tiny read (`rd f` = field access through the shared parameter)
--      is null on the place: `field-read-null`. NullOn composes
--      (`null-seq`) without a closedness side condition.
--   4. Adversarial reads that are NOT null on the place, or null only in a
--      weaker sense: write-through, move-out (affinescript probe p14c,
--      accepted today), extern (p03, accepted today), effects (p04),
--      divergence (p09).
--   5. A syntactic certificate `ReadOnly` and its soundness for `NullOn`.
--   6. The v1 use: a non-consuming read ("Peek that does not consume") for a
--      @linear value. Grade 0 for certified ref-mode uses is safe given
--      THREE side conditions, and each is necessary (one counterexample per
--      condition): certificate (CNO), count (QTT), liveness (move tracking).
--   7. What CNO cannot give: stability of two reads under one loan needs the
--      environment to be null on the place too (the Polonius half).
--
-- No agda-stdlib; the logic is defined here (convention of formal/agda/).

module CnoSharedRead where

open import Agda.Builtin.Nat using (zero; suc; _+_; _==_) renaming (Nat to ℕ)
open import Agda.Builtin.Bool using (Bool; true; false)
open import Agda.Builtin.Equality using (_≡_; refl)
open import Agda.Builtin.List using (List; []; _∷_)

------------------------------------------------------------------------
-- Logic

data ⊥ : Set where

⊥-elim : {A : Set} → ⊥ → A
⊥-elim ()

record ⊤ : Set where
  constructor tt

infix 3 ¬_
¬_ : Set → Set
¬ A = A → ⊥

record Σ (A : Set) (B : A → Set) : Set where
  constructor _,_
  field
    fst : A
    snd : B fst
open Σ public
infixr 4 _,_

infixr 2 _×_
_×_ : Set → Set → Set
A × B = Σ A (λ _ → B)

sym : {A : Set} {x y : A} → x ≡ y → y ≡ x
sym refl = refl

trans : {A : Set} {x y z : A} → x ≡ y → y ≡ z → x ≡ z
trans refl e = e

cong : {A B : Set} (f : A → B) {x y : A} → x ≡ y → f x ≡ f y
cong f refl = refl

subst : {A : Set} (P : A → Set) {x y : A} → x ≡ y → P x → P y
subst P refl p = p

if_then_else_ : {A : Set} → Bool → A → A → A
if true  then a else b = a
if false then a else b = b

-- `≤` by recursion, not as an indexed family (keeps matches warning-free).
_≤_ : ℕ → ℕ → Set
zero  ≤ n     = ⊤
suc m ≤ zero  = ⊥
suc m ≤ suc n = m ≤ n

------------------------------------------------------------------------
-- 1. State, commands, semantics

-- Ownership status of the place `x`.
data Own : Set where
  live moved : Own

-- `cells` are the fields of the place `x` handed to the callee; `status` is
-- its ownership; `out` is the callee's result register (a local, NOT part of
-- `x`); `trace` is emitted effects (println).
record St : Set where
  constructor st
  field
    cells  : ℕ → ℕ
    status : Own
    out    : ℕ
    trace  : List ℕ
open St public

-- `stuck` is the error a checker must prevent (use after move, double
-- consume); `loops` is "no normal stop".
data Res : Set where
  done  : St → Res
  stuck : Res
  loops : Res

upd : (ℕ → ℕ) → ℕ → ℕ → (ℕ → ℕ)
upd m f n g = if (g == f) then n else m g

data Cmd : Set where
  rd   : ℕ → Cmd                -- out := x.f  — the tiny read: `fn get(ref p: T) -> Int = p.f`
  wr   : ℕ → ℕ → Cmd            -- x.f := n    — write through the parameter
  mv   : Cmd                    -- move x out  — pass the `ref` parameter on to an `own` parameter
  lit  : ℕ → Cmd                -- out := n    — local work, touches nothing of x
  fx   : ℕ → Cmd                -- emit n      — an effect (println)
  spin : Cmd                    -- diverge     — `while true { }`
  ext  : (St → Res) → Cmd       -- call an extern that takes x by `ref`: body unknown
  _⨾_  : Cmd → Cmd → Cmd
infixr 5 _⨾_

rdAt : Own → ℕ → St → Res
rdAt live  f σ = done (record σ { out = cells σ f })
rdAt moved f σ = stuck

wrAt : Own → ℕ → ℕ → St → Res
wrAt live  f n σ = done (record σ { cells = upd (cells σ) f n })
wrAt moved f n σ = stuck

mvAt : Own → St → Res
mvAt live  σ = done (record σ { status = moved })
mvAt moved σ = stuck

bindR : Res → (St → Res) → Res
bindR (done σ) k = k σ
bindR stuck    k = stuck
bindR loops    k = loops

run : Cmd → St → Res
run (rd f)     σ = rdAt (status σ) f σ
run (wr f n)   σ = wrAt (status σ) f n σ
run mv         σ = mvAt (status σ) σ
run (lit n)    σ = done (record σ { out = n })
run (fx n)     σ = done (record σ { trace = n ∷ trace σ })
run spin       σ = loops
run (ext g)    σ = g σ
run (c₁ ⨾ c₂)  σ = bindR (run c₁ σ) (run c₂)

-- Injectivity of `done`, by a projection rather than a match on `refl`
-- (a match would rely on constructor injectivity, which --cubical-compatible
-- reports as UnsupportedIndexedMatch).
fromDone : St → Res → St
fromDone d (done σ) = σ
fromDone d stuck    = d
fromDone d loops    = d

done-inj : ∀ {a b} → done a ≡ done b → a ≡ b
done-inj {a} e = cong (fromDone a) e

bind-done : ∀ r k {σ'} → bindR r k ≡ done σ'
          → Σ St (λ σ₁ → (r ≡ done σ₁) × (k σ₁ ≡ done σ'))
bind-done (done σ₁) k e = σ₁ , (refl , e)
bind-done stuck     k ()
bind-done loops     k ()

bind-not-stuck : ∀ r k → ¬ (r ≡ stuck)
               → (∀ σ₁ → r ≡ done σ₁ → ¬ (k σ₁ ≡ stuck))
               → ¬ (bindR r k ≡ stuck)
bind-not-stuck (done σ₁) k _  h e = h σ₁ refl e
bind-not-stuck stuck     k ns _ e = ns refl
bind-not-stuck loops     k _  _ ()

------------------------------------------------------------------------
-- 2. CNO (absolute-zero, mirrored) versus null-on-the-place

-- The place `x` is unchanged: every field, and its ownership status.
PlaceEq : St → St → Set
PlaceEq σ' σ = (∀ g → cells σ' g ≡ cells σ g) × (status σ' ≡ status σ)

place-refl : ∀ σ → PlaceEq σ σ
place-refl σ = (λ g → refl) , refl

place-trans : ∀ {σ₂ σ₁ σ} → PlaceEq σ₂ σ₁ → PlaceEq σ₁ σ → PlaceEq σ₂ σ
place-trans (c₂ , s₂) (c₁ , s₁) = (λ g → trans (c₂ g) (c₁ g)) , trans s₂ s₁

-- Observable equality, the analogue of absolute-zero `CNO.obs-eq` (memory,
-- registers, I/O): the place, the result register and the trace.
ObsEq : St → St → Set
ObsEq σ' σ = PlaceEq σ' σ × ((out σ' ≡ out σ) × (trace σ' ≡ trace σ))

Terminates : Cmd → Set
Terminates c = ∀ σ → Σ St (λ σ' → run c σ ≡ done σ')

-- absolute-zero `CNO.IsCNO`, field for field, over this state: total, and
-- every normal stop is observably the identity. (Purity and reversibility
-- are theorems there, not clauses; see `null-left-inverse` below.)
record IsCNOₗ (c : Cmd) : Set where
  field
    cno-terminates : Terminates c
    cno-identity   : ∀ σ σ' → run c σ ≡ done σ' → ObsEq σ' σ

-- THE WEAKENED NOTION. Relative to IsCNOₗ it drops two clauses:
--   * termination (a read may diverge, p09; nullity is a safety property);
--   * identity on `out` and `trace` (a read RETURNS a value; it may emit).
-- It keeps identity on the place, ownership status included.
NullOn : Cmd → Set
NullOn c = ∀ σ σ' → run c σ ≡ done σ' → PlaceEq σ' σ

-- A CNO is null on the place: NullOn really is a weakening.
cno→null : ∀ {c} → IsCNOₗ c → NullOn c
cno→null cno σ σ' e = fst (IsCNOₗ.cno-identity cno σ σ' e)

σ₀ : St
σ₀ = st (λ _ → 5) live 0 []

5≢0 : ¬ (5 ≡ 0)
5≢0 ()

9≢5 : ¬ (9 ≡ 5)
9≢5 ()

moved≢live : ¬ (moved ≡ live)
moved≢live ()

-- The tiny read is NOT a CNO: it changes the result register. This is the
-- mirror of absolute-zero `load-not-cno`; the bridge module
-- `formal/agda-xrepo/CnoAbsoluteZeroBridge.agda` uses the original, unchanged.
rd-not-cno : ¬ IsCNOₗ (rd 0)
rd-not-cno cno = 5≢0 (fst (snd (IsCNOₗ.cno-identity cno σ₀ _ refl)))

-- Nor is it total: a read of a moved place is stuck (use after move). A CNO
-- must stop normally from EVERY state; a read has a precondition.
rd-not-total : ¬ Terminates (rd 0)
rd-not-total t with t (st (λ _ → 5) moved 0 [])
... | σ' , ()

------------------------------------------------------------------------
-- 3. The tiny read is null on the place; NullOn composes

rdAt-null : ∀ o f σ σ' → rdAt o f σ ≡ done σ' → PlaceEq σ' σ
rdAt-null live  f σ σ' e = subst (λ τ → PlaceEq τ σ) (done-inj e) (place-refl σ)
rdAt-null moved f σ σ' ()

-- MAIN POSITIVE: field access through a shared (`ref`) parameter leaves the
-- place, ownership included, exactly as it was.
field-read-null : ∀ f → NullOn (rd f)
field-read-null f σ σ' e = rdAt-null (status σ) f σ σ' e

-- The value read is the field's value.
rdAt-out : ∀ o f σ σ' → rdAt o f σ ≡ done σ' → out σ' ≡ cells σ f
rdAt-out live  f σ σ' e = sym (cong out (done-inj e))
rdAt-out moved f σ σ' ()

null-seq : ∀ {c₁ c₂} → NullOn c₁ → NullOn c₂ → NullOn (c₁ ⨾ c₂)
null-seq {c₁} {c₂} n₁ n₂ σ σ' e with bind-done (run c₁ σ) (run c₂) e
... | σ₁ , (e₁ , e₂) = place-trans {σ'} {σ₁} {σ} (n₂ σ₁ σ' e₂) (n₁ σ σ₁ e₁)

-- Reversibility on the place is a consequence, not a clause: running any
-- two null commands in turn restores the place (absolute-zero
-- `cno-left-inverse`, restricted to the place).
null-left-inverse : ∀ {c d} → NullOn c → NullOn d
  → ∀ {σ σ₁ σ₂} → run c σ ≡ done σ₁ → run d σ₁ ≡ done σ₂ → PlaceEq σ₂ σ
null-left-inverse nc nd {σ} {σ₁} {σ₂} e₁ e₂ =
  place-trans {σ₂} {σ₁} {σ} (nd σ₁ σ₂ e₂) (nc σ σ₁ e₁)

------------------------------------------------------------------------
-- 4. The adversarial step: reads that are not null, or null only weakly

-- A write through the parameter is not null (rejected today only because a
-- parameter is not `let mut`: probe p02).
wr-not-null : ¬ NullOn (wr 0 9)
wr-not-null n = 9≢5 (fst (n σ₀ _ refl) 0)

-- Moving out of the `ref` parameter is not null: the place's ownership
-- changes. `fn steal(ref p: T) -> Int = consume(p)` is ACCEPTED today
-- (probe p14c); `steal(q); consume(q)` then consumes `q` twice (p14).
mv-not-null : ¬ NullOn mv
mv-not-null n = moved≢live (snd (n σ₀ _ refl))

-- An extern taking `ref` cannot be certified from its body: some extern
-- body is not null (CE-5 / probe p03, `region_write(ref r, …)` accepted).
ext-not-certifiable : ¬ (∀ g → NullOn (ext g))
ext-not-certifiable all =
  moved≢live (snd (all (λ σ → done (record σ { status = moved })) σ₀ _ refl))

-- Effects: a read that prints is null on the place but not pure (probe p04).
-- So "null on the place" ≠ "no effects". The CNO purity clause does not
-- survive for AffineScript reads, whose effect rows are separate.
loud-read : Cmd
loud-read = fx 1 ⨾ rd 0

loud-read-null : NullOn loud-read
loud-read-null = null-seq {fx 1} {rd 0} (λ σ σ' e → fx-null σ σ' e) (field-read-null 0)
  where
    fx-null : ∀ σ σ' → run (fx 1) σ ≡ done σ' → PlaceEq σ' σ
    fx-null σ σ' e = subst (λ τ → PlaceEq τ σ) (done-inj e) (place-refl σ)

1∷[]≢[] : ¬ (1 ∷ [] ≡ [])
1∷[]≢[] ()

loud-read-not-cno : ¬ IsCNOₗ loud-read
loud-read-not-cno cno = 1∷[]≢[] (snd (snd (IsCNOₗ.cno-identity cno σ₀ _ refl)))

-- Divergence: `while true { }` in a `ref` callee type-checks (probe p09). It
-- is null on the place (vacuously) and not terminating. So a certificate for
-- AffineScript reads must drop the termination clause.
spin-null : NullOn spin
spin-null σ σ' ()

spin-not-terminating : ¬ Terminates spin
spin-not-terminating t with t σ₀
... | σ' , ()

------------------------------------------------------------------------
-- 5. A syntactic certificate, and its soundness

-- What a checker would enforce on a `ref`-mode body: no write through the
-- parameter, no move out of it, no extern call that takes it.
ReadOnly : Cmd → Set
ReadOnly (rd _)    = ⊤
ReadOnly (wr _ _)  = ⊥
ReadOnly mv        = ⊥
ReadOnly (lit _)   = ⊤
ReadOnly (fx _)    = ⊤
ReadOnly spin      = ⊤
ReadOnly (ext _)   = ⊥
ReadOnly (c₁ ⨾ c₂) = ReadOnly c₁ × ReadOnly c₂

-- The executable check.
_∧_ : Bool → Bool → Bool
true  ∧ b = b
false ∧ b = false

readOnly? : Cmd → Bool
readOnly? (rd _)    = true
readOnly? (wr _ _)  = false
readOnly? mv        = false
readOnly? (lit _)   = true
readOnly? (fx _)    = true
readOnly? spin      = true
readOnly? (ext _)   = false
readOnly? (c₁ ⨾ c₂) = readOnly? c₁ ∧ readOnly? c₂

∧-split : ∀ a b → (a ∧ b) ≡ true → (a ≡ true) × (b ≡ true)
∧-split true  b e = refl , e
∧-split false b ()

readOnly?-sound : ∀ c → readOnly? c ≡ true → ReadOnly c
readOnly?-sound (rd _)    e = tt
readOnly?-sound (wr _ _)  ()
readOnly?-sound mv        ()
readOnly?-sound (lit _)   e = tt
readOnly?-sound (fx _)    e = tt
readOnly?-sound spin      e = tt
readOnly?-sound (ext _)   ()
readOnly?-sound (c₁ ⨾ c₂) e with ∧-split (readOnly? c₁) (readOnly? c₂) e
... | e₁ , e₂ = readOnly?-sound c₁ e₁ , readOnly?-sound c₂ e₂

-- SOUNDNESS: the syntactic certificate implies the semantic one.
readOnly-sound : ∀ c → ReadOnly c → NullOn c
readOnly-sound (rd f)    _ = field-read-null f
readOnly-sound (wr _ _)  ()
readOnly-sound mv        ()
readOnly-sound (lit n)   _ σ σ' e = subst (λ τ → PlaceEq τ σ) (done-inj e) (place-refl σ)
readOnly-sound (fx n)    _ σ σ' e = subst (λ τ → PlaceEq τ σ) (done-inj e) (place-refl σ)
readOnly-sound spin      _ = spin-null
readOnly-sound (ext _)   ()
readOnly-sound (c₁ ⨾ c₂) (r₁ , r₂) =
  null-seq {c₁} {c₂} (readOnly-sound c₁ r₁) (readOnly-sound c₂ r₂)

-- On a live place a certified body never gets stuck.
rdAt-live : ∀ o f σ → o ≡ live → ¬ (rdAt o f σ ≡ stuck)
rdAt-live live  f σ _ ()
rdAt-live moved f σ ()

readOnly-live : ∀ c σ → ReadOnly c → status σ ≡ live → ¬ (run c σ ≡ stuck)
readOnly-live (rd f)    σ _ l = rdAt-live (status σ) f σ l
readOnly-live (wr _ _)  σ ()
readOnly-live mv        σ ()
readOnly-live (lit _)   σ _ _ ()
readOnly-live (fx _)    σ _ _ ()
readOnly-live spin      σ _ _ ()
readOnly-live (ext _)   σ ()
readOnly-live (c₁ ⨾ c₂) σ (r₁ , r₂) l =
  bind-not-stuck (run c₁ σ) (run c₂) (readOnly-live c₁ σ r₁ l)
    (λ σ₁ e → readOnly-live c₂ σ₁ r₂
                (trans (snd (readOnly-sound c₁ r₁ σ σ₁ e)) l))

------------------------------------------------------------------------
-- 6. The v1 use: a non-consuming read for a @linear value

-- A caller holding a @linear value `q` (the place x) passes it either by
-- `ref` to a callee with body c, or by `own` (consumption).
data Call : Set where
  byRef : Cmd → Call
  byOwn : Call

runCall : Call → St → Res
runCall (byRef c) σ = run c σ
runCall byOwn     σ = mvAt (status σ) σ

runP : List Call → St → Res
runP []       σ = done σ
runP (k ∷ ks) σ = bindR (runCall k σ) (runP ks)

uses : (Call → ℕ) → List Call → ℕ
uses g []       = 0
uses g (k ∷ ks) = g k + uses g ks

-- lib/quantity.ml today: a ref-mode argument is a use (probes p05, p06).
gradeToday : Call → ℕ
gradeToday (byRef _) = 1
gradeToday byOwn     = 1

-- Proposed: a ref-mode argument to a CERTIFIED callee is a use of grade 0.
gradePeek : Call → ℕ
gradePeek (byRef _) = 0
gradePeek byOwn     = 1

-- Side condition 1 (CNO): every ref-mode callee is certified.
Certified : List Call → Set
Certified []             = ⊤
Certified (byRef c ∷ ks) = ReadOnly c × Certified ks
Certified (byOwn ∷ ks)   = Certified ks

-- Side condition 3 (liveness): no ref-mode use after the value is moved.
-- In v1 this is lib/borrow.ml's move tracking (control k14b is rejected).
NoRef : List Call → Set
NoRef []             = ⊤
NoRef (byRef _ ∷ ks) = ⊥
NoRef (byOwn ∷ ks)   = NoRef ks

NoRefAfterMove : List Call → Set
NoRefAfterMove []             = ⊤
NoRefAfterMove (byRef _ ∷ ks) = NoRefAfterMove ks
NoRefAfterMove (byOwn ∷ ks)   = NoRef ks

mvAt-live : ∀ o σ → o ≡ live → mvAt o σ ≡ done (record σ { status = moved })
mvAt-live live  σ _  = refl
mvAt-live moved σ ()

nothing-left : ∀ ks σ → uses gradePeek ks ≤ 0 → NoRef ks → runP ks σ ≡ done σ
nothing-left []             σ _  _  = refl
nothing-left (byRef _ ∷ ks) σ _  ()
nothing-left (byOwn ∷ ks)   σ () _

-- THEOREM (peek-safe). With side conditions 1 (certificate), 2 (QTT count
-- ≤ 1 at grade 0 for ref-mode uses) and 3 (liveness), a caller holding a
-- live linear value never gets stuck: no use after move, no double consume.
peek-safe : ∀ ks σ → status σ ≡ live → Certified ks → uses gradePeek ks ≤ 1
          → NoRefAfterMove ks → ¬ (runP ks σ ≡ stuck)
peek-safe []             σ l _          _ _ ()
peek-safe (byRef c ∷ ks) σ l (rc , cks) u n =
  bind-not-stuck (run c σ) (runP ks) (readOnly-live c σ rc l)
    (λ σ₁ e → peek-safe ks σ₁ (trans (snd (readOnly-sound c rc σ σ₁ e)) l) cks u n)
peek-safe (byOwn ∷ ks)   σ l _          u n e =
  done≢stuck (trans (sym (nothing-left ks σ₁ u n))
               (trans (sym (cong (λ r → bindR r (runP ks)) (mvAt-live (status σ) σ l))) e))
  where
    σ₁ : St
    σ₁ = record σ { status = moved }
    done≢stuck : ¬ (done σ₁ ≡ stuck)
    done≢stuck ()

-- Each side condition is necessary: drop one and a stuck run is accepted.
-- (All three start from a live value.)

-- Without the certificate: `steal(q); consume(q)` (probe p14, ACCEPTED today).
need-certificate :
  (uses gradePeek (byRef mv ∷ byOwn ∷ []) ≤ 1)
  × NoRefAfterMove (byRef mv ∷ byOwn ∷ [])
  × ¬ Certified (byRef mv ∷ byOwn ∷ [])
  × (runP (byRef mv ∷ byOwn ∷ []) σ₀ ≡ stuck)
need-certificate = tt , (tt , ((λ { (() , _) }) , refl))

-- Without liveness: `consume(q); peek(q)` (control k14b, rejected by
-- lib/borrow.ml, not by QTT at grade 0).
need-liveness :
  Certified (byOwn ∷ byRef (rd 0) ∷ [])
  × (uses gradePeek (byOwn ∷ byRef (rd 0) ∷ []) ≤ 1)
  × ¬ NoRefAfterMove (byOwn ∷ byRef (rd 0) ∷ [])
  × (runP (byOwn ∷ byRef (rd 0) ∷ []) σ₀ ≡ stuck)
need-liveness = (tt , tt) , (tt , ((λ ()) , refl))

-- Without the count: `consume(q); consume(q)` (p12 / k14, rejected today).
need-count :
  Certified (byOwn ∷ byOwn ∷ [])
  × NoRefAfterMove (byOwn ∷ byOwn ∷ [])
  × ¬ (uses gradePeek (byOwn ∷ byOwn ∷ []) ≤ 1)
  × (runP (byOwn ∷ byOwn ∷ []) σ₀ ≡ stuck)
need-count = tt , (tt , ((λ ()) , refl))

-- What today's grading over-rejects: `peek(q); consume(q)` (probe p06,
-- REJECTED today by lib/quantity.ml) is safe. This is the missing
-- non-consuming read.
peek-then-consume : List Call
peek-then-consume = byRef (rd 0) ∷ byOwn ∷ []

today-rejects : ¬ (uses gradeToday peek-then-consume ≤ 1)
today-rejects ()

peek-accepts-safely : (uses gradePeek peek-then-consume ≤ 1)
                    × ¬ (runP peek-then-consume σ₀ ≡ stuck)
peek-accepts-safely =
  tt , peek-safe peek-then-consume σ₀ refl (tt , tt) tt tt

------------------------------------------------------------------------
-- 7. What a CNO cannot give: the interleaving (the Polonius half)

-- If whatever runs between two reads of one loan is null on the place, the
-- two reads agree with the value at the start of the loan.
stable-read : ∀ f e σ σ' → NullOn e → run (rd f ⨾ (e ⨾ rd f)) σ ≡ done σ'
            → out σ' ≡ cells σ f
stable-read f e σ σ' ne h with bind-done (run (rd f) σ) (run (e ⨾ rd f)) h
... | σ₁ , (h₁ , h₂) with bind-done (run e σ₁) (run (rd f)) h₂
...   | σ₂ , (h₃ , h₄) =
  trans (rdAt-out (status σ₂) f σ₂ σ' h₄)
        (trans (fst (ne σ₁ σ₂ h₃) f) (fst (field-read-null f σ σ₁ h₁) f))

-- Each read is still null on its own, but another writer in between breaks
-- the loan: the second read sees 9, not 5. Ruling the writer out is the
-- borrow checker's job (no write to x while the loan is live), not the
-- certificate's.
interleaved-writer-breaks :
  NullOn (rd 0)
  × ¬ (∀ σ' → run (rd 0 ⨾ (wr 0 9 ⨾ rd 0)) σ₀ ≡ done σ' → out σ' ≡ cells σ₀ 0)
interleaved-writer-breaks = field-read-null 0 , (λ h → 9≢5 (h _ refl))
