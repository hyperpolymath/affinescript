{-# OPTIONS --safe --without-K --cubical-compatible #-}
-- SPDX-License-Identifier: MPL-2.0
-- SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath)
--
-- CnoAbsoluteZeroBridge.agda
-- ══════════════════════════
-- Cross-repository bridge for the CNO-shared-read experiment
-- (`formal/agda/CNO-SHARED-READ-EXPERIMENT.adoc`). It imports
-- `hyperpolymath/absolute-zero` `proofs/agda/CNO.agda` UNCHANGED and asks:
-- does a read satisfy absolute-zero's CNO definition, and if not, which
-- clause fails and what weakening is needed?
--
-- Answers proved here, against absolute-zero's own machine:
--   * `read-is-not-cno`  — the unchanged definition rejects a read. This is
--     absolute-zero's own theorem `load-not-cno`, re-exported: a `Load`
--     changes a register, and `IsCNO` compares registers.
--   * `NullOnMem a p`    — the weakening: every normal stop leaves memory
--     cell `a` as it was. Drops the register clause and the termination
--     clause; keeps memory.
--   * `cno→null-on-mem`  — it IS a weakening: every CNO is null on every cell.
--   * `load-null`        — a read is null on every cell.
--   * `store-not-null`   — a write is not null on the cell it writes.
--   * `loop-null-not-terminating` — a divergent program is null on every cell
--     and is not a CNO: the termination clause has to go for reads.
--
-- Not in the repository gate (`just -f formal/justfile check-agda`): it needs
-- agda-stdlib and an absolute-zero checkout. Checked by
-- `formal/agda-xrepo/check.sh`, which pins both.

module CnoAbsoluteZeroBridge where

open import Data.Nat using (ℕ)
open import Data.Product using (_×_; _,_)
open import Data.Empty using (⊥)
open import Data.List using ([]; _∷_)
open import Relation.Nullary using (¬_)
open import Relation.Binary.PropositionalEquality using (_≡_; refl; cong)

open import CNO
open ProgramState

-- The unchanged definition rejects a read.
read-is-not-cno : ¬ IsCNO load-prog
read-is-not-cno = load-not-cno

-- The weakened, place-relative notion.
NullOnMem : ℕ → Program → Set
NullOnMem a p = ∀ {s s'} → p ⊢ start s ⇓ s' → state-memory s' a ≡ state-memory s a

cno→null-on-mem : ∀ {p} → IsCNO p → ∀ a → NullOnMem a p
cno→null-on-mem cno a {s} d with IsCNO.cno-identity cno {s} d
... | m , _ = m a

-- A read is null on every cell. Proved through determinism (`⇓-det`) and
-- one constructed run, not by matching on the derivation (a match there is
-- an indexed match that --cubical-compatible warns about).
load-null : ∀ a r b → NullOnMem b (Load a r ∷ [])
load-null a r b {s} d = cong (λ x → state-memory x b) (⇓-det d (⇓-step refl refl (⇓-end refl)))

-- So a read is null on every cell and still not a CNO.
read-null-not-cno : (∀ b → NullOnMem b load-prog) × ¬ IsCNO load-prog
read-null-not-cno = (λ b {s} {s'} d → load-null 0 0 b {s} {s'} d) , load-not-cno

-- A write is not null on the cell it writes.
store-prog : Program
store-prog = Store 0 0 ∷ []

5≢0 : ¬ (5 ≡ 0)
5≢0 ()

store-not-null : ¬ NullOnMem 0 store-prog
store-not-null n =
  5≢0 (n {mk-state empty-memory (5 ∷ []) [] 0} (⇓-step refl refl (⇓-end refl)))

-- A divergent program is null on every cell, vacuously, and not a CNO.
loop-null-not-terminating :
  (∀ b → NullOnMem b loop) × (∀ s → ¬ Terminates loop s) × ¬ IsCNO loop
loop-null-not-terminating =
  (λ b {s} d → absurd (loop-stuck refl d)) ,
  jump-self-diverges ,
  (λ cno → jump-self-diverges empty-state (IsCNO.cno-terminates cno empty-state))
  where
    absurd : ∀ {A : Set} → ⊥ → A
    absurd ()
    empty-state : ProgramState
    empty-state = mk-state empty-memory [] [] 0
