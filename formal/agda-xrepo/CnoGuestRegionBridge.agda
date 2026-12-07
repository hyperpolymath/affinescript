{-# OPTIONS --safe --without-K --cubical-compatible #-}
-- SPDX-License-Identifier: MPL-2.0
-- SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath)
--
-- CnoGuestRegionBridge.agda
-- ═════════════════════════
-- Cross-repository bridge for the CNO-shared-read experiment
-- (`formal/agda/CNO-SHARED-READ-EXPERIMENT.adoc`). It imports the guest-region
-- proof of `metadatastician/standards` PR #1778
-- (`docs/proposals/guest-region/{GuestRegion,GuestRegionLinear}.agda`)
-- UNCHANGED and asks: does a CNO certificate for shared reads close the
-- open borrowed-handle clause, whose missing lemma is `KindSound`?
--
-- Answer: PARTLY.
--   * `shrnull→kindsound` — if every shared borrow carries a null-on-region
--     certificate (so it is not used to write) and every held borrow is a
--     borrow (not an owned handle), `KindSound` holds; with the other
--     premises, `borrowed-nonaliased-if` then gives the non-aliased clause
--     (`borrowed-nonaliased-by-cno`).
--   * `ce5-uncertifiable` — CE-5, the program that breaks `KindSound`, is
--     exactly a shared borrow used to write, so it cannot carry the
--     certificate. In AffineScript the writer in CE-5 is an extern taking
--     `ref` (affinescript probe p03, accepted today), and an extern has no
--     body to certify (`CnoSharedRead.ext-not-certifiable`). So the
--     certificate closes the clause only together with a rule that an
--     extern's `ref` parameter is read-only by contract, or is refused.
--
-- Not in the repository gate: it needs a standards checkout at the pinned
-- PR head. Checked by `formal/agda-xrepo/check.sh`.

module CnoGuestRegionBridge where

open import GuestRegion
open import GuestRegionLinear

-- What a null-on-region certificate for every shared borrow gives, in this
-- model's vocabulary: a shared borrow is not used to write.
ShrNull : List Holder → Set
ShrNull B = ∀ {h} → h ∈ₗ B → kind (static h) ≡ shr → writes (static h) ≡ false

-- The held set B consists of borrows, not owned handles.
AreBorrows : List Holder → Set
AreBorrows B = ∀ {h} → h ∈ₗ B → ¬ (kind (static h) ≡ own)

kind-lemma : (k : Kind) (w : Bool) → ¬ (k ≡ own) → (k ≡ shr → w ≡ false)
           → w ≡ true → k ≡ exc
kind-lemma own w no _ _  = ⊥-elim (no refl)
kind-lemma shr w _  f wt = ⊥-elim (t≢f (trans (sym wt) (f refl)))
kind-lemma exc w _  _ _  = refl

shrnull→kindsound : ∀ B → AreBorrows B → ShrNull B → KindSound B
shrnull→kindsound B ab sn {h} m wt =
  kind-lemma (kind (static h)) (writes (static h)) (ab m) (sn m) wt

-- The borrowed arm of the non-aliased clause, with KindSound discharged by
-- the certificate.
borrowed-nonaliased-by-cno : ∀ R B → PW R → Rooted R B
  → StaticOK (map static B) → AreBorrows B → ShrNull B → NonAliased B
borrowed-nonaliased-by-cno R B pw rooted ok ab sn =
  borrowed-nonaliased-if R B pw rooted ok (shrnull→kindsound B ab sn)

-- CE-5 cannot carry the certificate: its shared borrows write.
ce5-uncertifiable : ¬ ShrNull ce5
ce5-uncertifiable sn = t≢f (sn (inl refl) refl)
