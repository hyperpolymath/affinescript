{-# OPTIONS --safe --cubical #-}
-- SPDX-License-Identifier: MPL-2.0
-- SPDX-FileCopyrightText: 2026 Jonathan D.A. Jewell (hyperpolymath)
--
-- CubicalCompat.agda
-- ══════════════════
-- Usability witness: the `formal/agda/` theory sources, which are checked
-- under the estate's canonical `--safe --without-K --cubical-compatible`,
-- import cleanly into a FULL `--cubical` development built on the agda/cubical
-- library (v0.8, the last release supporting Agda 2.7.0.1), and their
-- theorems are usable there as cubical paths.
--
-- This module proves nothing new about AffineScript. It is a compatibility
-- fixture: if either source loses `--cubical-compatible`, or starts using a
-- construct `--cubical` rejects, this module stops checking.
--
-- Checked by `just -f formal/justfile check-agda-cubical`.

module CubicalCompat where

open import Cubical.Foundations.Prelude using (Type; Path)
open import Cubical.Data.Equality.Conversion using (eqToPath; pathToEq)
open import Agda.Builtin.Maybe using (Maybe; nothing)
open import Agda.Builtin.List using (_∷_; [])
import Agda.Builtin.Equality as Eq

import QttSemiring      as Q
import BorrowProvenance as B
import CnoSharedRead    as C

-- Re-exported unchanged, in their inductive-equality (`Agda.Builtin`) form.
open Q public using (qplus-comm; qof-plus)
open B public using (safety; stuck-rejected; K1-rejected-by-theorem)
open C public using (field-read-null; readOnly-sound; peek-safe; stable-read)

-- QttSemiring, as a cubical path …
qplus-comm-path : ∀ p q → Path Q.quant (Q.qplus p q) (Q.qplus q p)
qplus-comm-path p q = eqToPath (Q.qplus-comm p q)

-- … and as a path between FUNCTIONS. Function extensionality is not
-- available under `--without-K` alone; in cubical Agda it is a lambda over
-- the interval. This is the use a `--cubical` client gets that the source
-- cannot state itself.
qplus-flip-path : Path (Q.quant → Q.quant → Q.quant) Q.qplus (λ p q → Q.qplus q p)
qplus-flip-path i p q = qplus-comm-path p q i

-- The round trip lands back on the original theorem (inductive equality).
qplus-comm-roundtrip : ∀ p q → Q.qplus p q Eq.≡ Q.qplus q p
qplus-comm-roundtrip p q = pathToEq (qplus-comm-path p q)

-- BorrowProvenance: the K-1 (#554) verdict obtained from the rejection
-- theorem, as a cubical path.
K1-rejected-path : Path (Maybe B.CState) (B.chk B.initC B.K1) nothing
K1-rejected-path = eqToPath B.K1-rejected-by-theorem

-- CnoSharedRead: the necessity witness for the certificate (a move out of a
-- `ref` parameter, then a consume, gets stuck), as a cubical path.
need-certificate-path :
  Path C.Res (C.runP (C.byRef C.mv ∷ C.byOwn ∷ []) C.σ₀) C.stuck
need-certificate-path = eqToPath (C.snd (C.snd (C.snd C.need-certificate)))
