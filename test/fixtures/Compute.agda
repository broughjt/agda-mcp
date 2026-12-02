module Compute (A : Set) where

open import Data.Nat using (ℕ; zero; suc; _+_)

twice : ℕ → ℕ
twice n = n + n

identity : A → A
identity a = a

private
  hidden : ℕ
  hidden = 3

outer : ℕ → ℕ
outer n = inner n
  where
  inner : ℕ → ℕ
  inner m = suc m

abstract
  secret : ℕ
  secret = 5

local : ℕ → ℕ
local n = {!!}
