module Bad where
open import Data.Nat
open import Data.Bool
open import Data.Empty public using (⊥)

--------------------
-- Section Title

private variable
  A B : Set
  unused : Set

data Ty : Set where
  `Unit : Ty

postulate
  Val : Ty -> Set
  trustMe : A

syntax Val X = ⟦ X ⟧

id : A -> A
id = \x -> x  

fst : A → B → A
fst x1 y = x1

prime : A → A
prime a' = a'

name' : A → A
name' a = a

pat : A → B → A
pat = λ (x) y → x

val : (X : Ty) (M : Val X) (Y : A) → Val X
val X M Y = M

sub : A → A
sub M₁ = M₁

pair : A → A → A
pair M M₁ = M

_+_ : A → A → A
x + y = let z = x in z -- comment

long : A → A → A → A → A → A → A → A → A → A → A → A → A → A → A
long a b c d e f g h i j k l m n = a

inst : ⦃ x : A ⦄ → A
inst ⦃ x ⦄ = x

w : A → A
w x = y where
  y = x

{-# REWRITE foo-β bar #-}
	tab : A

⟨_⟩⧻_ : A → A → A
⟨ x ⟩⧻ y = x

d₀ : A → A
d₀ x = x

e : A → A
e = d₀

loc : A → A
loc a₀ = a₁
  where
  a₁ : A
  a₁ = a₀

fn : (F : Ty → Val A) (M : {Y : Ty} → Val Y) → A
fn F M = M

ix : (X : Ty₁) → Ty₁
ix X = X

K : Set → Set
K B = B

ret : (K₁ : A) → K A
ret K₁ = K₁

two : (M₁ : A) (M₂ : A) → A
two M₁ M₂ = M₁
