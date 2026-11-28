/-!
# The arithmetic interface of generated code

`lfortran --show-lean` and `lfortran --backend=lean` emit every procedure once,
as a template over `K : Kinds`, one type per Fortran kind (`K.I4` for
`integer(4)`, `K.R8` for `real(8)`, ...). A procedure asks for the weakest
class it needs:

* `[FKinds K]`: integer and real arithmetic, conversions, comparisons. This
  is what a proof instantiates (`ℤ` and an `FPModel` on `ℝ`,
  `LFortran/Arith/Model.lean`).
* `[FKindsMath K]`: also `sqrt`, `exp`, `sin`, ... (`FRealMath`).
* `[FKindsIO K]`: also formatting of reals for `print`, and the
  conversions formatted I/O uses. The machine instance prints with Lean's
  `toString`, not Fortran list-directed output.

The executable instance is `LFortran.machine` (`LFortran/Runtime.lean`):
`Int8`…`Int64`, `Float32`, `Float`. A program's `main` is one line:
`def main : IO UInt32 := LFortran.run (prog (K := LFortran.machine))`.

Comparisons return `Bool`, so the same code runs and can be reasoned about.
-/

namespace LFortran

/-- Fortran `integer` of one kind: exact `ℤ` in a proof, two's-complement
`Int32` (etc.) when run. -/
class FInt (ι : Type) where
  ofInt : Int → ι
  toInt : ι → Int
  add : ι → ι → ι
  sub : ι → ι → ι
  mul : ι → ι → ι
  /-- Division, truncating toward zero. -/
  div : ι → ι → ι
  /-- `mod`: the remainder with the sign of the dividend. -/
  mod : ι → ι → ι
  /-- `modulo`: the remainder with the sign of the divisor. -/
  modulo : ι → ι → ι
  beq : ι → ι → Bool
  lt : ι → ι → Bool
  le : ι → ι → Bool

/-- Fortran `real` of one kind: `FPModel` operations on `ℝ` in a proof,
`Float` (etc.) when run. -/
class FReal (α : Type) where
  /-- The zero used to initialise a local. Not a rounded literal. -/
  zero : α
  /-- Conversion `integer → real`. -/
  ofInt : Int → α
  /-- The literal `m · 2^e`: the exact value of a Fortran real constant. -/
  lit : Int → Int → α
  /-- Conversion `real → integer`, truncating toward zero. -/
  toInt : α → Int
  add : α → α → α
  sub : α → α → α
  mul : α → α → α
  div : α → α → α
  /-- Negation (exact: a sign change). -/
  neg : α → α
  /-- Absolute value (exact). -/
  abs : α → α
  /-- The sign bit: true for negative values and for `-0`, as Fortran's
  `sign` uses it on a processor with signed zeros. -/
  signbit : α → Bool
  beq : α → α → Bool
  lt : α → α → Bool
  le : α → α → Bool

/-- Real operations an `FPModel` does not model. Only executable instances
provide them; code that uses them runs but is not (yet) provable. -/
class FRealMath (α : Type) where
  sqrt : α → α
  exp : α → α
  log : α → α
  log10 : α → α
  sin : α → α
  cos : α → α
  tan : α → α
  asin : α → α
  acos : α → α
  atan : α → α
  atan2 : α → α → α
  sinh : α → α
  cosh : α → α
  tanh : α → α
  /-- `x ** y` for real `y`. -/
  pow : α → α → α

/-- One Lean type per Fortran kind. -/
structure Kinds where
  I1 : Type
  I2 : Type
  I4 : Type
  I8 : Type
  R4 : Type
  R8 : Type

/-- Arithmetic of every kind, and conversions between real kinds. -/
class FKinds (K : Kinds) where
  i1 : FInt K.I1
  i2 : FInt K.I2
  i4 : FInt K.I4
  i8 : FInt K.I8
  r4 : FReal K.R4
  r8 : FReal K.R8
  /-- `real(x, 8)` of a `real(4)`. -/
  r4to8 : K.R4 → K.R8
  /-- `real(x, 4)` of a `real(8)`: rounds. -/
  r8to4 : K.R8 → K.R4

attribute [instance_reducible, instance] FKinds.i1 FKinds.i2 FKinds.i4 FKinds.i8
  FKinds.r4 FKinds.r8

/-- `FKinds` with the math functions of `FRealMath`. -/
class FKindsMath (K : Kinds) extends FKinds K where
  m4 : FRealMath K.R4
  m8 : FRealMath K.R8

attribute [instance_reducible, instance] FKindsMath.m4 FKindsMath.m8

/-- `FKindsMath` with formatting of reals for `print`, and the conversions
formatted I/O uses.

`LFortran.machine` prints with Lean's `toString`: six digits after the
decimal, so `0.1` prints as `0.100000` and `1e-9` prints as `0.000000`.
That is not Fortran list-directed output. `toFloatR4`/`ofFloatR4` and
`toFloatR8`/`ofFloatR8` feed `FFmt` and `FRead`. -/
class FKindsIO (K : Kinds) extends FKindsMath K where
  fmtR4 : K.R4 → String
  fmtR8 : K.R8 → String
  toFloatR4 : K.R4 → Float
  toFloatR8 : K.R8 → Float
  ofFloatR4 : Float → K.R4
  ofFloatR8 : Float → K.R8

instance {K : Kinds} [FKinds K] : Inhabited K.I1 := ⟨FInt.ofInt 0⟩
instance {K : Kinds} [FKinds K] : Inhabited K.I2 := ⟨FInt.ofInt 0⟩
instance {K : Kinds} [FKinds K] : Inhabited K.I4 := ⟨FInt.ofInt 0⟩
instance {K : Kinds} [FKinds K] : Inhabited K.I8 := ⟨FInt.ofInt 0⟩
instance {K : Kinds} [FKinds K] : Inhabited K.R4 := ⟨FReal.zero⟩
instance {K : Kinds} [FKinds K] : Inhabited K.R8 := ⟨FReal.zero⟩

namespace FInt

variable {ι : Type} [FInt ι]

/-- `do k = lo, hi`, as a list. Step is 1. The `i`-th index is computed as
`ofInt (lo + i)`, so it is exact whenever `lo + i` fits the kind. -/
def range (lo hi : ι) : List ι :=
  (List.range (toInt hi + 1 - toInt lo).toNat).map fun (i : Nat) =>
    ofInt (toInt lo + (i : Int))

/-- `do k = lo, hi, step`, as a list. Matches Fortran's iteration count
`max(0, (hi - lo + step) / step)` (truncating toward zero). -/
def rangeStep (lo hi step : ι) : List ι :=
  let s := toInt step
  if s == 0 then []
  else
    let n := ((toInt hi - toInt lo + s).tdiv s).toNat
    (List.range n).map fun (i : Nat) => ofInt (toInt lo + (i : Int) * s)

/-- `a ** b` in Fortran integer arithmetic. -/
def pow (a b : ι) : ι :=
  let e := toInt b
  if e < 0 then
    let x := toInt a
    if x == 1 then ofInt 1
    else if x == -1 then ofInt (if e % 2 == 0 then 1 else -1)
    else ofInt 0
  else
    ofInt ((toInt a) ^ e.toNat)

def fmax (a b : ι) : ι := if lt a b then b else a
def fmin (a b : ι) : ι := if lt b a then b else a

/-- Unsigned `w`-bit two's-complement representation of an `FInt`. -/
def toBits (w : Nat) (x : ι) : Nat :=
  let m : Int := Int.ofNat (1 <<< w)
  ((toInt x) % m).toNat

/-- Convert a `w`-bit unsigned `Nat` back to signed two's-complement `FInt`. -/
def ofBits (w : Nat) (u : Nat) : ι :=
  let m := 1 <<< w
  let u' := u % m
  let half := 1 <<< (w - 1)
  ofInt (if u' >= half then (u' : Int) - (m : Int) else (u' : Int))

def iand (w : Nat) (a b : ι) : ι := ofBits w (toBits w a &&& toBits w b)
def ior (w : Nat) (a b : ι) : ι := ofBits w (toBits w a ||| toBits w b)
def ieor (w : Nat) (a b : ι) : ι := ofBits w (toBits w a ^^^ toBits w b)
def inot (w : Nat) (a : ι) : ι := ofBits w (((1 <<< w) - 1) ^^^ toBits w a)

def ishft (w : Nat) (a : ι) (shift : Int) : ι :=
  let u := toBits w a
  if shift >= 0 then
    let s := shift.toNat
    if s >= w then ofInt 0 else ofBits w (u <<< s)
  else
    let s := (-shift).toNat
    if s >= w then ofInt 0 else ofBits w (u >>> s)

def ibits (w : Nat) (a : ι) (pos len : Int) : ι :=
  if pos < 0 || len <= 0 then ofInt 0
  else
    let p := pos.toNat
    let l := len.toNat
    if p >= w then ofInt 0
    else ofBits w ((toBits w a >>> p) &&& ((1 <<< l) - 1))

def btest (w : Nat) (a : ι) (pos : Int) : Bool :=
  if pos < 0 then false
  else
    let p := pos.toNat
    if p >= w then false else ((toBits w a >>> p) &&& 1) == 1

def ibset (w : Nat) (a : ι) (pos : Int) : ι :=
  if pos < 0 then a
  else
    let p := pos.toNat
    if p >= w then a else ofBits w (toBits w a ||| (1 <<< p))

def ibclr (w : Nat) (a : ι) (pos : Int) : ι :=
  if pos < 0 then a
  else
    let p := pos.toNat
    if p >= w then a else ofBits w (toBits w a &&& (((1 <<< w) - 1) ^^^ (1 <<< p)))

end FInt

namespace FReal

variable {α : Type} [FReal α]

def fmax (a b : α) : α := if lt a b then b else a
def fmin (a b : α) : α := if lt b a then b else a

/-- `x ** n` for an integer exponent `n`, by binary exponentiation. -/
def powNat (x : α) : Nat → α
  | 0 => ofInt 1
  | n + 1 =>
    let half := powNat x ((n + 1) / 2)
    let sq := mul half half
    if (n + 1) % 2 == 0 then sq else mul sq x

def powInt (x : α) (n : Int) : α :=
  if n < 0 then div (ofInt 1) (powNat x (-n).toNat)
  else powNat x n.toNat

/-- Fortran `floor(x)`: greatest integer `≤ x`. -/
def floorInt (x : α) : Int :=
  let t := toInt x
  if lt x (ofInt t) then t - 1 else t

/-- Fortran `ceiling(x)`: least integer `≥ x`. -/
def ceilInt (x : α) : Int :=
  let t := toInt x
  if lt (ofInt t) x then t + 1 else t

/-- Fortran `nint(x)`: nearest integer, ties away from zero.
Truncates first and compares the exact fractional remainder against `0.5`,
avoiding IEEE 754 rounding errors in `x ± 0.5`. -/
def nintInt (x : α) : Int :=
  let t := toInt x
  let half := lit 1 (-1)
  if signbit x then
    if le half (sub (ofInt t) x) then t - 1 else t
  else
    if le half (sub x (ofInt t)) then t + 1 else t

end FReal

/-- Fortran `complex(4)` / `complex(8)`: a pair of reals. -/
structure FCplx (α : Type) where
  re : α
  im : α

instance {α : Type} [FReal α] : Inhabited (FCplx α) := ⟨⟨FReal.zero, FReal.zero⟩⟩

namespace FCplx

variable {α : Type} [FReal α]

def zero : FCplx α := ⟨FReal.zero, FReal.zero⟩
def ofReal (x : α) : FCplx α := ⟨x, FReal.zero⟩
def neg (a : FCplx α) : FCplx α := ⟨FReal.neg a.re, FReal.neg a.im⟩
def conj (a : FCplx α) : FCplx α := ⟨a.re, FReal.neg a.im⟩
def add (a b : FCplx α) : FCplx α := ⟨FReal.add a.re b.re, FReal.add a.im b.im⟩
def sub (a b : FCplx α) : FCplx α := ⟨FReal.sub a.re b.re, FReal.sub a.im b.im⟩
def mul (a b : FCplx α) : FCplx α :=
  ⟨FReal.sub (FReal.mul a.re b.re) (FReal.mul a.im b.im),
   FReal.add (FReal.mul a.re b.im) (FReal.mul a.im b.re)⟩
def div (a b : FCplx α) : FCplx α :=
  let d := FReal.add (FReal.mul b.re b.re) (FReal.mul b.im b.im)
  ⟨FReal.div (FReal.add (FReal.mul a.re b.re) (FReal.mul a.im b.im)) d,
   FReal.div (FReal.sub (FReal.mul a.im b.re) (FReal.mul a.re b.im)) d⟩
def beq (a b : FCplx α) : Bool :=
  FReal.beq a.re b.re && FReal.beq a.im b.im

def powNat (z : FCplx α) : Nat → FCplx α
  | 0 => ⟨FReal.ofInt 1, FReal.zero⟩
  | n + 1 =>
    let half := powNat z ((n + 1) / 2)
    let sq := mul half half
    if (n + 1) % 2 == 0 then sq else mul sq z

def powInt (z : FCplx α) (n : Int) : FCplx α :=
  if n < 0 then div ⟨FReal.ofInt 1, FReal.zero⟩ (powNat z (-n).toNat)
  else powNat z n.toNat

def abs [FRealMath α] (a : FCplx α) : α :=
  let x := FReal.abs a.re
  let y := FReal.abs a.im
  let m := FReal.fmax x y
  if FReal.beq m FReal.zero then FReal.zero
  else
    let r := FReal.div (FReal.fmin x y) m
    FReal.mul m (FRealMath.sqrt (FReal.add (FReal.ofInt 1) (FReal.mul r r)))

end FCplx

/- Fortran `character` (ASCII/kind 1) operations, preserving Fortran's
blank-padded fixed-length and comparison semantics. -/
namespace FStr

def fix (n : Nat) (s : String) : String :=
  let cs := s.toList
  if cs.length ≥ n then String.ofList (cs.take n)
  else String.ofList (cs ++ List.replicate (n - cs.length) ' ')

def trim (s : String) : String :=
  String.ofList (s.toList.reverse.dropWhile (· == ' ') |>.reverse)

def len (s : String) : Int := Int.ofNat s.length

def lenTrim (s : String) : Int := Int.ofNat (trim s).length

private def cmpList : List Char → List Char → Ordering
  | [], [] => .eq
  | c :: cs, [] =>
    match compare c ' ' with
    | .eq => cmpList cs []
    | o => o
  | [], d :: ds =>
    match compare ' ' d with
    | .eq => cmpList [] ds
    | o => o
  | c :: cs, d :: ds =>
    match compare c d with
    | .eq => cmpList cs ds
    | o => o

def cmp (a b : String) : Ordering := cmpList a.toList b.toList
def beq (a b : String) : Bool := cmp a b == .eq
def lt (a b : String) : Bool := cmp a b == .lt
def le (a b : String) : Bool := cmp a b != .gt

def item (s : String) (idx : Int) : String :=
  match s.toList[(idx - 1).toNat]? with
  | some c => String.singleton c
  | none => " "

def slice (s : String) (lo hi : Int) : String :=
  if hi < lo then ""
  else String.ofList ((s.toList.drop (lo - 1).toNat).take (hi - lo + 1).toNat)

def setSlice (s : String) (lo hi : Int) (v : String) : String :=
  if hi < lo then s
  else
    let i0 := (lo - 1).toNat
    let len := (hi - lo + 1).toNat
    let cs := s.toList
    let repl := (fix len v).toList
    String.ofList (cs.take i0 ++ repl ++ cs.drop (i0 + len))

def rep (s : String) (n : Int) : String := Id.run do
  let mut out := ""
  for _ in [:n.toNat] do
    out := out ++ s
  return out

def ord (s : String) : Int :=
  match s.toList.head? with
  | some c => Int.ofNat c.toNat
  | none => 0

def chr (i : Int) : String :=
  String.singleton (Char.ofNat i.toNat)

def adjustl (s : String) : String :=
  let cs := s.toList
  let rest := cs.dropWhile (· == ' ')
  String.ofList (rest ++ List.replicate (cs.length - rest.length) ' ')

def adjustr (s : String) : String :=
  let cs := s.toList
  let rest := cs.reverse.dropWhile (· == ' ') |>.reverse
  String.ofList (List.replicate (cs.length - rest.length) ' ' ++ rest)

def index (s sub : String) : Int := Id.run do
  let cs := s.toList
  let subl := sub.toList
  if subl.isEmpty then return 1
  if subl.length > cs.length then return 0
  for i in [:cs.length - subl.length + 1] do
    if (cs.drop i).take subl.length == subl then
      return Int.ofNat (i + 1)
  return 0

end FStr

end LFortran
