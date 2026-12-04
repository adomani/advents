set_option profiler true

namespace Day06

def input : System.FilePath := ("Advents"/"AoC2022"/"day06" : System.FilePath).withExtension "input"

def notin [DecidableRel (·≠· : α → α → Prop)] (a : α) : List α → Bool
  | [] => true
  | b::bs => a ≠ b && notin a bs

def nodup [DecidableRel (·≠· : α → α → Prop)] : List α → Bool
  | [] => true
  | a::as => notin a as && (nodup as)

def prev4diffAux [DecidableRel (·≠· : α → α → Prop)] : Nat → List α → Nat
  | t, a::b::c::d::r =>
    if nodup [a,b,c,d]
    then t + 4
    else prev4diffAux (t + 1) (b::c::d::r)
  | _, _ => panic "any 4 consecutive letters overlap"

def prev4diff [DecidableRel (·≠· : α → α → Prop)] (L : List α) : Nat := prev4diffAux 0 L

def prev14diffAux [DecidableRel (·≠· : α → α → Prop)] : Nat → List α → Nat
  | t, a::b::c::d::e::f::g::h::i::j::k::l::m::n::r =>
    if nodup [a,b,c,d,e,f,g,h,i,j,k,l,m,n]
    then t + 14
    else prev14diffAux (t + 1) (b::c::d::e::f::g::h::i::j::k::l::m::n::r)
  | _, _ => panic "any 14 consecutive letters overlap"

def prev14diff [DecidableRel (·≠· : α → α → Prop)] (L : List α) : Nat := prev14diffAux 0 L

def part : Nat → IO Nat
  | 1 => return prev4diff (← IO.FS.readFile input).toList
  | 2 => return prev14diff (← IO.FS.readFile input).toList
  | _ => panic "There were only two parts!"

#eval part 1 -- 1598
#eval part 2 -- 2414

end Day06
