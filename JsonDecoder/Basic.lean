import Lean.Data.Json

open Lean

inductive PathSeg where
  | key (n : String)
  | idx (i : Nat)
  deriving Repr

abbrev Path := List PathSeg

private def Path.render : Path -> String
| [] => "$"
| head :: tail =>
  render tail ++ 
    match head with
    | .key n => s!".{n}"
    | .idx i => s!"[{i}]"

instance : ToString Path where
  toString := Path.render

structure DecodeCtx where
  json : Json
  path : Path

inductive DecodeError.Kind where
  | missing (name : String)
  | outOfBound (i : Nat)
  | wrongType (expecting : String) (got : String)
  | invalid (reason : String)
  deriving Repr, BEq

structure DecodeError where
  path : Path
  kind : DecodeError.Kind

private def DecodeError.render (err : DecodeError) : String :=
  let pre := s!"at {err.path} "
  pre ++
    match err.kind with
    | .missing name => s!"field {name} not found"
    | .outOfBound i => s!"index {i} out of bound"
    | .wrongType expecting got => s!"expecting {expecting} but got {got}"
    | .invalid reason => s!"invalid: {reason}"

instance : ToString DecodeError where
  toString := DecodeError.render

abbrev Decoder α :=
  ReaderT DecodeCtx (Except DecodeError) α

