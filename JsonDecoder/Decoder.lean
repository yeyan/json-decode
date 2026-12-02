import JsonDecoder.Basic

namespace Decoder

open Lean

private def kind : Json -> String
  | .null => "null"
  | .bool _ => "bool"
  | .num _ => "number"
  | .str _ => "string"
  | .arr _ => "array"
  | .obj _ => "object"

def path : Decoder Path := do
  let ctx <- read
  pure ctx.path

def fail (kind : DecodeError.Kind) : Decoder α := do
  let path <- path
  throw { path, kind }

def json : Decoder Json := do
  pure (<- read).json

def str : Decoder String := do
  let j <- json
  match j with
  | .str x => pure x
  | _ => fail (.wrongType "string" <| kind j)

def int : Decoder Int := do
  let j <- json
  match j with
  | .num _ => 
    match j.getInt? with
    | .ok x => pure x
    | _ => fail (.invalid "expecting an integer")
  | _ => fail (.wrongType "integer" <| kind j)

def nat : Decoder Nat := do
  let j <- json
  match j with 
  | .num _ =>
    match j.getNat? with
    | .ok x => pure x
    | _ => fail (.invalid "expecting a non-negative integer")
  | _ => fail (.wrongType "number" <| kind j)

def float : Decoder Float := do
  let j <- json
  match j with
  | .num x => pure x.toFloat
  | _ => fail (.wrongType "float" <| kind j)

def parse (f : α -> Except String β) (dec: Decoder α) : Decoder β := do
  match f (<- dec) with
  | .ok x => pure x
  | .error err => fail (.invalid err)

def field (name : String) (dec : Decoder α) : Decoder α := do
  let j <- json
  match j with
  | .obj kvs =>
    match kvs.get? name with   -- or getObjVal?
    | some x => withReader (fun ctx => { path := .key name :: ctx.path, json := x }) dec
    | none => fail (.missing name)
  | _ => fail (.wrongType "object" <| kind j)

def optField (name : String) (dec : Decoder α) : Decoder (Option α) := do
  let j <- json
  match j with
  | .obj kvs =>
    match kvs.get? name with
    | none | some .null => pure none
    | some x => some <$> withReader (fun ctx => { path := .key name :: ctx.path, json := x }) dec
  | _ => fail (.wrongType "object" <| kind j)
  
def index (i : Nat) (dec : Decoder α) : Decoder α := do
  let j <- json
  match j with
  | .arr xs =>
    match xs[i]? with
    | some x => withReader (fun ctx => { path := .idx i :: ctx.path, json := x }) dec
    | none => fail (.outOfBound i)
  | _ => fail (.wrongType "array" <| kind j)

def array (dec : Decoder α) : Decoder (Array α) := do
  let j <- json
  match j with
  | .arr xs =>
    xs.zipIdx.mapM fun (x, i) => do
      withReader (fun ctx => { path := .idx i :: ctx.path , json := x}) dec
  | _ =>
    fail (.wrongType "array" <| kind j)

def orNone (dec : Decoder α) : Decoder (Option α) := do
  (.some <$> dec) <|> pure .none

def decode (dec : Decoder α) (json : Json) (path : Path := []) : Except DecodeError α :=
  dec.run { json, path }

end Decoder

