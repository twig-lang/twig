using Std.Prelude;

"this is a comment!"

#[extern] fn (i32) + (_:i32) i32;

fn add(l: i32, r: i32) i32 = l + r;

fn addsub(
  l: i32,
  r: i32,
  :mode: bool = True
) i32 = match mode {
  True = l + r,
  False = l * r};

fn (i32) twice() i32 = self + self;
const five: i32 = 1.twice() + 3;

type bool = match True, False;

fn maybe(:left?: bool, :right?: bool) i32 =
    match left? {
        True = 1,
        False = 0};

const one: i32 = maybe(:left? False, :right? True) + maybe(:left? True, :right? True);

module Array = import Std.Array;
module IntArray = Array(:Item type i32);

using IntArray;

const large-fnptr = #IntArray.t.twice;

"evil cast syntax"
fn (i32) as pass = pass;

fn (IntArray.t) [x: i32] i32 = pass;

const example = IntArray.filled(:length 16, :value 1)[1];

sig BitNot = (
  type t;
  fn (t) not() t;
);

sig BitOr = (
  type t;
  fn (t) | (_: t) t;
);

module Nor(M: BitOr & BitNot) = (
    type t = M.t;
    fn (t) |~ (other: t) t = (self | other).not();
);

const st: str = 'example!';
const c: char = `c`;

const pi: f64 = 3.141592f64;

"it's THAT bad :("
fn handle_exception(
  inner: fn(label Error.t) i32
) IntResult.t =
  "handles the 'didnt throw' case"
  label ok IntResult.t {

    "we MAY HAVE returned from the label, so we wrap it in an Error"
    IntResult.Error(

      "the label to pass to inner()"
      label error Error.t {

        "if successful we GOTO ok"
        break ok(
          IntResult.Ok(
            inner(error)
          )
        )
      }
    )
  };

  "it would have been break LABEL with EXPR, but it was too ugly"

"both declarations..."
using Std.Prelude;
extends Std;

"and module-wide arguments and signature"
module(type :Item): (
  type t;
  fn (t) [x: u32] Item;
);

type t = pass;
fn (t) [x: u32] Item = pass;

"mutable stuff (i actually forgot about set lol)"
fn factorial(var x: u32): u32 = (
  let var r = 1;

  "maybe i should add if/else and while statements?"
  while x > 2 do (
    set r = r * x;
    set x = x - 1
  );

  r
);

fn sum(vals: [32]f32, to: @var f32) = pass;
fn rw(dest: @var f32, from: @f32) = set @dest = @from;
