module main

import std/os/env

type res
  Done(v : int)
  Jumped(l : int)

effect jump
  ctl label() : int
  ctl goto(l : int) : res

fun run(n : int) : div int
  var counter := 0
  var i := n
  var acc := 0
  val r =
    with handler
      ctl goto(l) Jumped(l)
      ctl label()
        counter := counter + 1
        val c = counter
        fun jump()
          match resume(c)
            Jumped(d) | d == c -> jump()
            other -> other
        jump()
    val top = label()
    if i == 0 then Done(acc)
    else
      acc := acc + i
      i := i - 1
      goto(top)
  match r
    Done(x) -> x
    Jumped(_) -> -1

pub fun main()
  val n = get-args().head("").parse-int.default(5)
  val r = run(n)
  println(r)
