module main

import std/os/env

effect choose
  ctl choose() : bool

effect state
  fun get() : int
  fun put(x : int) : ()

fun walk(i : int) : <choose,state,div> int
  if i == 0 then get()
  else
    val b = choose()
    val s = get()
    put(if b then s + i else s + i + i)
    walk(i - 1)

// The variable is inside the choose handler, so each resumption sees its value at capture.
fun run(n : int) : div int
  with ctl choose() (resume(True) : int) + resume(False)
  var s := 0
  with handler
    fun get() s
    fun put(x) s := x
  walk(n)

pub fun main()
  val n = get-args().head("").parse-int.default(4)
  val r = run(n)
  println(r)
