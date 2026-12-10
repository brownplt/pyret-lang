# https://github.com/brownplt/pyret-lang/issues/2002

# The tail recursion optimization reuses the same variables on every
# iteration, so a closure created in one iteration must not see the
# bindings of a later one.

fun mk-thunks(n, acc):
  if n == 0: acc
  else:
    y = n * 10
    mk-thunks(n - 1, link(lam(): y end, acc))
  end
end

fun is-pos(x): x > 0 end
fun is-neg(x): x < 0 end

fun mk-checkers(n, p, acc):
  if n == 0: acc
  else: mk-checkers(n - 1, is-neg, link(lam(z :: Number%(p)): z end, acc))
  end
end

fun mk-returners(n, p, acc):
  if n == 0: acc
  else: mk-returners(n - 1, is-neg, link(lam(z) -> Number%(p): z end, acc))
  end
end

check:
  mk-thunks(3, empty).map(lam(h): h() end) is [list: 10, 20, 30]
  # the last function in each list was created with p = is-pos
  mk-checkers(2, is-pos, empty).last()(5) is 5
  mk-returners(2, is-pos, empty).last()(5) is 5
end
