import file("../test-compile-helper.arr") as C

run-str = C.run-str
output = C.output
success = C.success

# The program is in a string because test-pprint round-trips every .arr file
# and `transform` has no tosource
check "https://github.com/brownplt/pyret-lang/issues/2003":
  run-str(```
fun burn(n):
  if n <= 0: 0
  else: 1 + burn(n - 1)
  end
end

t = table: a, b
  row: 1, 2
  row: 3, 4
end

t2 = transform t using a, b:
  a: a + burn(100000),
  b: b + burn(100000)
end

expected = table: a, b
  row: 100001, 100002
  row: 100003, 100004
end

when not(t2 == expected):
  raise("transform produced the wrong table")
end
```) is%(output) success
end
