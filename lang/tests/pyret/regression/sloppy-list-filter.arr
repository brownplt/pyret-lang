
check: 
  [list: -1, 0, 1, 2].filter(lam(x): x end) 
    raises "Boolean"
  [list: "hello", "", "world", "a"].filter(lam(x): x end) 
    raises "Boolean"
end

fun burn(n):
  if n <= 0: 0
  else: burn(n - 1) + 1
  end
end

fun after-pause(v) block:
  burn(100000)
  v
end

check "https://github.com/brownplt/pyret-lang/issues/2004":
  [list: 1, 2].filter(lam(_): "not-a-boolean" end) raises "Boolean"
  [list: 1, 2].filter(lam(_): after-pause("not-a-boolean") end) raises "Boolean"
  [list: 1, 2].filter(lam(_): after-pause("") end) raises "Boolean"
  raw-array-filter(lam(_): "not-a-boolean" end, [raw-array: 1, 2]) raises "Boolean"
  raw-array-filter(lam(_): after-pause("not-a-boolean") end, [raw-array: 1, 2]) raises "Boolean"
  raw-array-filter(lam(_): after-pause("") end, [raw-array: 1, 2]) raises "Boolean"

  [list: 1, 2, 3, 4].filter(lam(n): after-pause(n > 2) end) is [list: 3, 4]
  raw-array-filter(lam(n): after-pause(n > 2) end, [raw-array: 1, 2, 3, 4])
    is=~ [raw-array: 3, 4]
end
