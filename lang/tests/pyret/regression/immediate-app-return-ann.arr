import contracts as C
check:
  (lam() -> Number: "a" end)() raises-satisfies C.is-fail
  (lam(): "a" end)() is "a"
  (lam(x) -> Any: x + 1 end)(41) is 42
end
