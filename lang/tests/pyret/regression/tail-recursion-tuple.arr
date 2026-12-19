fun f(n):
  if n == 0: 42
  else: { f(n - 1); 99 }
  end
end

fun g(n):
  if n == 0: { 10; 20 }
  else: g(n - 1).{0}
  end
end

check:
  f(1) is { 42; 99 }
  f(2) is { { 42; 99 }; 99 }
  g(1) is 10
end
