def sumsquare(x):
  digits = []
  while x != 0:
    digits.append(x % 10)
    x = x // 10
  return sum([x * x for x in digits])

mem = dict()
def chain_tail(x):
  ox = x
  if ox in mem:
    return mem[x]
  while x != 1 and x != 89:
    x = sumsquare(x)
  mem[ox] = x
  return x

counter = 0
for n in range(1, 10000001):
  if chain_tail(n) == 89:
    counter += 1

# 8581146
print(counter)