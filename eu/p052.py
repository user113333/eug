divisor = 2 * 2 * 5 * 3

def s(i):
    return sorted(str(i))

def sol():
    for x1 in range(divisor, 10**10):
        x2 = x1 * 2
        x3 = x1 * 3
        x4 = x1 * 4
        x5 = x1 * 5
        x6 = x1 * 6
        
        if s(x1) == s(x2) == s(x3) == s(x4) == s(x5) == s(x6):
            return x1
        
print(sol())