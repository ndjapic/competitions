n = int(input())

paketa = nalepnica = 0
for i in range(n):
    a, b = map(int, input().split())
    d, m = divmod(a+b-1, b)
    paketa += d
    nalepnica += b-1-m

print(paketa)
print(nalepnica)
