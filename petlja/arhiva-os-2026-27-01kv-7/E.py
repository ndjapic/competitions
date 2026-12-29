a = []
n = int(input())
for i in range(n):
    x, y, z = map(int, input().split())
    a.append((x*60 + y)*60 + z)

b = []
m = int(input())
for j in range(m):
    x, y, z = map(int, input().split())
    b.append((x*60 + y)*60 + z)

i = j = z = 0
while i < n:
    while a[i] > b[j]:
        j += 1
    z += b[j] - a[i]
    while i < n and a[i] < b[j]:
        i += 1

y, z = divmod(z, 60)
x, y = divmod(y, 60)
print(x, y, z)
