n = int(input())

mx = [0]*n
for i in range(n):
    a = list(map(int, input().split()))
    for j in range(n):
        mx[j] = max(mx[j], a[j])

j0 = 0
for j in range(1, n):
    if mx[j0] > mx[j]:
        j0 = j

print(j0+1)
