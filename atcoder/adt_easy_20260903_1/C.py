h, w = map(int, input().split())

a = []
for i in range(h):
    a.append(list(map(int, input().split())))

ans = True
for i2 in range(h):
    for i1 in range(i2):
        for j2 in range(w):
            for j1 in range(j2):
                if ans:
                    ans = a[i1][j1] + a[i2][j2] <= a[i2][j1] + a[i1][j2]

print('Yes' if ans else 'No')
