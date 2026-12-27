n = int(input())
glasovi, ranije = [], []

for i in range(n):
    predlog = list(map(int, input().split()))
    glasovi.append(predlog)
    ranije.append(sum(predlog))

c0 = -1
for l in range(8):
    for r in range(l+1, 9):
        c = 0
        for i in range(n):
            kasnije = ranije[i] - glasovi[i][l] - glasovi[i][r]
            if (ranije[i] > 4) != (kasnije > 3):
                c += 1
        if c0 < c:
            l0, r0, c0 = l, r, c

print(l0+1, r0+1, c0)
