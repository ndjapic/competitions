n, m = map(int, input().split())

tabla = []
for i in range(n):
    tabla.append(list(map(int, input().split())))

zauzeto = sum(tabla[0])
for i in range(1, n):
    zauzeto += tabla[i][m-1]

q = int(input())
for k in range(q):
    x, y = map(int, input().split())
    x -= 1
    y -= 1
    zauzeto -= tabla[x][y]
    tabla[x][y] ^= 1
    zauzeto += tabla[x][y]
    print('DA' if zauzeto == 0 else 'NE')
