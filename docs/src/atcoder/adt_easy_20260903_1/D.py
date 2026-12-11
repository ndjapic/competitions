n = int(input())

def like(x):
    d = []
    for i in range(3):
        d.append(x % 10)
        x //= 10
    return d[2] * d[1] == d[0]

while not like(n):
    n += 1

print(n)
