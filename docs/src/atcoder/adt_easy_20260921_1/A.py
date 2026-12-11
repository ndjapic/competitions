a, b = map(int, input().split())
ans = round(1000 * b / a)

d = []
for i in range(4):
    d.append(str(ans % 10))
    ans //= 10

d.reverse()
s = ''.join(d)
print('.'.join([s[0], s[1:]]))
