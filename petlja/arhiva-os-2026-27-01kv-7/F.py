n, m = map(int, input().split())
t = list(map(int, input().split()))
t.sort()
pre = [0]
for x in t:
    pre.append(pre[-1] + x)
p3 = [3**i for i in range(n)]

ans = n+1
for mask in range(3**n):
    s, c, i = m, 0, n
    while c < ans and abs(s) <= pre[i] and i > 0:
        i -= 1
        p3i = p3[i]
        p3i2 = p3i * 2
        if mask >= p3i2:
            mask -= p3i2
            s += t[i]
            c += 1
        elif mask >= p3i:
            mask -= p3i
        else:
            s -= t[i]
            c += 1

    if s == 0:
        ans = min(ans, c)

print(ans if ans <= n else -1)
