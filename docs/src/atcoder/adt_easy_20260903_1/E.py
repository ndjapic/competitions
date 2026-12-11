n, q = map(int, input().split())
a = list(map(int, input().split()))
b = list(map(int, input().split()))

ans = sum(min(u, v) for u, v in zip(a, b))
for i in range(q):
    c, x, v = input().split()
    x, v = int(x) - 1, int(v)
    ans -= min(a[x], b[x])

    if c == 'A':
        a[x] = v
    else:
        b[x] = v

    ans += min(a[x], b[x])
    print(ans)
