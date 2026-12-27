n = int(input())
a = list(map(int, input().split()))
a[::2] = reversed(a[::2])
print(' '.join(map(str, a)))