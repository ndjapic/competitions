n = int(input())
a = list(map(int, input().split()))

b = [str(x) for x in a if x % 2 == 0]
print(' '.join(b))
