n = int(input())
s = input()

d, m = divmod(n, 2)
need = '1'*d + '/' + '2'*d
ans = m == 1 and s == need

print('Yes' if ans else 'No')
