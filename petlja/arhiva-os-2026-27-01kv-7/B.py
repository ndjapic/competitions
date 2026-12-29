n = int(input())
g = int(input())
l = l0 = 0
r0 = -1

for r in range(n):
    v = int(input())
    if v > g:
        l = r+1
    elif r-l > r0-l0:
        l0 = l
        r0 = r
        
if r0 < l0:
    print('-')
else:
    print(l0+1, r0 - l0 + 1)
