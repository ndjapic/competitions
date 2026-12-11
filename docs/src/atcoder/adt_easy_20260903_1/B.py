from collections import Counter

s = input()
c = Counter(s)

i = ord('a')
while chr(i) in c:
    i += 1

print(chr(i))
