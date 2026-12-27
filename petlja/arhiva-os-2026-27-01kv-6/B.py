n = int(input())
a = int(input())
b = int(input())

odg = 0
while n > 0:
    odg += 1
    n -= a if odg % 2 == 1 else b

print(odg)
