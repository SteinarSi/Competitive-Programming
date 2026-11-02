m,s = (int(i) for i in input().split())
start = tuple((int(i) for i in input().split()))
target = tuple((int(i) for i in input().split()))
rotations = [tuple((int(i) for i in input().split())) for _ in range(s)]

seen = {start}
gen = 0
curr = [start]

while len(curr):
    if target in seen:
        print(gen)
        exit()

    gen += 1
    next = []

    for x,l in rotations:
        for perm in curr:
            result = tuple((perm[(x+l-1) % m] if i == x else 
                            perm[(i-1) % m] if x < i < x+l or i < (x+l) % m <= x else
                            perm[i]
                    for i in range(m)))
            if result not in seen:
                next.append(result)
                seen.add(result)

    curr = next

print(-1)
