from collections import deque
from heapq import heappush, heappop

with open('day10.in') as file:
    lines = [x.strip() for x in file.readlines()]

regions = [[]]
for line in lines:
    if line == '':
        regions.append([])
    else:
        regions[-1].append(line)

def pos_robots(region):
    positions = []
    for y in range(len(region)):
        for x in range(len(region[0])):
            if region[y][x] == '@':
                positions.append((y,x))
    return positions

def part1_path_to_shelter(region, robot_pos):
    h = len(region)
    w = len(region[0])
    q = deque()
    q.append((robot_pos, 0))
    vis = set()
    def add(y,x,d):
        if (y,x) not in vis and y >= 0 and y < h and x >= 0 and x < w and region[y][x] in {'.', 'S', '@'}:
            q.append(((y,x), d+1))
    while q:
        ((y,x), d) = q.popleft()
        if region[y][x] == 'S':
            return d
        vis.add((y,x))
        add(y+1,x,d)
        add(y-1,x,d)
        add(y,x+1,d)
        add(y,x-1,d)

total = 1
for region in regions:
    region_total = 0
    for robot_pos in pos_robots(region):
        region_total += part1_path_to_shelter(region, robot_pos)
    total *= region_total

part1_ans = total

print(part1_ans)

def print_region(region, robot_positions):
    for y in range(len(region)):
        for x in range(len(region[0])):
            if (y,x) in robot_positions:
                print('M',end='')
            else:
                print(region[y][x], end='')
        print()
    print()

def pos_shelters(region):
    positions = []
    for y in range(len(region)):
        for x in range(len(region[0])):
            if region[y][x] == 'S':
                positions.append((y,x))
    return positions

def part2_path_to_shelter(region):
    robot_positions = pos_robots(region)
    dist = {tuple(robot_positions): 0}
    pq = [(0, 0, tuple(robot_positions), 0)]
    mem = {}
    while pq:
        (_, _, positions, d) = heappop(pq)
        if d > dist.get(positions, float('inf')):
            continue
        if all(region[y][x] == 'S' for (y,x) in positions):
            return d
        def add(dy,dx,d):
            if any(region[y+dy][x+dx] in {'.', 'S', '@'} for (y,x) in positions):
                new_positions = tuple((y+dy,x+dx) if region[y+dy][x+dx] in {'.', 'S', '@'} else (y,x) for (y,x) in positions)
                if (d+1) >= dist.get(new_positions, float('inf')):
                    return
                dist[new_positions] = (d+1)
                cost = 0
                summ = 0
                for position in new_positions:
                    if position in mem:
                        robo_dist = mem[position]
                    else:
                        robo_dist = part1_path_to_shelter(region, position)
                        mem[position] = robo_dist
                    summ += robo_dist
                    cost = max(cost, robo_dist)
                heappush(pq, (cost + d + 1, summ, new_positions, d+1))
        add(1,0,d)
        add(-1,0,d)
        add(0,1,d)
        add(0,-1,d)

total = 1
for i,region in enumerate(regions):
    d = part2_path_to_shelter(region)
    total *= d

part2_ans = total

print(part2_ans)