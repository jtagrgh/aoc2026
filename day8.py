seed = "hrcqnwdf"
pass_start = 1454
pass_length = 16

def find_pw(big=0):
    real_start = big + pass_start

    n = 1
    length = len(seed)+1
    while length < real_start:
        n += 1
        length += n

    pw = seed
    i = 0
    while len(pw) < 2*n:
        pw += pw[i:2*i+1][::-1]
        i += 1

    chunk = pw[(n-1):(n-1)+n][::-1]

    chunk_start = length - n

    pw_start = (real_start-1) - chunk_start

    return chunk[pw_start:pw_start+pass_length]

print('part1', find_pw(0))
print('part1', find_pw(100000000000000))