# CW2, QUESTION 4

# a. (5 marks)
def next_permutation(xs):
    # Check if it's the last permutation (descending order)
    is_last_permutation = True
    for i in range(len(xs)-1):
        if xs[i] < xs[i+1]:
            is_last_permutation = False
            break
    if is_last_permutation:
        return None
    
    # Find rightmost pair where xs[i] < xs[i+1]
    i = len(xs) - 2
    while xs[i] > xs[i+1]:
        i -= 1
    
    # Find rightmost element greater than xs[i]
    j = len(xs) - 1
    while xs[j] < xs[i]:
        j -= 1
    
    # Swap elements at i and j
    xs[i], xs[j] = xs[j], xs[i]
    
    # Reverse the subarray after position i
    xs[i+1:] = xs[i+1:][::-1]
    return xs

# b. (5 marks)
def nth_permutation(xs, n):
    # Calculate factorial for total permutations
    permutations = 1
    for i in range(1, len(xs)+1):
        permutations *= i
    
    # Make copy of input list to modify
    numbers = xs.copy()
    result = []
    
    # For each position
    for i in range(len(xs)):
        # Calculate permutations per prefix
        permutations //= (len(xs) - i)
        # Find index of number to use
        index = n // permutations
        # Update n for next iteration
        n %= permutations
        # Add number at calculated index to result
        result.append(numbers.pop(index))
    
    return result

if __name__ == '__main__':
    print(next_permutation([1,2,0]))    # [3,1,4,2]
    print(nth_permutation([0,1,2], 3))    # [1,2,0]
    print(nth_permutation([1,2,3,4], 12)) # [3,1,2,4]
