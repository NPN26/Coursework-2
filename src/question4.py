# CW2, QUESTION 4

# a. (5 marks)
def next_permutation(xs):
    """Find the lexicographically next greater permutation of the input list.
    
    Algorithm:
    1. Find rightmost pair where xs[i] < xs[i+1] (descending point)
    2. Find rightmost element greater than xs[i]
    3. Swap these elements
    4. Reverse the subarray after position i
    
    Time complexity: O(n) where n is length of input list
    Space complexity: O(1) as modifications are done in-place
    
    Examples:
        >>> next_permutation([1,2,0])
        [2,0,1]
        >>> next_permutation([2,1,0])
        None  # Already largest permutation
    """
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
    """Find the nth permutation of the input list in lexicographic order.
    
    Algorithm uses factorial number system to find the nth permutation:
    1. Calculate total possible permutations
    2. For each position, calculate permutations per prefix
    3. Use n to determine which number goes in current position
    4. Adjust n for next iteration
    
    Args:
        xs: Input list of numbers
        n: Index of desired permutation (0-based)
    
    Examples:
        >>> nth_permutation([0,1,2], 3)
        [1,2,0]
        >>> nth_permutation([1,2,3,4], 12)
        [3,1,2,4]
    """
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
    # Test next_permutation
    print("Testing next_permutation:")
    print(next_permutation([1, 2, 0]))      # [2, 0, 1]
    print(next_permutation([1, 1, 5]))      # [1, 5, 1]
    print(next_permutation([2, 1, 0]))      # None (already largest)
    print(next_permutation([0]))            # None (single element)
    print(next_permutation([1, 3, 2]))      # [2, 1, 3]
    
    # Test nth_permutation
    print("\nTesting nth_permutation:")
    print(nth_permutation([0, 1, 2], 3))    # [1, 2, 0]
    print(nth_permutation([1, 2, 3, 4], 12))# [3, 1, 2, 4]
    print(nth_permutation([1, 2], 1))       # [2, 1]
    print(nth_permutation([1, 2, 3], 0))    # [1, 2, 3] (first permutation)
    print(nth_permutation([1, 2, 3], 5))    # [3, 2, 1]
