# CW2, QUESTION 3

class RoseTree:
    
# a. (5 marks)
    
    """A Rose Tree implementation representing a tree where each node can have multiple children.
    
    The tree is constructed from a tuple of (value, [children]) where children is a list of subtrees.
    Supports indexed access using sequences of indices and iteration in pre-order traversal.
    
    Example:
        rt = ('a', [('b', []), ('c', [])])
        tree = RoseTree(rt)
        tree[[]] -> 'a'     # root value
        tree[[0]] -> 'b'    # first child
        tree[[1]] -> 'c'    # second child
    """

    def __init__(self, tree):
        """Initialize a RoseTree from a tuple of (value, children_list).
        
        Args:
            tree: Tuple of (value, list) where list contains child subtrees
        """
        self.value = tree[0]
        self.children = [RoseTree(child) for child in tree[1]]

    def __getitem__(self, xs):
        """Access tree nodes using sequences of indices.
        
        Args:
            xs: Sequence of indices to traverse down the tree
            
        Returns:
            Value at the node reached by following the index sequence
            
        Raises:
            IndexError: If index sequence leads out of bounds
        """
        node = self
        try:
            for index in xs:
                node = node.children[index]
            return node.value
        except IndexError:
            raise IndexError("index out of bounds")

# b. (5 marks)

    def __iter__(self):
        """Initialize pre-order traversal of the tree.
        
        Uses a stack to track traversal state without recursion.
        Returns self as iterator.
        """
        self.stack = [(self, 0)]
        return self

    def __next__(self):
        """Get next value in pre-order traversal.
        
        Implementation uses an explicit stack to track:
        - Current node being processed
        - Index of next child to visit
        
        The algorithm:
        1. If child_index is 0, return current node's value
        2. If there are unvisited children, push next child onto stack
        3. If all children visited, pop current node
        4. Stop when stack is empty
        
        Returns:
            Next value in pre-order traversal
            
        Raises:
            StopIteration: When traversal is complete
        """
        while self.stack:
            node, child_index = self.stack[-1]
            if child_index == 0:
                self.stack[-1] = (node, 1)
                return node.value
            elif child_index <= len(node.children):
                self.stack[-1] = (node, child_index + 1)
                self.stack.append((node.children[child_index - 1], 0))
            else:
                self.stack.pop()
        raise StopIteration

rt = ('a', [ ('b', [])
           , ('c', [ ('d', [])
                   , ('e', [])
                   , ('f', [])
                   , ('g', [])
                   ])
           , ('h', [ ('i', [])
                   ])
           ]
     )

if __name__ == '__main__':
    example = RoseTree(rt)

    print("Part a:")
    print(example[[]]) # 'a'
    print(example[[0]]) # 'b'
    print(example[[1]]) # 'c'
    print(example[[1,2]]) # 'f'

    print("\nPart b:")
    print([ x for x in example ]) # ['a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i']

    print("\nAdditional Test Cases:")
    
    # Test deep nesting
    print("\n1. Deep nested access:")
    print(f"Access [[1,0]]: {example[[1,0]]}")      # Should print 'd'
    print(f"Access [[2,0]]: {example[[2,0]]}")      # Should print 'i'
    
    # Test error handling
    print("\n2. Error handling:")
    try:
        print(example[[3]])  # Out of bounds
    except IndexError as e:
        print(f"Expected error: {e}")
        
    try:
        print(example[[1,4]])  # Out of bounds
    except IndexError as e:
        print(f"Expected error: {e}")

    # Test with different tree structure
    print("\n3. Testing different tree structure:")
    small_tree = RoseTree(('root', [
        ('child1', []),
        ('child2', [('grandchild', [])])
    ]))
    print(f"Small tree iteration: {[x for x in small_tree]}")  # Should print ['root', 'child1', 'child2', 'grandchild']
    
    # Test empty tree
    print("\n4. Testing minimal tree:")
    minimal_tree = RoseTree(('single', []))
    print(f"Minimal tree iteration: {[x for x in minimal_tree]}")  # Should print ['single']

