# CW2, QUESTION 3

class RoseTree:

# a. (5 marks)

    def __init__(self, tree):
        self.value = tree[0]
        self.children = [RoseTree(child) for child in tree[1]]

    def __getitem__(self, xs):
        node = self
        try:
            for index in xs:
                node = node.children[index]
            return node.value
        except IndexError:
            raise IndexError("index out of bounds")

# b. (5 marks)

    def __iter__(self):
        self.stack = [(self, 0)]
        return self

    def __next__(self):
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
    print(example[[]])
    print(example[[0]])
    print(example[[1]])
    print(example[[1,2]])

    print("\nPart b:")
    print([ x for x in example ])

    # Provide further testing output and examples below.
