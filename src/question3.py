# CW2, QUESTION 3

class RoseTree:

# a. (5 marks)

    def __init__(self, tree):
        pass

    def __getitem__(self, xs):
        pass

# b. (5 marks)

    def __iter__(self):
        pass

    def __next__(self):
        pass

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
