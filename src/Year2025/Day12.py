import os
from collections import namedtuple
Tree = namedtuple('Tree',['w','h','blocks','grid'])
Block = namedtuple('Block',['w','h','cells','index','n'])

def parse_tree(tree):
    fields = tree.split(" ")
    w,h = [int(d) for d in fields[0][:-1].split("x")]
    return Tree(w,h,{i:n for i,n in enumerate([int(n) for n in fields[1:]]) if n > 0},set())

def parse_block(index, block):
    w = max([len(line) for line in block])
    h = len(block)
    cells = set()
    for y,line in enumerate(block):
        for x,cell in enumerate(line):
            if cell == '.': continue
            cells.add((x,y))
    n = len(cells)
    final_block = Block(w,h,cells,index,n)
    return final_block

def print_block(block):
    for y in range(block.h):
        line = ""
        for x in range(block.w):
            line += '#' if (x,y) in block.cells else '.'
        print(line)

def print_tree(tree):
    for y in range(tree.h):
        line = ""
        for x in range(tree.w):
            line += '#' if (x,y) in tree.grid else '.'
        print(line)

def rotated_blocks(block):
    yield block
    for _ in range(3):
        block = rotate_cw(block)
        yield block

def rotate_cw(block):
    # shift to origin
    # (x,y) -> (-y,x)
    # shift back
    half = block.w // 2 # our blocks have odd sizes so it works out
    origin_cells = { (x-half, y-half) for x,y in block.cells }
    rotated_cells = { (-y, x) for x,y in origin_cells }
    back_cells = { (x+half, y+half) for x,y in rotated_cells }
    return Block(block.w,block.h,back_cells,block.index,block.n)

input_path = os.environ.get("INPUT_PATH", "input/2025/12.example.txt")
input = open(input_path).read().rstrip()
input_parts = input.split("\n\n")
blocks = [parse_block(i, b[1:]) for i,b in enumerate([block.split("\n") for block in input_parts[:-1]])]
trees = [parse_tree(tree) for tree in input_parts[-1].split("\n")]

good_trees = 0
processed_trees = 0
freq = 10000
for tree in trees:
    print(f"{good_trees}/{processed_trees} trees")
    i = 0
    grid = set()

    tree_space = tree.w * tree.h
    three_by_three_w = tree.w // 3
    three_by_three_h = tree.h // 3
    three_by_three_block_space = three_by_three_w * three_by_three_h
    block_count = 0
    needed_cells = 0
    for block_index, n in tree.blocks.items():
        block_count += n
        needed_cells += blocks[block_index].n * n


    # quick check: can the number of # fit in the grid? if not, break (BAD)
    if needed_cells > tree_space:
        processed_trees += 1
        continue

    # quick check: can the blocks fit without overlapping? if yes, break (GOOD)
    if block_count <= three_by_three_block_space:
        good_trees += 1
        processed_trees += 1
        continue

    # seed the DFS stack with first todo
    stack = [tree]

    found_good_tree = False
    while stack: # is not empty
        i += 1
        if i % freq == 0:
            print(f"{good_trees}/{processed_trees} trees, {len(stack)} TODOs, i={i//freq}0k")
        todo = stack.pop()

        # pick first block still to place
        found_block_index = None
        new_blocks = None
        for block_index, n in todo.blocks.items():
            if n > 0:
                # found the first one, we don't need to iterate any more
                found_block_index = block_index
                new_blocks = todo.blocks.copy()
                if n == 1:
                    del new_blocks[block_index]
                else:
                    new_blocks[block_index] -= 1
                break

        block = blocks[found_block_index]

        # all the variants
        for x0 in range(todo.w - block.w + 1):
            for y0 in range(todo.h - block.h + 1): # thankfully blocks are square so whether we
                                                   # use block.w or h doesn't matter for rotations
                for rotated_block in rotated_blocks(block):
                    collided = False
                    new_grid = todo.grid.copy()
                    for dx,dy in rotated_block.cells:
                        x = x0 + dx
                        y = y0 + dy
                        if (x,y) in todo.grid:
                            collided = True
                            break
                        else:
                            new_grid.add((x,y))
                    if not collided:
                        # we placed the block!
                        if not new_blocks:
                            # we found a solution!
                            found_good_tree = True
                            break
                        else:
                            new_todo = Tree(todo.w,todo.h,new_blocks,new_grid)
                            stack.append(new_todo)
                if found_good_tree:
                    break
            if found_good_tree:
                break
        if found_good_tree:
            break
    if found_good_tree:
        good_trees += 1
    processed_trees += 1

print()
print("Good trees:",good_trees)
