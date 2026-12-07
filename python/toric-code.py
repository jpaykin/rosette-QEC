import stim
import numpy as np
import csv
import os


# 1. Experimental parameters - currently hardcoded for L=3 toric code
L = 3
n = 2 * L**2
shots = 1000

# 2. Construct the toric lattice

# we want L^2 vxs
#L^2 faces
#2L^2 edges - physical qubits 
# row is the horiz index
# col is the vert index 

# 0.  1.  2  
# 3.  4.  5
# 6.  7.  8 


def vertex(L, row, col):
    return row * L + col 


# Construct edges
# edges are represented as pairs of vertices (v1, v2) where v1 and v2 are the indices of the vertices connected by the edge.

#horix edges: (row, col) -> (row+1, col)
def horizontal_edge(L, row, col):
    return (vertex(L, row, col), #gets the vertex at (row, col)
            vertex(L, row, (col + 1) % L) #gets the vertex at (row, col+1)
            )

#vert edges: (row, col) -> (row, col+1)
def vertical_edge(L, row, col):
    return (vertex(L, row, col), #gets the vertex at (row, col)
            vertex(L, (row + 1) % L, col) #gets the vertex at (row+1, col)
            )

#toric_lattice constructs the toric lattice of size L, returning a list of edges (pairs of vertices) that represent the physical qubits in the code.
def toric_lattice(L):
    if L < 3:
        raise ValueError("L must be at least 3 for a toric code.")
    horiz = [horizontal_edge(L, r, c) for r in range(L) for c in range(L)]
    vert = [vertical_edge(L, r, c) for r in range(L) for c in range(L)]
    edges = horiz + vert
    edges = [tuple(sorted(edge)) for edge in edges]  # Ensure each edge is represented in a consistent order
    return edges


#***************************************************
#          Testing the toric lattice construction
#***************************************************
edges = toric_lattice(L)
print("Number of vxs:", L**2)
print("Number of edges:", len(edges))

for i, edge in enumerate(edges):
    print(f"Edge {i}: {edge}") 







# **************************************************
#          Vertex Stabilizer generation
# **************************************************


#vertex_stabilizer takes in a list of edges and a vx index and returns a pauli string representing the stab associated w that vx

def vertex_stabilizer(edges, vertex_index):
    P = stim.PauliString(len(edges)) #P is a pauli string of length equal to the number of edges, initialized to identity
  
    for i, edge in enumerate(edges): 
        if vertex_index in edge: #if the vertex is in the edge, apply X to that edge
            P[i] = 'X'
    return P


# ***************************************************
#          Face Stabilizer generation
# ***************************************************
def face_stabilizer(L, edges, face_row, face_col):
    P = stim.PauliString(len(edges))  # Initialize a Pauli string of length equal to the number of edges 
    top = horizontal_edge(L, face_row, face_col) #top edge of the face
    bottom = horizontal_edge(L, (face_row + 1) % L, face_col)
    left = vertical_edge(L, face_row, face_col)
    right = vertical_edge(L, face_row, (face_col + 1) % L) # right edge of the face

    face_boundary_edges = [top, bottom, left, right]

    for edge in face_boundary_edges:
        edge = tuple(sorted(edge))  # Ensure the edge is represented in a consistent order
        i = edges.index(edge)  # Find the index of the edge in the edges list
        P[i] = 'Z'  # Apply Z to the corresponding edge in the Pauli string
    return P

# ***************************************************
#          Constructing Stabilizers
# ***************************************************

vertex_stabilizers = [vertex_stabilizer(edges, v) for v in range(L**2)]
face_stabilizers = [face_stabilizer(L, edges, r, c) for r in range(L) for c in range(L)]
stabilizers = vertex_stabilizers + face_stabilizers

# ***********************************************************
#          Testing the stabilizers
# ***********************************************************

print ("\nVertex Stabilizers:")
for i, A in enumerate(vertex_stabilizers):
    print(f"A{i}: {A}")

print("\nFace Stabilizers:")
for i, B in enumerate(face_stabilizers):
    print(f"B{i}: {B}")


# ***************************************************
#          verify the stabs
# ***************************************************

#verify the number of stabilizers
assert len(vertex_stabilizers) == L**2, "Incorrect number of vertex stabilizers"
assert len(face_stabilizers) == L**2, "Incorrect number of face stabilizers"
assert len(stabilizers) == 2 * L**2, "Incorrect total number of stabilizers"
#verify width and weight of stabilizers
for S in stabilizers:
    assert len(S) == len(edges), "Stabilizer length does not match number of edges"
    assert S.weight == 4, "Stabilizer weight is not 4"

#pairwise commutation check
for S in stabilizers:
    for T in stabilizers:
        assert S.commutes(T), f"Stabilizers {S} and {T} do not commute"

print("\nAll stabilizers verified: correct number, weight, and commutation properties.")

#Random note: the plus at the beginning of the testing output is from .PauliString init. 


# 4. Construct the four logical Pauli generators
# $P \in N(S) \setminus S$
# edges: all edges in toric lattice
# pauli_type: 'X' or 'Z'
# loop_edges: list of edges that form a noncontractible loop on the torus
def loop_operator(edges, pauli_type, loop_edges):
    P = stim.PauliString(len(edges))
    for edge in loop_edges:
        edge = tuple(sorted(edge))  # Ensure the edge is represented in a consistent order
        i = edges.index(edge)  # Find the index of the edge in the edges list
        P[i] = pauli_type 
    return P # Apply the specified Pauli operator to the corresponding edge

#maintain same logical reps as sample-logical-weights.rkt
Z1 = loop_operator(edges, 'Z', [horizontal_edge(L, 0, c) for c in range(L)])  # horizontal loop at row 0
X1 = loop_operator(edges, 'X', [horizontal_edge(L, r, 0) for r in range(L)])  # vertical loop at col 0
Z2 = loop_operator(edges, 'Z', [vertical_edge(L, r, 0) for r in range(L)])  # vertical loop at col 0
X2 = loop_operator(edges, 'X', [vertical_edge(L, 0, c) for c in range(L)])  # horizontal loop at row 0


logical_generators = { "X1": X1,
                       "Z1": Z1,
                       "X2": X2,
                       "Z2": Z2 
}

# inspect logical generators
for name, P in logical_generators.items():
    print(f"{name}: {P}, weight: {P.weight}")

# verifying properties of logical operators

# Property 1: Logical operators commute with every stabilizer P \in N(S)

#what does logical_generators.values() return? It returns values in the logical_generators dictionary, which are the four logical Pauli operators (X1, Z1, X2, Z2). 

for P in logical_generators.values():
    for S in stabilizers:
        assert P.commutes(S), f"Logical operator {P} does not commute with stabilizer {S}"
print("\nAll logical operators commute with all stabilizers.")


# Property 2: Logical Pauli commutation relations

# this checks that XZ anticommute and XX, ZZ commute.
assert not X1.commutes(Z1), "X1 and Z1 should anticommute"
assert not X2.commutes(Z2), "X2 and Z2 should anticommute"
assert X1.commutes(X2), "X1 and X2 should commute"
assert Z1.commutes(Z2), "Z1 and Z2 should commute"
assert X1.commutes(Z2), "X1 and Z2 should commute"
assert X2.commutes(Z1), "X2 and Z1 should commute"
print("Logical Pauli commutation relations verified.")


# Property 3: Verify the weight
for P in logical_generators.values():
    assert len(P) == n, f"Logical operator {P} does not have the correct length"
    assert P.weight == L, f"Logical operator {P} does not have the correct weight"
print("Logical operator lengths and weights verified.")



# 6. Construct all 15 nontrivial logical classes

# I is the only wo a pauliString rep
logical_qubit_1 = {
    "I": stim.PauliString(n),  # Identity operator
    "X": X1,
    "Y":X1 * Z1,
    "Z": Z1
} 


logical_qubit_2 = {
    "I": stim.PauliString(n),  # Identity operator
    "X": X2,
    "Y": X2 * Z2,
    "Z": Z2
} 

logical_classes = {}
for a, P in logical_qubit_1.items():
    for b, Q in logical_qubit_2.items():
        #check for II -> we want to exclude II
        if a == "I" and b == "I":
            continue
        rep = P * Q  # Combine the two logical operators
        rep.sign = 1  
        logical_classes[a + b] = rep

# verfy the logical classes
print("\nNontrivial Logical Classes:")

for label, P in logical_classes.items():
    print(f"{label}: {P}, weight: {P.weight}")
    assert "II" not in logical_classes, "Logical class 'II' should not be included"
    for name, P in logical_classes.items():
      assert len(P)== n, f"Logical class {name} does not have the correct length"

    for S in stabilizers:
        assert P.commutes(S), f"Logical class {name} does not commute with stabilizer {S}"

    assert any(not P.commutes(Q) for Q in logical_generators.values()), f"Logical class {name} should not commute with all logical generators" 

    assert L <= P.weight <= n, "Logical class weight should be between L and 2L"
print("\nAll logical classes verified: correct length, commutation properties, and weight range.")

# 7. Implement uniform stabilizer sampling

# - implement unifrom stabbilizer sampling. 
# 1. want to sample from entire stab group, every element of S can be represented as a product of the generators.
def sample_stabilizers(stabilizers, n):
    S = stim.PauliString(n)  # Start with the identity operator
    for G in stabilizers:
        if np.random.randint(0,2)== 1:  # Randomly decide whether to include this generator
            S *= G  # Multiply by the generator
    return S

# **********************************
#         Testing stabilizer sampling
# **********************************
print("\nTesting stabilizer sampling:")
for i in range(10):
    S = sample_stabilizers(stabilizers, n)
    print(f"Sampled stabilizer {i+1}: {S}, weight: {S.weight}") #i+1 to make it 1-indexed for display



for i in range(100):
    S = sample_stabilizers(stabilizers, n)

    assert len(S) == n

    for G in stabilizers:
        assert S.commutes(G)

    for P in logical_generators.values():
        assert S.commutes(P)

print("Sampled stabilizer properties verified.")



  # - Implement uniform logical class selection
samples = []
logical_class_labels = list(logical_classes.keys())

for i in range(shots):
    selected_class_label = np.random.choice(logical_class_labels)
    representative = logical_classes[selected_class_label]
    S = sample_stabilizers(stabilizers, n)
    P = S * representative
    P.sign = 1  # Ensure the sign is positive
    w = P.weight
    assert L <= w <= n, f"Sampled logical error weight {w} is out of bounds"
    samples.append((selected_class_label, w))

print("\nSampled logical errors:")
for sample in samples[:10]:  # Display the first 10 samples
    print(sample)
    
weights = [sample[1] for sample in samples]

print("\nExperiment Summary:")
print("Number of samples:", len(samples))
print("Minimum observed weight:", min(weights))
print("Maximum observed weight:", max(weights))
print("Mean observed weight:", np.mean(weights))
print("Expected mean weight:", 3/4 * n)


# 9. Export results to CSV

os.makedirs("Results", exist_ok=True)
output_file = f"Results/stim-toric-L{L}-all15-N{shots}.csv"
with open(output_file, "w", newline="") as out:
    writer = csv.writer(out)
    writer.writerow(["sample", "class", "weight"])
    for i, (label, weight) in enumerate(samples, start=1):
        writer.writerow([i, label, weight])
print(f"\nResults exported to {output_file}")

# 10. Compare Stim and Rosette distributions

