
import stim
import numpy as np

################################
# 1. Experimental Parameters   #
################################

L = 3
n = 2 * L**2 # number of qubits in the L=3 toric code
shots = 1000


################################
# 2. Toric Lattice Geometry    #
################################

def vertex(L, row, col):
    return row * L + col


def horizontal_edge(L, row, col):
    return (
        vertex(L, row, col),
        vertex(L, row, (col + 1) % L)
    )


def vertical_edge(L, row, col):
    return (
        vertex(L, row, col),
        vertex(L, (row + 1) % L, col)
    )


def toric_lattice(L):
    if L < 3:
        raise ValueError("L must be at least 3 for a toric code.")

    horiz = [
        horizontal_edge(L, r, c)
        for r in range(L)
        for c in range(L)
    ]

    vert = [
        vertical_edge(L, r, c)
        for r in range(L)
        for c in range(L)
    ]

    edges = horiz + vert
    edges = [tuple(sorted(edge)) for edge in edges]

    return edges


edges = toric_lattice(L)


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



################################
# Constructing Stabilizers     #
################################

vertex_stabilizers = [
    vertex_stabilizer(edges, v)
    for v in range(L**2)
]

face_stabilizers = [
    face_stabilizer(L, edges, r, c)
    for r in range(L)
    for c in range(L)
]

stabilizers = vertex_stabilizers + face_stabilizers


################################
# Verifying Stabilizers        #
################################

# Verify the number of stabilizers.

assert len(vertex_stabilizers) == L**2
assert len(face_stabilizers) == L**2
assert len(stabilizers) == 2 * L**2

# Verify the length and weight of each stabilizer.

for S in stabilizers:
    assert len(S) == n
    assert S.weight == 4

# Verify pairwise commutation.

for S in stabilizers:
    for T in stabilizers:
        assert S.commutes(T)

print("All stabilizer verification tests passed.")


def loop_operator(edges, pauli_type, loop_edges):
    P = stim.PauliString(len(edges))

    for edge in loop_edges:
        edge = tuple(sorted(edge))
        i = edges.index(edge)
        P[i] = pauli_type

    return P


Z1 = loop_operator(
    edges, 'Z',
    [horizontal_edge(L, 0, c) for c in range(L)]
)

X1 = loop_operator(
    edges, 'X',
    [horizontal_edge(L, r, 0) for r in range(L)]
)

Z2 = loop_operator(
    edges, 'Z',
    [vertical_edge(L, r, 0) for r in range(L)]
)

X2 = loop_operator(
    edges, 'X',
    [vertical_edge(L, 0, c) for c in range(L)]
)

logical_generators = {
    "X1": X1,
    "Z1": Z1,
    "X2": X2,
    "Z2": Z2
}

################################
# Verifying Logical Operators  #
################################

# Property 1: Logical operators commute
# with every stabilizer.

for P in logical_generators.values():
    for S in stabilizers:
        assert P.commutes(S)

# Property 2: Logical Pauli commutation relations.

assert not X1.commutes(Z1)
assert not X2.commutes(Z2)

assert X1.commutes(X2)
assert Z1.commutes(Z2)
assert X1.commutes(Z2)
assert X2.commutes(Z1)

# Property 3: Verify the length and weight
# of each logical operator.

for P in logical_generators.values():
    assert len(P) == n
    assert P.weight == L

print("All logical operator verification tests passed.")






################################
# 3. Circuit Construction      #
################################

# Initialize the Stim circuit.

# Allocate data qubits - n = 2L^2
data_qubits = list(range(n))

# Allocate stabilizer measurement ancillas.
vertex_ancillas = list(range(n, n + L**2))
face_ancillas = list(range(n + L**2, n + 2 * L**2))

# Allocate logical reference qubits.
ref_qubits = list(range(n+2*L**2, n + 2*L**2+2))
total_qubits = 2*n + 2 


# Prepare the initial encoded quantum state.
# init quantum circuit
circuit = stim.Circuit()
circuit.append("R", range(total_qubits))
print(circuit)
print("Number of qubits:", circuit.num_qubits) 
#\psi_0\rangle=|0\rangle^{\otimes 38}

def extend_operator(P):
    return P + stim.PauliString(total_qubits - n)

initial_stabilizers = []
for S in stabilizers:
    extended_S = extend_operator(S)
    initial_stabilizers.append(extended_S)


# construct the logical bell stabs
XX1 = extend_operator(X1)
XX1[ref_qubits[0]] = "X"

ZZ1 = extend_operator(Z1)
ZZ1[ref_qubits[0]]="Z"

XX2 = extend_operator(X2)
XX2[ref_qubits[1]] = "X"

ZZ2 = extend_operator(Z2)
ZZ2[ref_qubits[1]] = "Z"
logical_bell_stabilizers = [XX1, ZZ1, XX2, ZZ2]
initial_stabilizers.extend(logical_bell_stabilizers)

#Ancilla init stabs
ancilla_stabilizers = [] 
for ancilla in vertex_ancillas + face_ancillas:
    P = stim.PauliString(total_qubits)
    P[ancilla] = "Z" #TODO: makes sure qubit is in 0 basis?
    ancilla_stabilizers.append(P)
initial_stabilizers.extend(ancilla_stabilizers)


# verify init stabs
assert len(initial_stabilizers) == total_qubits + 2 #TODO: plus 2 here? or is this already accounted for with the ref qubits
for S in initial_stabilizers:
    assert len(S) == total_qubits
#TODO: checking commuting stabilizers    
for S in initial_stabilizers:
    for T in initial_stabilizers:
        assert S.commutes(T) 
print("Stabilizer verification complete")

# Verify the logical Bell stabilizers.

for P in logical_bell_stabilizers:
    print(P)

assert len(logical_bell_stabilizers) == 4

assert len(set(str(P) for P in logical_bell_stabilizers)) == 4


# Verify the total number of distinct stabilizers.
print("Total stabilizers:", len(initial_stabilizers))

print("Distinct stabilizers:",
      len(set(str(P) for P in initial_stabilizers)))

print("Total qubits:", total_qubits)
#contruct state preparation matrix
# tableau from inint stabilizers
tableau = stim.Tableau.from_stabilizers(initial_stabilizers, allow_redundant=True) #TODO: allow_redundant?
#state prep circuit
preparation_circuit = tableau.to_circuit()
# append the prep operations
circuit += preparation_circuit
print(circuit)

#TODO: verify state preparation circuit
simulator = stim.TableauSimulator()
simulator.do(circuit)

#verification of prepped state
for S in initial_stabilizers:
    assert simulator.peek_observable_expectation(S) == 1
print("Initial encoded state is verified")






################################
# 4. Stabilizer Measurements   #
################################

# Construct X-type vertex stabilizer measurements.
def measure_x_stabilizer(circuit, stabilizer, ancilla):
    circuit.append("R", [ancilla])
    circuit.append("H", [ancilla])
    for q in range(len(stabilizer)):
        if stabilizer[q] != 0:
            circuit.append("CX", [ancilla, q]) 
    circuit.append("H", [ancilla])
    circuit.append("M", [ancilla]) 

#testing vertex stabilizer
test_circuit = circuit.copy()
measure_x_stabilizer(test_circuit,  vertex_stabilizers[0],vertex_ancillas[0])
sampler = test_circuit.compile_sampler()
measurements = sampler.sample(shots=10)
print("1st vertex stabilizer measurement:")
print(measurements)
assert np.all(measurements == 0)
print("1st vertext measurement test past")


# Construct Z-type face stabilizer measurements.
def measure_z_stabilizer(circuit, stabilizer, ancilla):
    circuit.append("R", [ancilla])
    for q in range(len(stabilizer)):
        if stabilizer[q] != 0:
            circuit.append("CX", [q,ancilla])
    circuit.append("M", [ancilla])

#contructing the stabilizer measurement circuit
stabilizer_measurement_circuit = stim.Circuit()
for S, ancilla in zip(vertex_stabilizers, vertex_ancillas):
    measure_x_stabilizer(stabilizer_measurement_circuit, S, ancilla)
for S, ancilla in zip(face_stabilizers, face_ancillas):
    measure_z_stabilizer(stabilizer_measurement_circuit, S, ancilla)

assert stabilizer_measurement_circuit.num_measurements == 2*L**2



# stabilizer_measurement_circuit : stim.Circuit
#     Contains the quantum instructions necessary to
#     measure all vertex and face stabilizers.
# 18 operations in total:
#     Measurements 0 - 8:
#         X-type vertex stabilizers.
#
#     Measurements 9 - 17:
#         Z-type face stabilizers.

# test_circuit : stim.Circuit
#     A newly constructed circuit containing both
#     state preparation and stabilizer measurements.


test_circuit = circuit + stabilizer_measurement_circuit

# compile_sampler() creates a compiled sampler that
# can efficiently generate measurement outcomes from
# the supplied quantum circuit.
sampler = test_circuit.compile_sampler()

# generates measurement outcomes for 10 executions of the quantum circuit.
# Each shot conceptually represents:
#
#     1. Prepare the initial quantum state.
#     2. Execute the stabilizer measurement circuit.
#     3. Record all 18 stabilizer measurement outcomes.
measurements = sampler.sample(shots=10) 

# An error-free stabilizer measurement is an idealized parity check in quantum error correction where the extraction and readout of a stabilizer's eigenvalue (+1 or −1) occur with zero faults in the ancilla qubits, entangling gates, or measurement apparatus.
print("Error-free stabilizer measurements")


# astype(int) constructs an integer representation
# of the Boolean measurement array.
#
# Conversion:
#
#     False --> 0
#     True  --> 1
print(measurements.astype(int))

# (number_of_shots, number_of_measurements)
assert measurements.shape == (10, 2 * L**2)

#This checks that every eigenvalue is +1
assert np.all(measurements == 0)


print("All error-free stabilizer measurements passed.")

# verifying that the code can detect physical pauli errors
#i want to introduce a know phys pauli error on data qubit 0 and check that the code dtects
test_circuit = circuit.copy()
test_circuit.append("Z", [0])
#add the stab measurement circuit
test_circuit += stabilizer_measurement_circuit
sampler = test_circuit.compile_sampler()
measurements = sampler.sample(shots = 10)
print("Syndrome after Z error on qubit 0:")
print(measurements.astype(int))
expected_syndrome = np.zeros(2*L**2, dtype=int)
expected_syndrome[0] = 1
expected_syndrome[1] = 1
print("The expected syndrome is:")
print(expected_syndrome)

#verify measrement results
assert measurements.shape == (10, 2*L**2)
assert np.all(measurements == expected_syndrome)
print("Single-qubit Z error detection passed.")

# verify detection of x error
test_circuit = circuit.copy()
test_circuit.append("X",[0])
test_circuit += stabilizer_measurement_circuit
sampler = test_circuit.compile_sampler()
measurements = sampler.sample(shots = 10)
print("Syndrome after X error on qubit 0:")
print(measurements.astype(int))
expected_syndrome = np.zeros(2*L**2, dtype=int)
face_offset = L**2
expected_syndrome[face_offset] = 1
expected_syndrome[face_offset + (L - 1) * L] = 1
print("Expected outcome")
print(expected_syndrome)
assert np.all(measurements == expected_syndrome)
print("Single-qubit X error detection passed")


#Y error detection
test_circuit = circuit.copy()
test_circuit.append("Y", [0])
test_circuit += stabilizer_measurement_circuit
sampler = test_circuit.compile_sampler()
measurements = sampler.sample(shots = 10)
print("Syndrome after Y error on qubit 0:")
print(measurements.astype(int))
expected_syndrome = np.zeros(2*L**2, dtype=int)
expected_syndrome[0]=1
expected_syndrome[1] = 1
face_offset = L**2
expected_syndrome[face_offset] = 1
expected_syndrome[face_offset + (L - 1) * L] = 1
print("expected syndrome:")
print(expected_syndrome)
assert measurements.shape == (10, 2 * L**2)
assert np.all(measurements == expected_syndrome)
print("Single qubit Y error detection passed.")

def expected_single_qubit_syndrome(L, edges, q, error):
    syndrome = np.zeros(2*L**2, dtype = int)
    face_offset = L**2
    v1,v2 = edges[q]
    if error in ("Z","Y"):
        syndrome[v1] = 1
        syndrome[v2] = 1
    if error in ("X", "Y"):
        if q < L**2:
            row,col = divmod(q, L)
            f1 = row * L + col
            f2 = ((row - 1) % L) * L + col

        else: 
            row, col = divmod(q - L**2, L)
            f1 = row * L + col
            f2 = row * L + ((col - 1) % L)

        syndrome[face_offset + f1] = 1
        syndrome[face_offset + f2] = 1
    return syndrome

pauli_errors = ["X", "Y", "Z"]
tests_passed = 0
for q in data_qubits:
    for error in pauli_errors:
        test_circuit = circuit.copy()
        test_circuit.append(error, [q])
        sampler = test_circuit.compile_sampler()
        test_circuit += stabilizer_measurement_circuit
        assert test_circuit.num_measurements == 2 * L**2
        sampler = test_circuit.compile_sampler()
        measurements = sampler.sample(shots=10)
        expected_syndrome = expected_single_qubit_syndrome(L, edges, q, error)




        # q : int
        # Physical data qubit currently being tested.
        print("Qubit:", q)

        # error : str
        # Physical Pauli error currently being tested.
        print("Error:", error)

        # Number of measurement operations in the test circuit.
        print("Circuit measurements:", test_circuit.num_measurements)

        # Actual dimensions of the returned measurement array.
        print("Actual shape:", measurements.shape)

        # Expected dimensions: (number of shots, number of checks).
        print("Expected shape:", (10, 2 * L**2))

        assert measurements.shape == (10,2*L**2)
        assert np.all(measurements == expected_syndrome), f"Syndrome verification failed for {error}" f"on qubit {q}"

        tests_passed += 1
        print(f"{error} error on qubit {q}: passed")


########################################################
# 4.7 Complete Stabilizer Verification
########################################################

# All 3n single-qubit Pauli cases must have passed.
assert tests_passed == 3 * n
print(f"All {tests_passed} single-qubit error tests passed.")

# References for Sections 4–7: Stim Python API (Circuit.append,
# compile_sampler, CompiledMeasurementSampler.sample, PauliString).
# https://github.com/quantumlib/Stim/wiki/Stim-v1.13-Python-API-Reference
# Stim gate reference (R, H, CX, M, HERALDED_PAULI_CHANNEL_1):
# https://github.com/quantumlib/Stim/blob/main/doc/gates.md


def append_physical_error(target_circuit, error, n):
    """Append a phase-free Pauli error to data qubits only.

    target_circuit: stim.Circuit (modified in place).
    error: stim.PauliString of length n; n: int.
    Returns None.
    """
    assert len(error) == n
    # gate_names: tuple[str, ...]; Stim's Pauli indices are I=0,X=1,Y=2,Z=3.
    gate_names = ("I", "X", "Y", "Z")
    for q in range(n):  # q: int, physical qubit index.
        pauli_index = error[q]  # int in {0,1,2,3}.
        if pauli_index != 0:
            target_circuit.append(gate_names[pauli_index], [q])


def extract_syndrome(error, state_preparation, measurement_circuit, n,
                     num_shots=10):
    """Return bool ndarray (num_shots, number of stabilizer checks).

    error: stim.PauliString; state_preparation, measurement_circuit:
    stim.Circuit; n, num_shots: int. Error is fixed across shots.
    """
    test_circuit = state_preparation.copy()  # stim.Circuit, preserves original.
    append_physical_error(test_circuit, error, n)
    test_circuit += measurement_circuit
    sampler = test_circuit.compile_sampler()  # stim.CompiledMeasurementSampler.
    measurements = sampler.sample(shots=num_shots)  # bool ndarray.
    assert measurements.shape == (num_shots, measurement_circuit.num_measurements)
    return measurements


def has_trivial_syndrome(measurements):
    """bool ndarray (shots, checks) -> bool ndarray (shots,)."""
    # axis=1 tests all check bits in each shot separately.
    return np.all(measurements == 0, axis=1)


# Verify that zero syndrome alone cannot distinguish S from N(S) \\ S.
# cases: list[tuple[str, stim.PauliString, bool]].
identity_error = stim.PauliString(n)
physical_error = stim.PauliString(n)
physical_error[0] = "X"
for name, error, expected in [
    ("Identity", identity_error, True),
    ("Physical X0", physical_error, False),
    ("Vertex A0", vertex_stabilizers[0], True),
    ("Logical X1", X1, True),
]:
    measurements = extract_syndrome(error, circuit, stabilizer_measurement_circuit, n)
    assert np.all(has_trivial_syndrome(measurements) == expected), name
print("All normalizer membership tests passed.")


################################
# 5. Logical Measurements      #
################################

# logical_ancilla: int, reuse qubit 18 (L=3); reset before each check.
logical_ancilla = vertex_ancillas[0]
# logical_measurement_circuit: stim.Circuit; measures XX1, ZZ1, XX2, ZZ2.
logical_measurement_circuit = stim.Circuit()

# P: stim.PauliString of length total_qubits; ensure valid pure X/Z checks.
for P, pauli_index in zip(logical_bell_stabilizers, (1, 3, 1, 3)):
    assert len(P) == total_qubits and P.sign == 1
    assert P[logical_ancilla] == 0
    assert all(P[q] in (0, pauli_index) for q in range(total_qubits))

# Measure joint logical/reference correlations, not bare logical observables.
measure_x_stabilizer(logical_measurement_circuit, XX1, logical_ancilla)
measure_z_stabilizer(logical_measurement_circuit, ZZ1, logical_ancilla)
measure_x_stabilizer(logical_measurement_circuit, XX2, logical_ancilla)
measure_z_stabilizer(logical_measurement_circuit, ZZ2, logical_ancilla)
assert logical_measurement_circuit.num_measurements == 4

# complete_measurement_circuit: stim.Circuit; n syndrome bits then 4 Bell bits.
complete_measurement_circuit = stabilizer_measurement_circuit + logical_measurement_circuit
assert complete_measurement_circuit.num_measurements == n + 4

# Error-free Bell measurements must all return +1 (bit 0).
measurements = (circuit + logical_measurement_circuit).compile_sampler().sample(shots=10)
assert measurements.shape == (10, 4)
assert np.all(measurements == 0)
print("Error-free logical Bell measurements passed.")


################################
# 6. Circuit Verification      #
################################

# bell_bits: dict[str, tuple[int,int]]; order is (XX, ZZ).
# A logical X flips ZZ; Z flips XX; Y flips both.
bell_bits = {"I": (0, 0), "X": (0, 1), "Y": (1, 1), "Z": (1, 0)}


def verify_combined_measurements(error, expected_syndrome, expected_logical):
    """Check a fixed physical error against expected syndrome and Bell bits.

    error: stim.PauliString (n); expected_syndrome: array-like (n,);
    expected_logical: array-like (4,). Returns None.
    """
    test_circuit = circuit.copy()  # stim.Circuit, no prior error.
    append_physical_error(test_circuit, error, n)
    test_circuit += complete_measurement_circuit
    # measurements: bool ndarray (10, n+4); sample the finished circuit.
    measurements = test_circuit.compile_sampler().sample(shots=10)
    assert measurements.shape == (10, n + 4)
    # Compare each row independently against the two expected vectors.
    assert np.all(measurements[:, :n] == expected_syndrome), str(error)
    assert np.all(measurements[:, n:] == expected_logical), str(error)


# logical_ops_1/2: dict[str, stim.PauliString]; length n per operator.
# These products are used ONLY for deterministic tests, not random sampling.
logical_ops_1 = {"I": stim.PauliString(n), "X": X1, "Y": X1 * Z1, "Z": Z1}
logical_ops_2 = {"I": stim.PauliString(n), "X": X2, "Y": X2 * Z2, "Z": Z2}
zero_syndrome = np.zeros(n, dtype=bool)  # ndarray (n,).

# Verify all 16 logical classes, including II, with and without a stabilizer.
# This also checks that the Bell measurements preserve syndrome information.
for a in logical_ops_1:  # a, b: str, logical Pauli labels.
    for b in logical_ops_2:
        error = logical_ops_1[a] * logical_ops_2[b]  # stim.PauliString (n).
        expected_logical = bell_bits[a] + bell_bits[b]  # tuple[int,...], length 4.
        verify_combined_measurements(error, zero_syndrome, expected_logical)
        verify_combined_measurements(error * vertex_stabilizers[0],
                                     zero_syndrome, expected_logical)

# All individual stabilizer generators must produce zero syndrome and Bell bits.
for S in stabilizers:
    verify_combined_measurements(S, zero_syndrome, (0, 0, 0, 0))

# A detectable X0 error may have nonzero Bell bits, but must be rejected.
# X0 anticommutes with ZZ1 only, and violates faces B0 and B_(L-1)*L.
verify_combined_measurements(physical_error,
                             expected_single_qubit_syndrome(L, edges, 0, "X"),
                             (0, 1, 0, 0))
print("Combined circuit verification passed (16 classes, stabilizers, X0).")


################################
# 7. Physical Error Sampling   #
################################

# HERALDED_PAULI_CHANNEL_1(pi, px, py, pz) records one flag per target.
# A flag uniquely identifies the error when only one nonidentity probability
# is nonzero. Two independent fair X/Z channels give uniform I,X,Y,Z.
# See Stim gate reference above; sample the circuit, not an approximate DEM.

# physical_error_circuit: stim.Circuit; n X flags followed by n Z flags.
physical_error_circuit = stim.Circuit()
physical_error_circuit.append("HERALDED_PAULI_CHANNEL_1", data_qubits,
                              [0, 0.5, 0, 0])
physical_error_circuit.append("HERALDED_PAULI_CHANNEL_1", data_qubits,
                              [0, 0, 0, 0.5])
assert physical_error_circuit.num_measurements == 2 * n

# sampling_circuit: stim.Circuit; each shot independently prepares the state,
# applies a uniform random physical Pauli, then measures checks and Bell bits.
sampling_circuit = circuit + physical_error_circuit + complete_measurement_circuit
assert sampling_circuit.num_measurements == 3 * n + 4


def split_measurements(records, n):
    """Split bool ndarray (batch, 3*n+4) into four column views.

    Returns X flags (batch,n), Z flags (batch,n), syndrome (batch,n),
    logical Bell bits (batch,4), in measurement order.
    """
    assert records.ndim == 2 and records.shape[1] == 3 * n + 4
    return (records[:, :n], records[:, n:2*n],
            records[:, 2*n:3*n], records[:, 3*n:])


def physical_weights(x_flags, z_flags):
    """bool ndarrays (batch,n) -> integer ndarray (batch,).

    Count each qubit once: X or Z or both (Y) is nonidentity.
    https://numpy.org/doc/stable/reference/generated/numpy.logical_or.html
    https://numpy.org/doc/stable/reference/generated/numpy.count_nonzero.html
    """
    assert x_flags.shape == z_flags.shape
    return np.count_nonzero(np.logical_or(x_flags, z_flags), axis=1)


################################
# 8. Logical Error Classification #
################################


def logical_error_mask(syndromes, logical_bits):
    """bool arrays (batch,n), (batch,4) -> bool array (batch,).

    Accept E in N(S) but outside S, with global phase ignored.
    https://numpy.org/doc/stable/reference/generated/numpy.all.html
    https://numpy.org/doc/stable/reference/generated/numpy.any.html
    """
    assert syndromes.ndim == logical_bits.ndim == 2
    assert logical_bits.shape == (syndromes.shape[0], 4)
    # normalizer: bool ndarray (batch,); every stabilizer bit must be 0.
    normalizer = has_trivial_syndrome(syndromes)
    # nontrivial: bool ndarray (batch,); at least one Bell bit must be 1.
    nontrivial = np.any(logical_bits, axis=1)
    return normalizer & nontrivial


# bell_labels: dict[tuple[int,int], str]; inverse mapping of bell_bits.
bell_labels = {bits: label for label, bits in bell_bits.items()}


def decode_logical_class(bits):
    """Array-like (4,) -> str, e.g. [0,1,1,0] -> 'XZ'.

    Call for zero-syndrome errors only to interpret a logical Pauli class.
    """
    assert len(bits) == 4
    # first, second: tuple[int,int], XX/ZZ outcomes for each Bell pair.
    first = tuple(int(bit) for bit in bits[:2])
    second = tuple(int(bit) for bit in bits[2:])
    return bell_labels[first] + bell_labels[second]


################################
# 9. Logical Weight Experiment #
################################

# Rosette experiment: sample-logical-weights-all.rkt, Sections 3–5.
# Rosette chooses a uniform stabilizer and one of 15 nontrivial logical classes.
# This implementation instead uses rejection sampling of uniform physical
# Paulis; all accepted phase-free Paulis have equal probability.
# For [[n,2,L]], |S|=2^(n-2), and acceptance probability is 15/2^(n+2).

# batch_size, sampling_seed, max_candidates: int; adjustable experiment settings.
batch_size = 250_000
sampling_seed = 2026
max_candidates = 150_000_000  # Budget protects against exponential rejection cost.


def run_logical_weight_experiment(num_samples, batch_size, seed, max_candidates):
    """Return (rows, candidates), where rows is list[tuple[int,str,int]]
    of (sample, logical class, physical weight); candidates is int.
    All arguments are ints; num_samples counts ACCEPTED errors, not raw shots.
    """
    if min(num_samples, batch_size, max_candidates) <= 0:
        raise ValueError("Sample count, batch size and candidate cap must be positive.")
    acceptance_probability = 15 / 2**(n + 2)  # float, ideal toric code.
    expected_candidates = num_samples / acceptance_probability  # float.
    if expected_candidates > max_candidates:
        raise ValueError("Expected candidates exceed cap; reduce L/shots or raise the cap.")
    print(f"Expected candidate shots: {expected_candidates:,.0f}")

    # sampler: stim.CompiledMeasurementSampler, reused for all random batches.
    sampler = sampling_circuit.compile_sampler(seed=seed)
    rows = []  # list[tuple[int,str,int]], grows to num_samples.
    candidates = 0  # int, total raw shots generated (includes final batch tail).
    while len(rows) < num_samples and candidates < max_candidates:
        current_batch = min(batch_size, max_candidates - candidates)  # int.
        records = sampler.sample(shots=current_batch)  # bool ndarray (batch,3*n+4).
        candidates += current_batch
        x_flags, z_flags, syndromes, logical_bits = split_measurements(records, n)
        accepted = logical_error_mask(syndromes, logical_bits)  # bool ndarray (batch,).
        # Use the same mask for both flags and Bell bits to preserve shot alignment.
        weights = physical_weights(x_flags[accepted], z_flags[accepted])  # int (accepted,).
        accepted_bits = logical_bits[accepted]  # bool ndarray (accepted,4).

        # Keep the first requested number of accepted shots, in original shot order.
        remaining = num_samples - len(rows)  # int.
        for bits, weight in zip(accepted_bits[:remaining], weights[:remaining]):
            label = decode_logical_class(bits)  # str, e.g. 'XZ'.
            rows.append((len(rows) + 1, label, int(weight)))
        if candidates % (batch_size * 20) == 0 or len(rows) == num_samples:
            print(f"Candidates: {candidates:,}; accepted: {len(rows):,}/{num_samples:,}")

    if len(rows) != num_samples:
        raise RuntimeError(f"Candidate cap reached: accepted {len(rows)}/{num_samples}.")
    return rows, candidates


################################
# 10. Experimental Verification #
################################

# Verify stochastic flag/measurement alignment against independent geometric
# syndromes. This algebra is used for TESTS ONLY, never to accept samples.
def verify_random_sampling():
    """Test random X/Z flags, syndrome bits and Bell bits on a small batch."""
    # Test flag semantics directly on an ordinary Bell pair.
    probe = stim.Circuit("H 0\nCX 0 1")  # stim.Circuit, two-qubit Phi+.
    probe.append("HERALDED_PAULI_CHANNEL_1", [0], [0, 0.5, 0, 0])
    probe.append("HERALDED_PAULI_CHANNEL_1", [0], [0, 0, 0, 0.5])
    probe.append("MXX", [0, 1])
    probe.append("MZZ", [0, 1])
    probe_records = probe.compile_sampler(seed=123).sample(shots=4096)  # bool (4096,4).
    assert probe_records.shape == (4096, 4)
    # X flag must equal ZZ bit; Z flag must equal XX bit on the same shot.
    assert np.array_equal(probe_records[:, 0], probe_records[:, 3])
    assert np.array_equal(probe_records[:, 1], probe_records[:, 2])
    # All four physical outcomes should occur (statistical smoke test).
    assert len(np.unique(probe_records[:, :2], axis=0)) == 4

    records = sampling_circuit.compile_sampler(seed=124).sample(shots=4096)
    x_flags, z_flags, syndromes, logical_bits = split_measurements(records, n)
    # expected_syndromes: bool ndarray (4096,n), calculated by XOR superposition
    # of the geometry-derived single-qubit syndromes from Section 4.6.
    expected_syndromes = np.zeros_like(syndromes)
    for q in data_qubits:
        sx = expected_single_qubit_syndrome(L, edges, q, "X").astype(bool)
        sz = expected_single_qubit_syndrome(L, edges, q, "Z").astype(bool)
        # (4096,1) & (n,) broadcasts to (4096,n); XOR accumulates parity.
        expected_syndromes ^= x_flags[:, q, None] & sx
        expected_syndromes ^= z_flags[:, q, None] & sz
    assert np.array_equal(syndromes, expected_syndromes)

    # Logical supports: list[int] each; derived from the row-major geometry.
    x1_support = [r * L for r in range(L)]
    z1_support = list(range(L))
    x2_support = list(range(L**2, L**2 + L))
    z2_support = [L**2 + r * L for r in range(L)]
    # expected_logical: bool ndarray (4096,4); parity of anticommuting components.
    expected_logical = np.column_stack((
        np.logical_xor.reduce(z_flags[:, x1_support], axis=1),
        np.logical_xor.reduce(x_flags[:, z1_support], axis=1),
        np.logical_xor.reduce(z_flags[:, x2_support], axis=1),
        np.logical_xor.reduce(x_flags[:, z2_support], axis=1),
    ))
    assert np.array_equal(logical_bits, expected_logical)

    # All four I/X/Y/Z outcomes, including Y counted as weight 1.
    assert np.array_equal(physical_weights(
        np.array([[0], [1], [1], [0]], dtype=bool),
        np.array([[0], [0], [1], [1]], dtype=bool)), [0, 1, 1, 1])
    # Explicitly test the acceptance filter: identity/stabilizer, detectable,
    # and nontrivial logical. The detectable case has nonzero Bell bits too.
    assert np.array_equal(logical_error_mask(
        np.array([[0, 0], [1, 0], [0, 0]], dtype=bool),
        np.array([[0, 0, 0, 0], [0, 1, 0, 0], [0, 1, 0, 0]], dtype=bool)),
        [False, False, True])
    print("Random error flags, syndrome, logical bits and weight tests passed.")


def verify_experiment(rows, num_samples):
    """rows: list[tuple[int,str,int]]; num_samples: int. Check result invariants."""
    assert len(rows) == num_samples
    for i, (sample, label, weight) in enumerate(rows, start=1):
        assert sample == i
        assert len(label) == 2 and all(p in "IXYZ" for p in label) and label != "II"
        assert L <= weight <= n  # Toric code distance d=L.
    print("All accepted logical error records passed verification.")


################################
# 11. Export Results           #
################################

# Standard-library documentation: https://docs.python.org/3/library/csv.html
# https://docs.python.org/3/library/pathlib.html
import csv
from pathlib import Path
from collections import Counter


def export_results(rows, output_file):
    """rows: list[tuple[int,str,int]]; output_file: pathlib.Path. Returns None."""
    output_file.parent.mkdir(parents=True, exist_ok=True)
    # Match Rosette CSV schema: sample,class,weight.
    with output_file.open("w", newline="", encoding="utf-8") as out:
        writer = csv.writer(out)  # csv writer object.
        writer.writerow(["sample", "class", "weight"])
        writer.writerows(rows)
    print(f"Saved: {output_file}")


################################
# 12. Run Experiment           #
################################

# Sections 1–6 above retain the original script's top-level construction/tests.
# The main guard prevents expensive random sampling when imported.
if __name__ == "__main__":
    verify_random_sampling()
    # rows: list of accepted sample tuples; candidates: int, raw shot count.
    rows, candidates = run_logical_weight_experiment(
        shots, batch_size, sampling_seed, max_candidates)
    verify_experiment(rows, shots)

    # results_dir: Path; repository root when this file is under python/.
    script_dir = Path(__file__).resolve().parent
    project_dir = script_dir.parent if script_dir.name == "python" else script_dir
    # Prefer the existing lowercase Rosette results directory, or uppercase variant.
    results_dir = project_dir / "results"
    if not results_dir.exists() and (project_dir / "Results").is_dir():
        results_dir = project_dir / "Results"
    output_file = results_dir / f"stim-circuit-toric-L{L}-all15-N{shots}.csv"
    export_results(rows, output_file)

    # weights: integer ndarray (shots,); classes: Counter[str] of accepted labels.
    weights = np.array([row[2] for row in rows], dtype=int)
    classes = Counter(row[1] for row in rows)
    print(f"Candidate shots generated: {candidates:,}")
    print(f"Minimum weight: {weights.min()}; maximum weight: {weights.max()}")
    print(f"Mean weight: {weights.mean():.6f}; expected: {0.75*n:.6f}")
    print(f"Population standard deviation: {weights.std():.6f}")
    print(f"Class counts: {dict(sorted(classes.items()))}")


################################
# 13. Distribution Comparison  #
################################

# NumPy bincount: https://numpy.org/doc/stable/reference/generated/numpy.bincount.html
# Compare empirical probability mass functions (not just mean weights).
def read_weights(input_file):
    """input_file: Path -> integer ndarray (number of CSV samples,)."""
    with input_file.open(newline="", encoding="utf-8-sig") as source:
        reader = csv.DictReader(source)  # iterator of dictionaries by column name.
        if "weight" not in (reader.fieldnames or []):
            raise ValueError(f"No weight column: {input_file}")
        weights = np.array([int(row["weight"]) for row in reader], dtype=int)
    if weights.size == 0 or np.any((weights < L) | (weights > n)):
        raise ValueError(f"Empty or invalid weights: {input_file}")
    return weights


def compare_distributions(output_file, results_dir):
    """Compare the new CSV to existing Rosette/algebraic Stim CSVs when present."""
    # files: dict[str,Path]. The two historical naming patterns may be edited.
    files = {
        "Stim circuit": output_file,
        "Rosette": results_dir / f"toric-L{L}-all15-N{shots}.csv",
        "Stim algebraic": results_dir / f"stim-toric-L{L}-all15-N{shots}.csv",
    }
    # distributions: dict[str, float ndarray (n+1,)]; index is physical weight.
    distributions = {}
    for name, path in files.items():
        if not path.is_file():
            # Check the other conventional capitalization before skipping.
            alternate = path.parent.parent / ("Results" if path.parent.name == "results" else "results") / path.name
            if alternate.is_file():
                path = alternate
            else:
                print(f"Comparison skipped for {name}: missing {path}")
                continue
        values = read_weights(path)  # int ndarray (number of samples,).
        probabilities = np.bincount(values, minlength=n+1) / values.size
        distributions[name] = probabilities
        print(f"{name}: N={values.size}, mean={values.mean():.6f}, std={values.std():.6f}")

    # Total variation distance: half the L1 distance between normalized histograms.
    baseline = distributions["Stim circuit"]  # float ndarray (n+1,).
    for name, probabilities in distributions.items():
        if name != "Stim circuit":
            distance = 0.5 * np.abs(baseline - probabilities).sum()  # float.
            print(f"Total variation distance (Stim circuit vs {name}): {distance:.6f}")

    # Save a weight-by-weight comparison, even if prior CSVs are missing.
    comparison_file = results_dir / f"comparison-circuit-L{L}-N{shots}.csv"
    with comparison_file.open("w", newline="", encoding="utf-8") as out:
        writer = csv.writer(out)
        writer.writerow(["weight", *distributions])
        for w in range(n + 1):
            writer.writerow([w, *(p[w] for p in distributions.values())])
    print(f"Saved: {comparison_file}")

    # Optional plot (CSV export does not require Matplotlib).
    # https://matplotlib.org/stable/api/_as_gen/matplotlib.pyplot.plot.html
    try:
        import matplotlib.pyplot as plt
    except ImportError:
        print("Matplotlib unavailable; comparison CSV is still saved.")
        return
    fig, ax = plt.subplots(figsize=(8, 5))  # Figure and Axes objects.
    for name, probabilities in distributions.items():
        ax.plot(range(n + 1), probabilities, marker="o", label=name)
    ax.set(xlabel="Physical Pauli weight", ylabel="Empirical probability",
           title=f"Toric code L={L}: logical error weight distributions")
    ax.set_xticks(range(L, n + 1))
    ax.legend()
    fig.tight_layout()
    plot_file = comparison_file.with_suffix(".png")  # Path.
    fig.savefig(plot_file, dpi=180)
    plt.close(fig)
    print(f"Saved: {plot_file}")


if __name__ == "__main__":
    compare_distributions(output_file, results_dir)

