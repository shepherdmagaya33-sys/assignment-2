# ═══════════════════════════════════════
# A1 — 5 State Markov Chain (FINAL)
# Includes ALL required plots
# ═══════════════════════════════════════

rm(list=ls())
graphics.off()

# Install packages if needed
if (!require(markovchain))
  install.packages("markovchain", dependencies=TRUE)

if (!require(igraph))
  install.packages("igraph")

library(markovchain)
library(igraph)
# ═══════════════════════════════════════
# Stochastic Processes Assignment
# Question A1
# ═══════════════════════════════════════

# Define the 5 states
states = c('State 1', 'State 2', 'State 3', 'State 4', 'State 5')

# Define the transition matrix
P = matrix(c(
  1.0, 0.0, 0.0, 0.0, 0.0,
  0.5, 0.0, 0.0, 0.0, 0.5,
  0.2, 0.0, 0.0, 0.0, 0.8,
  0.0, 0.0, 1.0, 0.0, 0.0,
  0.0, 0.0, 0.0, 1.0, 0.0
), nrow=5, byrow = TRUE)

# Create the Markov chain object
mc = new("markovchain", states = states, transitionMatrix=P,
         name = "Chain A1")

print(P)
print(mc)

# ═══════════════════════════════════════
# (a) Diagram, Classes, and Periodicity
# ═══════════════════════════════════════

# Plot the transition diagram
plot(mc, main="Transition Diagram")

# Identify communicating classes
cat("\n--- Classes ---\n")
transientClasses(mc)
recurrentClasses(mc)

# Identify absorbing states
cat("\n--- Absorbing States ---\n")
absorbingStates(mc)

# Determine the period
cat("\n--- Period of the chain ---\n")
period(mc)

# Interpretation:
# The results show that State 2 and the group {State 3, State 4, State 5}
# are transient. This means the process can leave these states and may
# never return to them.
#
# State 1 forms a recurrent class on its own and is also an absorbing state,
# since once the process enters it, it remains there permanently.
#
# The warning from the period() function indicates that the chain is not
# irreducible. Therefore, a single overall period cannot be defined.
# However, the absorbing state (State 1) is aperiodic with period 1.

# ═══════════════════════════════════════
# (b) Simulation of Trajectories
# ═══════════════════════════════════════

set.seed(416)  # Ensures reproducible results

# Random starting state
start_state = sample(states,1)
n_steps = 15

# Simulate three sample paths
traj1 <- rmarkovchain(n = n_steps, object = mc, t0 = start_state)
traj2 <- rmarkovchain(n = n_steps, object = mc, t0 = start_state)
traj3 <- rmarkovchain(n = n_steps, object = mc, t0 = start_state)

# Display trajectories
print(paste("Trajectory 1:", paste(traj1, collapse = " -> ")))
print(paste("Trajectory 2:", paste(traj2, collapse = " -> ")))
print(paste("Trajectory 3:", paste(traj3, collapse = " -> ")))

# Interpretation:
# The simulated paths illustrate two possible behaviours.
# In some cases, the process cycles through States 3, 4, and 5
# for several steps before eventually transitioning into State 1.
#
# Once State 1 is reached, the chain remains there indefinitely,
# confirming its absorbing nature.
#
# Other trajectories may stay within the {3,4,5} cycle for a long time,
# but they will eventually be absorbed into State 1 if the simulation
# runs for sufficiently many steps.

# ═══════════════════════════════════════
# (c) Steady-State Probabilities and Ergodicity
# ═══════════════════════════════════════

# Compute steady-state probabilities
steadyStates(mc)

# Check irreducibility
is.irreducible(mc)

# Interpretation:
# The steady-state distribution places all probability mass on State 1.
# This reflects the fact that State 1 is absorbing and will eventually
# capture all trajectories.
#
# Since the chain is not irreducible (there are multiple classes),
# it does not satisfy the conditions for ergodicity.

# ═══════════════════════════════════════
# (d) Convergence of Unconditional Probabilities
# ═══════════════════════════════════════

# Initial distribution (uniform)
initial_dist <- c(0.2, 0.2, 0.2, 0.2, 0.2)

time_steps <- 50

# Store probabilities over time
prob_over_time <- matrix(NA, nrow = time_steps, ncol = 5)

# Compute p^(n) = p^(0) * P^n
for (n in 1:time_steps) {
  prob_over_time[n, ] <- initial_dist * (mc^n)
}

# Plot convergence
matplot(1:time_steps, prob_over_time, type = "l", lty = 1, lwd = 2,
        col = 1:5, xlab = "Time Step (n)", ylab = "Probability",
        main = "Convergence to Limiting Distribution")

legend("topright", legend = states, col = 1:5, lty = 1, lwd = 2)

# Interpretation:
# The probability of being in State 1 increases steadily over time,
# while the probabilities of the other states decrease towards zero.
#
# This confirms that the process is eventually absorbed into State 1.
# The convergence is not immediate, as the chain may spend time
# in the transient cycle {3,4,5} before absorption occurs.
#
# After a sufficient number of steps, the distribution stabilises,
# indicating convergence to the limiting distribution.
# ═══════════════════════════════════════
# Stochastic Processes Assignment
# Question A2
# ═══════════════════════════════════════

# Define the 7 states
states_A2 <- as.character(1:7)

# Define the transition probability matrix
P2 <- matrix(c(
  0,   1,   0,   0,   0,   0,   0,
  1,   0,   0,   0,   0,   0,   0,
  0,   0,   0,   0.4, 0.2, 0.2, 0.2,
  0,   0,   0,   0,   0.2, 0.4, 0.4,
  0.3, 0,   0,   0.1, 0.3, 0.1, 0.2,
  0,   0,   0,   0.2, 0.2, 0.3, 0.3,
  0,   0,   0,   0.5, 0.2, 0.2, 0.1
), nrow = 7, byrow = TRUE)

# Create the Markov chain object
mc_A2 <- new("markovchain", states = states_A2,
             transitionMatrix = P2,
             name = "Chain A2")

# ═══════════════════════════════════════
# (a) Transition Diagram
# ═══════════════════════════════════════

# Plot the Markov chain diagram
plot(mc_A2, main = "Transition Diagram")

# ═══════════════════════════════════════
# (b) Classes, Periodicity, and State Types
# ═══════════════════════════════════════

cat("--- TRANSIENT CLASSES ---\n")
print(transientClasses(mc_A2))

cat("\n--- RECURRENT CLASSES ---\n")
print(recurrentClasses(mc_A2))

cat("\n--- ABSORBING STATES ---\n")
print(absorbingStates(mc_A2))

cat("\n--- PERIOD ---\n")
print(period(mc_A2))

# Interpretation:
# The output shows that states {3} and {4,5,6,7} are transient,
# meaning the process can leave these states and may not return.
#
# The set {1,2} forms a recurrent class. Once the process enters
# this class, it remains there indefinitely.
#
# There are no absorbing states in this chain. Instead, states 1 and 2
# behave like reflecting states, alternating between each other.
#
# The warning produced when computing the period confirms that the
# chain is not irreducible. Within the recurrent class {1,2}, the
# movement is deterministic (1 → 2 → 1 → 2), giving a period of 2.

# ═══════════════════════════════════════
# (c) Simulation of Trajectories
# ═══════════════════════════════════════

set.seed(123)

# Random starting state
start_A2 <- sample(states_A2, 1)
n_steps <- 50

# Simulate two trajectories
traj1 <- rmarkovchain(n = n_steps, object = mc_A2, t0 = start_A2)
traj2 <- rmarkovchain(n = n_steps, object = mc_A2, t0 = start_A2)

# Convert states to numeric for plotting
num_start <- as.numeric(start_A2)
num_traj1 <- as.numeric(traj1)
num_traj2 <- as.numeric(traj2)

# Plot trajectories
plot(0:n_steps, c(num_start, num_traj1), type = "b", col = "blue", pch = 16,
     ylim = c(1, 7), xlab = "Time Step (n)", ylab = "State",
     main = "Simulated Trajectories", xaxt="n")

axis(1, at=0:n_steps)

lines(0:n_steps, c(num_start, num_traj2), type = "b", col = "red", pch = 17)

legend("topright", legend = c("Trajectory 1", "Trajectory 2"),
       col = c("blue", "red"), pch = c(16, 17), lty = 1)

# Interpretation:
# The simulated paths initially move irregularly among the transient states,
# particularly within the set {4,5,6,7}.
#
# However, due to possible transitions (e.g. from state 5 to state 1),
# both trajectories eventually enter the recurrent class {1,2}.
#
# Once inside this class, the process alternates deterministically
# between the two states, producing a clear oscillating pattern.

# ═══════════════════════════════════════
# (d) Limiting Probabilities and Ergodicity
# ═══════════════════════════════════════

cat("\n--- Limiting Probabilities ---\n")
steadyStates(mc_A2)

cat("\n--- Irreducibility ---\n")
is.irreducible(mc_A2)

# Interpretation:
# The limiting distribution assigns probability 0.5 to State 1 and 0.5 to State 2,
# with zero probability for all other states.
#
# This indicates that, in the long run, the process spends equal time in
# the two recurrent states.
#
# The chain is not ergodic because it is not irreducible and the recurrent
# class {1,2} is periodic with period 2. Therefore, convergence to a unique
# stationary distribution independent of the starting state does not occur.
# ═══════════════════════════════════════
# A3 — Traffic Markov Chain (FINAL)
# Includes theoretical + simulation results
# ═══════════════════════════════════════

rm(list=ls())
graphics.off()
# ───────────────────────────────────────
# Define the states
# ───────────────────────────────────────

states_A3 <- c("light", "heavy", "jammed")

# ───────────────────────────────────────
# Transition Matrix: 1 PM to 4 PM
# ───────────────────────────────────────

P1 <- matrix(c(
  0.4, 0.4, 0.2,
  0.3, 0.4, 0.3,
  0.0, 0.1, 0.9
), nrow = 3, byrow = TRUE)

mc_1pm_to_4pm <- new("markovchain",
                     states = states_A3,
                     transitionMatrix = P1,
                     name = "Afternoon Traffic")

# ───────────────────────────────────────
# Transition Matrix: 4 PM to 6 PM
# ───────────────────────────────────────

P2 <- matrix(c(
  0.1, 0.5, 0.4,
  0.1, 0.3, 0.6,
  0.0, 0.1, 0.9
), nrow = 3, byrow = TRUE)

mc_4pm_to_6pm <- new("markovchain",
                     states = states_A3,
                     transitionMatrix = P2,
                     name = "Rush Hour Traffic")

# ───────────────────────────────────────
# (a) Theoretical Distribution at 6 PM
# ───────────────────────────────────────

# Start in "light" traffic with probability 1
v0 <- c(1, 0, 0)

# Move from 1 PM to 4 PM (9 steps)
dist_4pm <- v0 * (mc_1pm_to_4pm ^ 9)

# Then move from 4 PM to 6 PM (6 steps)
dist_6pm <- dist_4pm * (mc_4pm_to_6pm ^ 6)

cat("\n--- Theoretical Distribution at 6 PM ---\n")
print(dist_6pm)

# Interpretation:
# The probabilities above represent the likelihood of traffic being light,
# heavy, or jammed at 6 PM after accounting for both time periods.
# The results show that the "jammed" state has the highest probability,
# indicating congestion becomes dominant by evening.

# ───────────────────────────────────────
# (b) Simulation of 10,000 Trajectories
# ───────────────────────────────────────

set.seed(416)

n_sims <- 10000
final_states <- character(n_sims)

for (i in 1:n_sims) {

  # Simulate from 1 PM to 4 PM
  traj_afternoon <- rmarkovchain(
    n = 9,
    object = mc_1pm_to_4pm,
    t0 = "light"
  )

  # Extract state at 4 PM
  state_at_4pm <- traj_afternoon[9]

  # Simulate from 4 PM to 6 PM
  traj_rush_hour <- rmarkovchain(
    n = 6,
    object = mc_4pm_to_6pm,
    t0 = state_at_4pm
  )

  # Store final state at 6 PM
  final_states[i] <- traj_rush_hour[6]
}

# Compute simulated distribution
simulated_dist <- prop.table(table(final_states))

cat("\n--- Simulated Distribution at 6 PM ---\n")
print(simulated_dist)

# Interpretation:
# The simulated proportions are very close to the theoretical values.
# Minor differences are expected because the simulation is based on random sampling.
# With a large number of runs (10,000), the simulated results provide strong
# empirical confirmation of the theoretical distribution.
#
# Overall, both approaches consistently show that traffic is most likely to be
# "jammed" by 6 PM, with much smaller probabilities for "heavy" and "light" traffic.

