package main

import (
	"container/heap"
	"fmt"
	"sync"
	"time"
)

// Flight represents a flight with a unique ID, departure time, and demand.
type Flight struct {
	ID        int
	Departure int // Time in hours
	Demand    int
}

// Aircraft represents an aircraft with a unique ID, availability, and cost.
type Aircraft struct {
	ID        int
	Available int // Time in hours
	Cost      int // Cost of using the aircraft
}

// Schedule represents the assignment of flights to aircraft.
type Schedule struct {
	AircraftID int
	FlightID   int
}

// PriorityQueue implements heap.Interface for managing aircraft by cost.
type PriorityQueue []*Aircraft

func (pq PriorityQueue) Len() int { return len(pq) }
func (pq PriorityQueue) Less(i, j int) bool {
	return pq[i].Cost < pq[j].Cost // Min-heap based on cost
}
func (pq PriorityQueue) Swap(i, j int) {
	pq[i], pq[j] = pq[j], pq[i]
}

func (pq *PriorityQueue) Push(x interface{}) {
	*pq = append(*pq, x.(*Aircraft))
}

func (pq *PriorityQueue) Pop() interface{} {
	old := *pq
	n := len(old)
	x := old[n-1]
	*pq = old[0 : n-1]
	return x
}

// Scheduler manages the scheduling of flights to aircraft.
type Scheduler struct {
	flights        []Flight
	aircrafts      []*Aircraft
	aircraftsQueue heap.Interface
	schedule       []Schedule
	totalCost      int
	mu             sync.Mutex
}

// Function to assign flights to aircraft based on demand and minimize cost
func (s *Scheduler) assignFlights() {
	for _, flight := range s.flights {
		s.mu.Lock()
		if len(s.aircrafts) == 0 {
			s.mu.Unlock()
			return
		}

		// Find the cheapest available aircraft
		for len(s.aircrafts) > 0 {
			aircraft := heap.Pop(s.aircraftsQueue).(*Aircraft)

			// Check if the aircraft is available for the flight
			if aircraft.Available <= flight.Departure {
				s.schedule = append(s.schedule, Schedule{AircraftID: aircraft.ID, FlightID: flight.ID})
				// Update aircraft availability
				aircraft.Available = flight.Departure + 1 // Assume flight duration is 1 hour
				// Add aircraft cost to total cost
				s.totalCost += aircraft.Cost
				// Push the updated aircraft back into the priority queue
				heap.Push(s.aircraftsQueue, aircraft)
				break
			}
		}
		s.mu.Unlock()
		time.Sleep(100 * time.Millisecond) // Simulate some processing time
	}
}

// Function to listen for available aircraft and schedule them
func (s *Scheduler) listenForAircraft(availableAircraft chan *Aircraft) {
	for aircraft := range availableAircraft {
		s.mu.Lock()
		heap.Push(s.aircraftsQueue, aircraft)
		s.mu.Unlock()
	}
}

func main() {
	// Sample flights
	flights := []Flight{
		{ID: 1, Departure: 1, Demand: 100},
		{ID: 2, Departure: 2, Demand: 150},
		{ID: 3, Departure: 3, Demand: 200},
		{ID: 4, Departure: 4, Demand: 50},
	}

	// Sample aircraft with costs
	aircrafts := []*Aircraft{
		{ID: 1, Available: 0, Cost: 300}, // Aircraft 1 costs 300
		{ID: 2, Available: 0, Cost: 200}, // Aircraft 2 costs 200
		{ID: 3, Available: 0, Cost: 250}, // Aircraft 3 costs 250
	}

	// Create a scheduler
	pq := &PriorityQueue{}
	for _, a := range aircrafts {
		pq.Push(a)
	}
	scheduler := Scheduler{
		flights:        flights,
		aircrafts:      aircrafts,
		aircraftsQueue: pq,
	}

	// Create a channel for available aircraft
	availableAircraft := make(chan *Aircraft)

	// Start the scheduling Goroutine
	go scheduler.assignFlights()

	// Start listening for available aircraft
	go scheduler.listenForAircraft(availableAircraft)

	// Simulate aircraft becoming available over time
	for _, aircraft := range aircrafts {
		time.Sleep(50 * time.Millisecond) // Simulate time delay for aircraft availability
		// Simulate aircraft becoming available
		availableAircraft <- aircraft
	}

	// Close the channel after all aircraft have been sent
	close(availableAircraft)

	// Wait for a moment to ensure all scheduling is done
	time.Sleep(1 * time.Second)

	// Print the schedule and total cost
	fmt.Println("Flight Schedule:")
	for _, s := range scheduler.schedule {
		fmt.Printf("Aircraft %d assigned to Flight %d\n", s.AircraftID, s.FlightID)
	}
	fmt.Printf("Total Cost: %d\n", scheduler.totalCost)
}
