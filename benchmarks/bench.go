package main

import (
	"fmt"
	"time"
)

const N = 100_000_000 // 100 million

func main() {
	// allocate + fill
	start := time.Now()

	arr := make([]int32, N)
	for i := 0; i < N; i++ {
		arr[i] = int32(i)
	}

	fmt.Printf("allocate+fill: %.3f sec\n", time.Since(start).Seconds())

	// sum
	start = time.Now()

	var sum int64 = 0
	for i := 0; i < N; i++ {
		sum += int64(arr[i])
	}

	fmt.Printf("sum: %.3f sec\n", time.Since(start).Seconds())
	fmt.Println("sum=", sum)
}
