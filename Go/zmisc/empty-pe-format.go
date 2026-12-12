package main

import (
	"fmt"
	"os"
)

const (
	dosHeaderSize      = 64
	peHeaderSize       = 24
	optionalHeaderSize = 224 // Size for 32-bit optional header
	sectionHeaderSize  = 40  // Size for section header
)

// DOS Header
var dosHeader = []byte{
	0x4D, 0x5A, // "MZ"
	0x90, 0x00, 0x03, 0x00, 0x00, 0x00, 0x04, 0x00,
	0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x00, 0x00, 0x00, 0x00,
}

// PE Header
var peHeader = []byte{
	0x50, 0x45, 0x00, 0x00, // "PE\0\0"
	0x14, 0xC0, // Machine (x86)
	0x01, 0x00, // Number of sections
	0x00, 0x00, 0x00, 0x00, // Timestamp
	0x00, 0x00, 0x00, 0x00, // Pointer to symbol table
	0x00, 0x00, // Number of symbols
	0xE0, 0x00, 0x00, 0x00, // Size of optional header
	0x03, 0x00, // Characteristics
}

// Optional Header (32-bit)
var optionalHeader = []byte{
	0x0B, 0x01, // Magic (PE32)
	0x00, 0x00, 0x00, 0x00, // Major linker version
	0x00, 0x00, 0x00, 0x00, // Minor linker version
	0x00, 0x00, 0x00, 0x00, // Size of code
	0x00, 0x00, 0x00, 0x00, // Size of initialized data
	0x00, 0x00, 0x00, 0x00, // Size of uninitialized data
	0x00, 0x00, 0x00, 0x00, // Address of entry point (to be set later)
	0x00, 0x00, 0x00, 0x00, // Base of code
	0x00, 0x00, 0x00, 0x00, // Base of data
	0x00, 0x00, 0x00, 0x00, // Image base
	0x00, 0x00, 0x00, 0x00, // Section alignment
	0x00, 0x00, 0x00, 0x00, // File alignment
	0x00, 0x00, // Operating system version
	0x00, 0x00, // Image version
	0x00, 0x00, // Subsystem version
	0x00, 0x00, // Win32 version value
	0x00,
	0x00, 0x00, 0x00, 0x00, // Size of image (to be set later)
	0x00, 0x00, 0x00, 0x00, // Size of headers (to be set later)
	0x00, 0x00, // Checksum (to be set later)
	0x03, 0x00, // Subsystem (Windows GUI)
	0x00, 0x00, // DLL characteristics
	0x00, 0x00, 0x00, 0x00, // Size of stack reserve
	0x00, 0x00, 0x00, 0x00, // Size of stack commit
	0x00, 0x00, 0x00, 0x00, // Size of heap reserve
	0x00, 0x00, 0x00, 0x00, // Size of heap commit
	0x00, 0x00, 0x00, 0x00, // Loader flags
	0x10, 0x00, 0x00, 0x00, // Number of RVA and sizes
}

// Section Header
var sectionHeader = []byte{
	0x2E, 0x74, 0x65, 0x78, // ".text"
	0x00, 0x00, 0x00, 0x00, // Virtual size (to be set later)
	0x00, 0x00, 0x00, 0x00, // Virtual address (to be set later)
	0x00, 0x00, 0x00, 0x00, // Size of raw data (to be set later)
	0x00, 0x00, 0x00, 0x00, // Pointer to raw data (to be set later)
	0x00, 0x00, 0x00, 0x00, // Pointer to relocations
	0x00, 0x00, 0x00, 0x00, // Pointer to line numbers
	0x00, 0x00, // Number of relocations
	0x00, 0x00, // Number of line numbers
	0x00, 0x00, 0x00, 0x00, // Characteristics
}

// Minimal machine code to enter main and immediately return
var code = []byte{
	0xB8, 0x01, 0x00, 0x00, 0x00, // mov eax, 1 (exit code)
	0x31, 0xDB, // xor ebx, ebx (exit status 0)
	0xCD, 0x80, // int 0x80 (call kernel)
}

func main() {
	// Create the output file
	file, err := os.Create("minimal.exe")
	if err != nil {
		fmt.Println("Error creating file:", err)
		return
	}
	defer file.Close()

	// Write DOS Header
	if _, err := file.Write(dosHeader); err != nil {
		fmt.Println("Error writing DOS header:", err)
		return
	}

	// Write PE Header
	if _, err := file.Write(peHeader); err != nil {
		fmt.Println("Error writing PE header:", err)
		return
	}

	// Write Optional Header
	if _, err := file.Write(optionalHeader); err != nil {
		fmt.Println("Error writing optional header:", err)
		return
	}

	// Write Section Header
	if _, err := file.Write(sectionHeader); err != nil {
		fmt.Println("Error writing section header:", err)
		return
	}

	// Write the executable code
	if _, err := file.Write(code); err != nil {
		fmt.Println("Error writing code:", err)
		return
	}

	// Update the section header and optional header with correct sizes
	rawDataSize := len(code)
	sectionHeader[16] = byte(rawDataSize) // Size of raw data
	sectionHeader[17] = byte(rawDataSize >> 8)
	sectionHeader[18] = byte(rawDataSize >> 16)
	sectionHeader[19] = byte(rawDataSize >> 24)

	// Virtual size
	sectionHeader[12] = byte(rawDataSize) // Virtual size
	sectionHeader[13] = byte(rawDataSize >> 8)
	sectionHeader[14] = byte(rawDataSize >> 16)
	sectionHeader[15] = byte(rawDataSize >> 24)
	// Update the section header and optional header with correct sizes
	sectionHeader[16] = byte(rawDataSize) // Size of raw data
	sectionHeader[17] = byte(rawDataSize >> 8)
	sectionHeader[18] = byte(rawDataSize >> 16)
	sectionHeader[19] = byte(rawDataSize >> 24)

	// Virtual size
	sectionHeader[12] = byte(rawDataSize) // Virtual size
	sectionHeader[13] = byte(rawDataSize >> 8)
	sectionHeader[14] = byte(rawDataSize >> 16)
	sectionHeader[15] = byte(rawDataSize >> 24)

	// Update the entry point in the optional header
	entryPoint := dosHeaderSize + peHeaderSize + optionalHeaderSize + sectionHeaderSize
	optionalHeader[40] = byte(entryPoint) // Address of entry point
	optionalHeader[41] = byte(entryPoint >> 8)
	optionalHeader[42] = byte(entryPoint >> 16)
	optionalHeader[43] = byte(entryPoint >> 24)

	// Update the size of the image in the optional header
	imageSize := sectionHeader[12] + sectionHeader[16] // Virtual size + size of raw data
	optionalHeader[56] = byte(imageSize)               // Size of image
	optionalHeader[57] = byte(imageSize >> 8)
	optionalHeader[58] = byte(imageSize >> 16)
	optionalHeader[59] = byte(imageSize >> 24)

	// Update the size of headers in the optional header
	headersSize := dosHeaderSize + peHeaderSize + optionalHeaderSize + sectionHeaderSize
	optionalHeader[60] = byte(headersSize) // Size of headers
	optionalHeader[61] = byte(headersSize >> 8)
	optionalHeader[62] = byte(headersSize >> 16)
	optionalHeader[63] = byte(headersSize >> 24)

	// Write the updated headers
	file.Seek(0, 0) // Go back to the start of the file
	if _, err := file.Write(dosHeader); err != nil {
		fmt.Println("Error writing DOS header:", err)
		return
	}
	if _, err := file.Write(peHeader); err != nil {
		fmt.Println("Error writing PE header:", err)
		return
	}
	if _, err := file.Write(optionalHeader); err != nil {
		fmt.Println("Error writing optional header:", err)
		return
	}
	if _, err := file.Write(sectionHeader); err != nil {
		fmt.Println("Error writing section header:", err)
		return
	}

	fmt.Println("Minimal PE executable created successfully: minimal.exe")
}
