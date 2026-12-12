package main

import (
	"encoding/binary"
	"fmt"
	"os"
)

func main() {
	// Create a new file
	file, err := os.Create("minimal.elf")
	if err != nil {
		fmt.Println("Error creating file:", err)
		return
	}
	defer file.Close()

	// ELF Header
	elfHeader := []byte{
		0x7f, 'E', 'L', 'F', // ELF magic number
		1,          // 32-bit
		1,          // Little-endian
		1,          // ELF version
		0,          // OS/ABI
		0,          // ABI version
		0, 0, 0, 0, // Padding
		2, 0, 0, 0, // Type (Executable)
		3, 0, 0, 0, // Machine (x86)
		1, 0, 0, 0, // Version
		0x34, 0x00, 0x00, 0x00, // Entry point (0x34)
		0x28, 0x00, 0x00, 0x00, // Program header offset
		0x00, 0x00, 0x00, 0x00, // Section header offset
		0x00, 0x00, 0x00, 0x00, // Flags
		0x34, 0x00, 0x00, 0x00, // ELF header size
		0x20, 0x00, 0x00, 0x00, // Program header size
		1, 0, 0, 0, // Number of program headers
		0, 0, 0, 0, // Section header size
		0, 0, 0, 0, // Number of section headers
		0, 0, 0, 0, // Section header string table index
	}

	// Write ELF Header
	if _, err := file.Write(elfHeader); err != nil {
		fmt.Println("Error writing ELF header:", err)
		return
	}

	// Program Header
	progHeader := []byte{
		0x01, 0x00, 0x00, 0x00, // Type (LOAD)
		0x00, 0x00, 0x00, 0x00, // Offset
		0x34, 0x00, 0x00, 0x00, // Virtual address
		0x34, 0x00, 0x00, 0x00, // Physical address
		0x00, 0x00, 0x00, 0x00, // File size
		0x00, 0x00, 0x00, 0x00, // Memory size
		0x05, 0x00, 0x00, 0x00, // Flags (R|E)
		0x00, 0x00, 0x00, 0x00, // Alignment
	}

	// Write Program Header
	if _, err := file.Write(progHeader); err != nil {
		fmt.Println("Error writing program header:", err)
		return
	}

	// .text section (main function)
	textSection := []byte{
		0x55, 0x48, 0x89, 0xe5, // push   %rbp
		0x48, 0x83, 0xec, 0x10, // sub    $0x10,%rsp
		0xc9, // leave
		0xc3, // ret

	}

	// Write the .text section
	if _, err := file.Write(textSection); err != nil {
		fmt.Println("Error writing .text section:", err)
		return
	}

	// Update the ELF header with the correct entry point and program header size
	entryPoint := uint32(0x34) // Entry point offset
	binary.LittleEndian.PutUint32(elfHeader[24:], entryPoint)

	// Update the program header with the correct file size and memory size
	fileSize := uint32(len(textSection))
	binary.LittleEndian.PutUint32(progHeader[16:], fileSize) // File size
	binary.LittleEndian.PutUint32(progHeader[20:], fileSize) // Memory size

	// Write the updated ELF header and program header back to the file
	file.Seek(0, 0) // Go back to the start of the file
	if _, err := file.Write(elfHeader); err != nil {
		fmt.Println("Error writing updated ELF header:", err)
		return
	}

	file.Seek(0x28, 0) // Go to the program header offset
	if _, err := file.Write(progHeader); err != nil {
		fmt.Println("Error writing updated program header:", err)
		return
	}

	fmt.Println("Minimal ELF binary created successfully: minimal.elf")
}
