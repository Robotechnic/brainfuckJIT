#include "executableArray.h"
#define _GNU_SOURCE
#include <sys/mman.h>
#include <string.h>
#include <stdlib.h>
#include <unistd.h>
#include <stdio.h>


struct executableArray {
	unsigned char *array;
	size_t size;
	size_t capacity; // The size of the allocated memory in pages
	bool is_executable; // Flag to indicate if the memory is executable
	unsigned char memory[30000]; // Buffer for the executable memory
};

struct executableArray *init_executable_array() {
	const size_t page_size = getpagesize();
	unsigned char* array = mmap(NULL, page_size, PROT_READ | PROT_WRITE,
		MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
	if (array == MAP_FAILED) {
		return NULL;
	}
	struct executableArray *executable_array = malloc(sizeof(struct executableArray));
	executable_array->array = array;
	executable_array->size = 0;
	executable_array->capacity = page_size;
	executable_array->is_executable = false;

	return executable_array;
}

void free_executable_array(struct executableArray **executable_array) {
	if ((*executable_array)->array != NULL) {
		munmap((*executable_array)->array, (*executable_array)->capacity);
		(*executable_array)->array = NULL;
	}
	(*executable_array)->size = 0;
	(*executable_array)->capacity = 0;
	(*executable_array)->is_executable = false;
	free(*executable_array);
}

bool is_executable(const struct executableArray *executable_array) {
	return executable_array->is_executable;
}

bool in_bounds(const struct executableArray *executable_array, size_t n) {
	return n < executable_array->size;
}

size_t sizeof_executable_array(const struct executableArray *arr) {
	if (arr == NULL) {
		return -1;
	}
	return arr->size;
}

unsigned char get_executable_array_nth(const struct executableArray *executable_array, size_t n) {
	if (n >= executable_array->size) {
		return 0;
	}
	return executable_array->array[n];
}

void set_executable_array_nth(struct executableArray *executable_array, size_t n, unsigned char value) {
	if (executable_array->is_executable) {
		return;
	}
	if (n < executable_array->size) {
		executable_array->array[n] = value;
	}
}

bool push_executable_array(struct executableArray *executable_array, unsigned char value) {
	if (executable_array->is_executable) {
		return false;
	}
	if (executable_array->size >= executable_array->capacity) {
		size_t new_capacity = executable_array->capacity + getpagesize();
		unsigned char *new_array = mremap(executable_array->array, executable_array->capacity, new_capacity, MREMAP_MAYMOVE);
		if (new_array == MAP_FAILED) {
			return false;
		}
		executable_array->array = new_array;
		executable_array->capacity = new_capacity;
	}
	executable_array->array[executable_array->size++] = value;
	return true;
}

void clear_executable_array(struct executableArray *executable_array) {
	if (executable_array->is_executable) {
		return;
	}
	memset(executable_array->array, 0, executable_array->size);
	executable_array->size = 0;
}

void *get_function_memory_buffer(struct executableArray *executable_array) {
	return executable_array->memory;
}

void *get_function_pointer(struct executableArray *executable_array) {
	if (!executable_array->is_executable) {
		if (mprotect(executable_array->array, executable_array->capacity, PROT_READ | PROT_EXEC) == -1) {
			return NULL;
		}
		executable_array->is_executable = true;
	}
	return (void *)executable_array->array;
}
