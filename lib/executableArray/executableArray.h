#include <stdbool.h>
#include <stddef.h>

struct executableArray;

struct executableArray *init_executable_array();
void free_executable_array(struct executableArray **executable_array);
void *get_function_pointer(struct executableArray *executable_array);
bool is_executable(const struct executableArray *executable_array);
bool in_bounds(const struct executableArray *executable_array, size_t n);
size_t sizeof_executable_array(const struct executableArray *executable_array);
unsigned char get_executable_array_nth(const struct executableArray *executable_array, size_t n);
void set_executable_array_nth(struct executableArray *executable_array, size_t n, unsigned char value);
bool push_executable_array(struct executableArray *executable_array, unsigned char value);
void clear_executable_array(struct executableArray *executable_array);
void *get_function_memory_buffer(struct executableArray *executable_array);
void *get_function_pointer(struct executableArray *executable_array);