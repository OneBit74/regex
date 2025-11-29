#include <iostream>
#include <string_view>
void consume(const char* pos, size_t len) {
	std::cout << "token is \"" << std::string_view(pos, len) << "\"\n";
}