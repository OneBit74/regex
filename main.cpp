#include "alex.hpp"
#include "alex_simd.hpp"
#include <tracy/tracy/Tracy.hpp>
int main() {
	using namespace alex;
	{
		ZoneScoped;
		std::this_thread::sleep_for(std::chrono::seconds{ 1 });
	}
	{
		enum TOKEN {
			T1=1, T2, T3
		};
		lexical_grammar lg;
		lg.rules.push_back({ parse_regex("(1|2)(0|1)*(E(0|1)(0|1))?"), T1 });
		auto stm = reg2stm(lg);
//		return 0;
	}
	{
		enum TOKEN {
			T1=1, T2, T3
		};
		lexical_grammar lg;
		lg.rules.push_back({ parse_regex("a*b"), T1 });
		lg.rules.push_back({ parse_regex("b*c"), T2 });
		auto stm = reg2stm(lg);
//		return 0;
	}
	{ // test1
		auto result = parse_regex("a(b|c)*d");
		print_regex(result);
		lexical_grammar lg;
		lg.rules.push_back({ result, 0});
		auto stm = reg2stm(lg);
		printf("sizeof stm: %zu\n", stm.size());
	}
	{ // test2
		enum TOKEN {
			IF=1, THEN, ELSE, WS, STRING, COMMENT, IDENT, NUMBER
		};
		lexical_grammar lg;
#define letter "(a|b|c|d|e|f|g|h|i|j|k|l|m|n|o|p|q|r|s|t|u|v|w|x|y|z)"
#define whitespace "( |\t|\n)"
#define non_zero_digit "(1|2|3|4|5|6|7|8|9)"
#define digit "(0|1|2|3|4|5|6|7|8|9)"
		lg.rules.push_back({ parse_regex("if"), IF });
		lg.rules.push_back({ parse_regex("then"), THEN});
		lg.rules.push_back({ parse_regex("else"), ELSE});
		lg.rules.push_back({ parse_regex("( |\t|\n)+"), WS}); // accept all whitespace
		lg.rules.push_back({ parse_regex("\"(" digit "|" letter "|" whitespace ")*\""), STRING}); // string literal
		lg.rules.push_back({ parse_regex(letter "(" letter "|" digit ")*"), IDENT}); 
		lg.rules.push_back({ parse_regex(non_zero_digit "(" digit ")*(." digit "+(E" digit "+)?)?") , NUMBER });
		lg.rules.push_back({ parse_regex("//(" letter "|" whitespace "|" digit ")*\n"), COMMENT}); 
		lg.rules.push_back({ parse_regex("/\\*(" letter "|" digit "|" whitespace "|(\\*)+(" digit "|" letter "|" whitespace ")|/)*(\\*)+/"), COMMENT});
		auto stm = reg2stm(lg);
		printf("sizeof stm: %zu\n", stm.size());
		{

			std::ostringstream oss;
			int oss_count = 0;
			int expected_output_tokens = 0;
			while (oss_count < 1000000) {
				oss << "this is it ";
				oss_count += 11;
				expected_output_tokens += 6;
			}
			std::string input = oss.str();
			printf("input size %zu\n", input.size());
			printf("expected tokens %zu\n", expected_output_tokens);
			for (int i = 0; i < 1000; ++i) {
				alex::simd::process_stm_all(stm, input);
			}
			TracyMessageL("Finished simd large input test");
			for (int i = 0; i < 1000; ++i) {
				alex::process_stm_all(stm, input);
			}
			TracyMessageL("Finished scalar large input test");
			return 0;
		}
		std::string input = "if then else    \t\t  \"here we go\"\nif x 1231.055 // check x\n/*multi line comment\n\n****/ifthenelse/*what*/is this";
		for (int i = 0; i < 1000; ++i) {
			lex_buffer buf;
			buf.count = 0;
			buf.state = stm.state_start;
			buf.input_pos = 0;
			simd::process_stm(stm, input, buf);
			ALEX_DEBUG_PRINTF("Processed %zu tokens\n", buf.count);
			int prev_idx = 0;
			for (int i = 0; i < buf.count; ++i) {
				std::cout << "token " << i << ": " << buf.token[i] << " \"" << std::string_view(input.data() + prev_idx, buf.src_buffer_index[i] - prev_idx) << "\"" << std::endl;
				prev_idx = buf.src_buffer_index[i];
			}
			return 0;
		}

	}
	return 0;
}
