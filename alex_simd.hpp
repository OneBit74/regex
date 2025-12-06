#include <tracy/tracy/Tracy.hpp>

// First undef to prevent error when re-included.
#undef HWY_TARGET_INCLUDE
#define HWY_TARGET_INCLUDE "alex_simd.hpp"
#include <hwy/foreach_target.h>

#include "hwy/highway.h"

// Optional, can instead add HWY_ATTR to all functions.
HWY_BEFORE_NAMESPACE();

namespace alex {
	namespace simd {
		namespace HWY_NAMESPACE {
			namespace {

				namespace hn = hwy::HWY_NAMESPACE;

				template<typename stm_t>
				void process_stm(const stm_t& stm, const std::string& input, lex_buffer& dst) {

					using STM = std::decay_t<stm_t>;

					const hn::ScalableTag<int32_t> d1;
					const hn::FixedTag<uint8_t, hn::MaxLanes(d1)> d2;
					using V = hn::Vec<decltype(d1)>;

					auto S = stm.states();
					auto T = stm.transitions();

					auto* base = stm.base();
					auto* _default = stm._default();
					auto* accepting = stm.accepting();
					auto* next = stm.next();
					auto* check = stm.check();
					auto* char_map = stm.char_map();

					const unsigned char* input_base = (const unsigned char*) input.data();
					size_t input_size = input.size();

					uint64_t last_token_end = 0;
					using state_t = std::decay_t<decltype(stm)>::state_t;
					state_t current_state = dst.state;
					state_t next_state = current_state;
					bool should_continue = true;
					uint64_t i = dst.input_pos;

					// vector loop
					size_t input_end_vectorized = input_size - (input_size % hn::Lanes(d1));
					for (; i < input_end_vectorized;) {
						auto c8 = hn::LoadU(d2, (const unsigned char* __restrict)input_base+i);
						V cm;
						if constexpr (STM::config::has_input_map) {
							auto c32 = hn::PromoteTo(d1, c8);
							cm = hn::And(hn::Set(d1, 0xFF), hn::GatherOffset(d1, (const int*)char_map, c32));
						}
						for (uint8_t off = 0; off < hn::Lanes(d1); ++off) {
							uint8_t cm_scalar;
							if constexpr (STM::config::has_input_map) {
								cm_scalar = hn::ExtractLane(cm, off);
							}
							else {
								cm_scalar = hn::ExtractLane(c8, off);
							}
							process_again:
							auto index = base[current_state] + cm_scalar;
							if constexpr(STM::config::has_transition_check_default_table) {
								bool index_invalid = check[index] != current_state;
								if (index_invalid) next_state = _default[current_state];
								else next_state = next[index];
							}
							else {
								next_state = next[index];
							}
							bool is_trap_state = next_state == 0;

							if (is_trap_state) {
								if (accepting[current_state]) {
									dst.token[dst.count] = accepting[current_state];
									dst.src_buffer_index[dst.count++] = i+off;
									current_state = stm.state_start;
									if (dst.count >= dst.token.size()) {
										goto end;
									}
									goto process_again;
									ALEX_DEBUG_PRINTF("pushing token %d\n", accepting[current_state]);
								}
								else {
									current_state = 0;
									goto end;
								}
							}
							current_state = next_state;
						}
						i += hn::Lanes(d1);
					}
					// scalar loop
					for(; (i < input_size); i++) {
						uint8_t c = input_base[i];
						uint8_t cm;
						if constexpr(STM::config::has_input_map) {
							cm = char_map[c];
						}
						else {
							cm = c;
						}
						process_again2:
						ALEX_DEBUG_PRINTF("State: '%d' ", current_state);
						ALEX_DEBUG_PRINTF("Input char: '%c'\n", c);
						auto index = base[current_state] + cm;
						if constexpr (STM::config::has_transition_check_default_table) {
							bool index_invalid = check[index] != current_state;
							if (index_invalid) next_state = _default[current_state];
							else next_state = next[index];
						}
						else {
							next_state = next[index];
						}
						bool is_trap_state = next_state == 0;

						if (is_trap_state) {
							if (accepting[current_state]) {
								dst.token[dst.count] = accepting[current_state];
								dst.src_buffer_index[dst.count++] = i;
								current_state = stm.state_start;
								if (dst.count >= dst.token.size()) {
									goto end;
								}
								goto process_again2;
								ALEX_DEBUG_PRINTF("pushing token %d\n", accepting[current_state]);
							}
							else {
								current_state = 0;
								goto end;
							}
						}

						current_state = next_state;
					}
					end:
					dst.input_pos = i;
					dst.state = current_state;
				}
			} // namespace
		} // namespace HWY_NAMESPACE
	} // namespace simd
} // namespace alex
HWY_AFTER_NAMESPACE();

#if HWY_ONCE

namespace alex {
	namespace simd {
		template<typename T1>
		void process_stm(const T1& stm, const std::string& input, lex_buffer& buf) {
			HWY_EXPORT_AND_DYNAMIC_DISPATCH_T(process_stm<T1>)(stm, input, buf);
		}

		void process_stm_all(const auto& stm, const std::string& input) {
			ZoneScoped;
			auto start = std::chrono::steady_clock::now();
			lex_buffer buf;
			buf.state = stm.state_start;
			size_t output_tokens = 0;
			while (buf.input_pos < input.size()) {
				alex::simd::process_stm<decltype(stm)>(stm, input, buf);
				if (buf.count == 0)break;
				output_tokens += buf.count;
				buf.count = 0;
			}

			auto delta_seconds = std::chrono::duration<double>(std::chrono::steady_clock::now() - start).count();
			TracyPlot("token input  per second", (double)input.size() / delta_seconds);
			TracyPlot("token output per second", (double)output_tokens / delta_seconds);
			TracyPlot("token input", (double)input.size());
			TracyPlot("token output", (double)output_tokens );
		}
	}

}
#endif  // HWY_ONCE
