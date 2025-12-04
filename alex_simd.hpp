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

				// assumes t1,t2 is aligned to max vector
				// assumes memory buffer size is aligned to max vector
				template <typename T1, typename T2 = T1>
				HWY_ATTR_NO_MSAN void AddL(T1* HWY_RESTRICT t1, T2* HWY_RESTRICT t2, size_t size) {
					ZoneScopedS(2);
					// ZoneTextF("%d", size);
					const hn::ScalableTag<T1> d1;
					const hn::FixedTag<T2, MaxLanes(d1)> d2;
					using V1 = hn::Vec<decltype(d1)>;
					using V2 = hn::Vec<decltype(d2)>;
					const auto N1 = hn::Lanes(d1);

					size_t i = 0;
					for (; i < size; i += N1) {
						V1 t1_vals = hn::Load(d1, t1 + i);
						V2 t2_vals = hn::Load(d2, t2 + i);
						if constexpr (sizeof(T2) < sizeof(T1)) {
							t1_vals += hn::PromoteTo(d1, t2_vals);
						}
						else {
							t1_vals += t2_vals;
						}
						hn::Store(t1_vals, d1, t1 + i);
					}

					// for(; i < size; ++i) {
					//    t1[i] = t1[i]+t2[i];
					// }
				}
				template<typename stm_t>
				void process_stm(const stm_t& stm, const std::string& input, lex_buffer& dst) {
					ZoneScopedS(2);

					const hn::ScalableTag<unsigned char> d1;
					const hn::RebindToSigned<decltype(d1)> d2;
					using V = hn::Vec<decltype(d1)>;
					using VI = hn::Vec<decltype(d2)>;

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
					for (; (i < input_size - hn::Lanes(d1)); i++) {
						V c = hn::LoadU(d1, (const unsigned char* __restrict)input_base);
						V cmap = hn::LoadU(d1, char_map);
						V cm = hn::TableLookupBytes(cmap, c);
						uint8_t i_target = i + hn::Lanes(d1);
						for (uint8_t off = 0; i < i_target; ++i, ++off) {
							uint8_t cm_scalar = hn::ExtractLane(cm, off);
							auto index = base[current_state] + cm_scalar;
							bool index_invalid = check[index] != current_state;
							if (index_invalid) next_state = _default[current_state];
							else next_state = next[index];
							bool is_trap_state = next_state == 0;

							if (is_trap_state) {
								next_state = stm.start_state;
								if (accepting[current_state]) {
									dst.token[dst.count] = accepting[current_state];
									dst.src_buffer_index[dst.count++] = i;
									--i;
									if (dst.count >= dst.token.size()) {
										current_state = next_state;
										break;
									}
									ALEX_DEBUG_PRINTF("pushing token %d\n", accepting[current_state]);
								}
								else {
									current_state = 0;
									break;
								}
							}
							current_state = next_state;
						}
					}
					// scalar loop
					for(; (i < input_size); i++) {
						uint8_t c = input_base[i];
						uint8_t cm = char_map[c];
						ALEX_DEBUG_PRINTF("State: '%d' ", current_state);
						ALEX_DEBUG_PRINTF("Input char: '%c'\n", c);
						auto index = base[current_state] + cm;
						bool index_invalid = check[index] != current_state;
						if (index_invalid) next_state = _default[current_state];
						else next_state = next[index];
						bool is_trap_state = next_state == 0;

						if (is_trap_state) {
							next_state = stm.start_state;
							if (accepting[current_state]) {
								dst.token[dst.count] = accepting[current_state];
								dst.src_buffer_index[dst.count++] = i;
								--i;
								if (dst.count >= dst.token.size()) {
									current_state = next_state;
									break;
								}
								ALEX_DEBUG_PRINTF("pushing token %d\n", accepting[current_state]);
							}
							else {
								current_state = 0;
								break;
							}
						}

						current_state = next_state;
					}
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
			lex_buffer buf;
			buf.state = stm.start_state;
			while (buf.input_pos < input.size()) {
				alex::simd::process_stm<decltype(stm)>(stm, input, buf);
				if (buf.count == 0)break;
				buf.count = 0;
			}

		}
	}

}
#endif  // HWY_ONCE
