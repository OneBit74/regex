#include <vector>
#include <stdexcept>
#include <string>
#include <iostream>
#include <set>
#include <map>
#include <algorithm>
#include <tracy/tracy/Tracy.hpp>
void consume(const char*, size_t); // forward declare
struct regex {
	// Abstract syntax tree for regex
	enum type_t {
		CHAR,
		CONCAT,
		ALTERNATE,
		KLEENE_STAR,
		PLUS
	} type;
	char c; // for CHAR
	std::vector<regex> children; // for CONCAT and ALTERNATE and KLEENE_STAR
};
#define ALEX_DEBUG_PRINTF(...) printf(__VA_ARGS__)
// comment to enable debug prints
#define ALEX_DEBUG_PRINTF(...)
regex parse_regex(const std::string& pattern) {
	int pos = 0;
	auto helper = [&](auto& self) -> regex {
		regex ret;
		ret.type = regex::CONCAT;
		while(pos < pattern.size()) {
			char cur = pattern[pos];
			bool is_alpha = (cur >= 'a' && cur <= 'z') || (cur >= 'A' && cur <= 'Z');
			bool is_digit = (cur >= '0' && cur <= '9');
			pos++;
			if (cur == '\\') {
				if(pos >= pattern.size()) {
					// Error handling for invalid regex can be added here
					throw std::runtime_error("Invalid regex: trailing backslash");
				}
				char next_char = pattern[pos];
				pos++;
				ret.children.push_back(regex{ regex::CHAR, next_char, {} });
				continue;
			}
			if (cur == '|') {
				regex nret{ regex::ALTERNATE };
				nret.children.push_back(std::move(ret));
				nret.children.push_back(self(self));
				return nret;
			}
			if (cur == '(') {
				ret.children.push_back(self(self));
				continue;
			}
			if(cur == ')') {
				return ret;
			}
			if(cur == '+') {
				if(ret.children.empty()) {
					// Error handling for invalid regex can be added here
					throw std::runtime_error("Invalid regex: '+' cannot be the first character");
				} else {
					regex plus_regex{ regex::PLUS };
					plus_regex.children.push_back(std::move(ret.children.back()));
					ret.children.back() = std::move(plus_regex);
				}
				continue;
			}
			if(cur == '*') {
				if(ret.children.empty()) {
					// Error handling for invalid regex can be added here
					throw std::runtime_error("Invalid regex: '*' cannot be the first character");
				} else {
					regex star_regex{ regex::KLEENE_STAR };
					star_regex.children.push_back(std::move(ret.children.back()));
					ret.children.back() = std::move(star_regex);
				}
				continue;
			}
			ret.children.push_back(regex{ regex::CHAR, cur, {} });
		}
		return ret;
	};
	return helper(helper);
}
void print_regex(const regex& r, int indent = 0) {
	std::string indent_str(indent, ' ');
	switch(r.type) {
		case regex::CHAR:
			printf("%sCHAR('%c')\n", indent_str.c_str(), r.c);
			break;
		case regex::CONCAT:
			printf("%sCONCAT\n", indent_str.c_str());
			for(const auto& child : r.children) {
				print_regex(child, indent + 2);
			}
			break;
		case regex::ALTERNATE:
			printf("%sALTERNATE\n", indent_str.c_str());
			for(const auto& child : r.children) {
				print_regex(child, indent + 2);
			}
			break;
		case regex::KLEENE_STAR:
			printf("%sKLEENE_STAR\n", indent_str.c_str());
			for(const auto& child : r.children) {
				print_regex(child, indent + 2);
			}
			break;
		case regex::PLUS:
			printf("%sPLUS\n", indent_str.c_str());
			for(const auto& child : r.children) {
				print_regex(child, indent + 2);
			}
			break;
	}
}
struct lexical_grammar {
	struct rule {
		regex regex_pattern;
		std::string result_enum;
	};
	std::vector<rule> rules;
};

// Convert regex patterns in lexical grammar to state machine
auto reg2stm(lexical_grammar& lg) {
	// step 1: build NFA from regex patterns
	// root state == 0
	using state_index = uint32_t;
	struct edge {
		state_index to_state;
		char via_char; // use 0 for epsilon transition
	};
	struct nfa_state {
		std::vector<edge> edges;
		bool is_accepting;
	};
	std::vector<nfa_state> nfa_states; // stm graph
	nfa_states.push_back({ {}, false }); // initial state
	auto helper = [&](auto& self, const regex& r, state_index start, state_index end) -> void {
		switch(r.type) {
			case regex::CHAR: {
				nfa_states[start].edges.push_back({ end, r.c });
				break;
			}
			case regex::CONCAT: {
				state_index curr_start = start;
				for(size_t i = 0; i < r.children.size(); i++) {
					state_index curr_end = (i == r.children.size() - 1) ? end : nfa_states.size();
					if(i != r.children.size() - 1) {
						nfa_states.push_back({ {}, false });
					}
					self(self, r.children[i], curr_start, curr_end);
					curr_start = curr_end;
				}
				break;
			}
			case regex::ALTERNATE: {
				for(const auto& child : r.children) {
					state_index child_start = nfa_states.size();
					state_index child_end = nfa_states.size() + 1;
					nfa_states.push_back({ {}, false });
					nfa_states.push_back({ {}, false });
					nfa_states[start].edges.push_back({ child_start, 0 }); // epsilon transition
					self(self, child, child_start, child_end);
					nfa_states[child_end].edges.push_back({ end, 0 }); // epsilon transition
				}
				break;
			}
			case regex::KLEENE_STAR: {
				state_index loop_start = nfa_states.size();
				state_index loop_end = nfa_states.size() + 1;
				nfa_states.push_back({ {}, false });
				nfa_states.push_back({ {}, false });
				nfa_states[start].edges.push_back({ end, 0 }); // epsilon transition to end
				nfa_states[start].edges.push_back({ loop_start, 0 }); // epsilon transition to loop start
				self(self, r.children[0], loop_start, loop_end);
				nfa_states[loop_end].edges.push_back({ loop_start, 0 }); // epsilon transition back to loop start
				nfa_states[loop_end].edges.push_back({ end, 0 }); // epsilon transition to end
				break;
			}
			case regex::PLUS: {
				state_index loop_start = nfa_states.size();
				state_index loop_end = nfa_states.size() + 1;
				nfa_states.push_back({ {}, false });
				nfa_states.push_back({ {}, false });
				nfa_states[start].edges.push_back({ loop_start, 0 }); // epsilon transition to loop start
				self(self, r.children[0], start, loop_start);
				self(self, r.children[0], loop_start, loop_end);
				nfa_states[loop_end].edges.push_back({ loop_start, 0 }); // epsilon transition back to loop start
				nfa_states[loop_end].edges.push_back({ end, 0 }); // epsilon transition to end
				break;
			}
		}
	};
	for(lexical_grammar::rule& r : lg.rules) {
		nfa_states.push_back({ {}, false });
		nfa_states.push_back({ {}, true });
		state_index start_state = nfa_states.size() - 2;
		state_index end_state = nfa_states.size() - 1;
		nfa_states[0].edges.push_back({ start_state, 0 }); // epsilon transition from root to start
		helper(helper, r.regex_pattern, start_state, end_state);
	}
	// print nfa states for debugging
	ALEX_DEBUG_PRINTF("NFA States:\n");
	for (size_t i = 0; i < nfa_states.size(); i++) {
		ALEX_DEBUG_PRINTF("State %zu%s:\n", i, nfa_states[i].is_accepting ? " (accepting)" : "");
		for (const auto& e : nfa_states[i].edges) {
			if (e.via_char == 0) {
				ALEX_DEBUG_PRINTF("  --ε--> State %u\n", e.to_state);
			}
			else {
				ALEX_DEBUG_PRINTF("  --'%c'--> State %u\n", e.via_char, e.to_state);
			}
		}
	}
	// step 2: convert NFA to DFA
	using dfa_state_set = std::vector<state_index>;
	std::set<dfa_state_set> dfa_states;
	struct dfa_state {
		std::map<char, dfa_state_set> transitions;
		bool is_accepting=false;
		bool is_root = false;
	};
	std::map<dfa_state_set, dfa_state> dfa_state_map;
	// find initial DFA state
	// epsilon closure of NFA state 0
	auto epsilon_closure = [&](const dfa_state_set& states)->dfa_state_set {
		dfa_state_set closure = states;
		std::set<state_index> visited(states.begin(), states.end());
		std::vector<state_index> stack(states.begin(), states.end());
		while(!stack.empty()) {
			state_index curr = stack.back();
			stack.pop_back();
			for(const auto& e : nfa_states[curr].edges) {
				if(e.via_char == 0 && visited.find(e.to_state) == visited.end()) {
					visited.insert(e.to_state);
					closure.push_back(e.to_state);
					stack.push_back(e.to_state);
				}
			}
		}
		return closure;
	};
	dfa_state_set initial_dfa_state = epsilon_closure({ 0 });
	dfa_state_map[initial_dfa_state].is_root = true;
	std::vector<dfa_state_set> dfa_state_queue;
	dfa_state_queue.push_back(initial_dfa_state);
	while(!dfa_state_queue.empty()) {
		dfa_state_set curr_dfa_state = dfa_state_queue.back();
		dfa_state_queue.pop_back();
		if (dfa_states.contains(curr_dfa_state)) {
			continue; // already processed
		}
		dfa_states.insert(curr_dfa_state);
		// check if current DFA state is accepting
		for(state_index nfa_state_idx : curr_dfa_state) {
			if(nfa_states[nfa_state_idx].is_accepting) {
				dfa_state_map[curr_dfa_state].is_accepting = true;
				break;
			}
		}
		// find all possible transitions from curr_dfa_state
		std::set<char> transition_chars;
		for(state_index nfa_state_idx : curr_dfa_state) {
			for(const auto& e : nfa_states[nfa_state_idx].edges) {
				if(e.via_char != 0) {
					transition_chars.insert(e.via_char);
				}
			}
		}
		for(char c : transition_chars) {
			dfa_state_set next_nfa_states;
			for(state_index nfa_state_idx : curr_dfa_state) {
				for(const auto& e : nfa_states[nfa_state_idx].edges) {
					if(e.via_char == c) {
						next_nfa_states.push_back(e.to_state);
					}
				}
			}
			next_nfa_states = epsilon_closure(next_nfa_states);
			dfa_state_map[curr_dfa_state].transitions[c] = next_nfa_states;
			if (dfa_states.find(next_nfa_states) == dfa_states.end()) {
				dfa_state_queue.push_back(next_nfa_states);
			}
		}
	}
	// print DFA states for debugging
	ALEX_DEBUG_PRINTF("DFA States:\n");
	for(auto& [state_set, dfa_st] : dfa_state_map) {
		ALEX_DEBUG_PRINTF("DFA State { ");
		for(auto s : state_set) {
			ALEX_DEBUG_PRINTF("%u ", s);
		}
		ALEX_DEBUG_PRINTF("}%s%s:\n", dfa_st.is_accepting ? " (accepting)" : "", dfa_st.is_root ? " (root)" : "");
		for(auto& [c, next_state_set] : dfa_st.transitions) {
			ALEX_DEBUG_PRINTF("  --'%c'--> { ", c);
			for(auto s : next_state_set) {
				ALEX_DEBUG_PRINTF("%u ", s);
			}
			ALEX_DEBUG_PRINTF("}\n");
		}
	}
	// step 3: reduce DFA states to unique indices
	struct reduced_dfa_state {
		std::map<char, state_index> transitions;
		bool is_accepting = false;
		bool is_root = false;
	};
	std::map<dfa_state_set, state_index> dfa_state_indices;
	for(const auto& state_set : dfa_states) {
		state_index idx = dfa_state_indices.size();
		dfa_state_indices[state_set] = idx;
	}
	std::vector<reduced_dfa_state> reduced_dfa_states;
	// create transitions from dfa_state_map
	for (const auto& state_set : dfa_states) {
		reduced_dfa_states.push_back({ {}, dfa_state_map[state_set].is_accepting, dfa_state_map[state_set].is_root});
		for (auto& [c, next_state_set] : dfa_state_map[state_set].transitions) {
			reduced_dfa_states.back().transitions[c] = dfa_state_indices[next_state_set];
		}
	}
	// print reduced DFA states for debugging
	ALEX_DEBUG_PRINTF("Reduced DFA States:\n");
	for(auto i = 0; i < reduced_dfa_states.size(); i++) {
		ALEX_DEBUG_PRINTF("Reduced DFA State %u%s%s:\n", i, reduced_dfa_states[i].is_accepting ? " (accepting)" : "", reduced_dfa_states[i].is_root ? " (root)" : "");
		for(auto& [c, next_state_idx] : reduced_dfa_states[i].transitions) {
			ALEX_DEBUG_PRINTF("  --'%c'--> State %u\n", c, next_state_idx);
		}
	}
	// step 4: create equivalence classes for DFA minimization
	struct equivalence_class {
		std::set<state_index> states;
	};
	std::vector<equivalence_class> equivalence_classes_vec;
	std::map<state_index, state_index> equivalence_classes;
	// initial equivalence classes: accepting and non-accepting
	equivalence_classes_vec.resize(2);
	for(int i = 0; i < reduced_dfa_states.size(); i++) {
		if(reduced_dfa_states[i].is_accepting) {
			equivalence_classes_vec[0].states.insert(i);
			equivalence_classes[i] = 0; // accepting class
		} else {
			equivalence_classes_vec[1].states.insert(i);
			equivalence_classes[i] = 1; // non-accepting class
		}
	}

	while (true) {
		std::vector<equivalence_class> new_equivalence_classes;
		for (const auto& eq_class : equivalence_classes_vec) {
			
			std::map<std::map<char, state_index>, std::set<state_index>> partition_map;
			for (auto& state : eq_class.states) {
				std::map<char, state_index> transition_signature;
				for (char c = 0; c < 127; c++) {
					if (reduced_dfa_states[state].transitions.count(c)) {
						transition_signature[c] = equivalence_classes[reduced_dfa_states[state].transitions[c]];
					}
				}
				partition_map[transition_signature].insert(state);
			}
			for (auto& [signature, states_set] : partition_map) {
				new_equivalence_classes.push_back({ states_set });

				for(auto s : states_set) {
					equivalence_classes[s] = new_equivalence_classes.size() - 1;
				}
			}
		}
		if(equivalence_classes_vec.size() == new_equivalence_classes.size()) {
			break; // no change
		}
		equivalence_classes_vec = std::move(new_equivalence_classes);
	}
	//print equivalence classes for debugging
	for(auto i = 0; i < equivalence_classes_vec.size(); i++) {
		ALEX_DEBUG_PRINTF("Equivalence Class %u: { ", i);
		for(auto s : equivalence_classes_vec[i].states) {
			ALEX_DEBUG_PRINTF("%u ", s);
		}
		ALEX_DEBUG_PRINTF("}\n");
	}

	//step 5: build minimized DFA
	std::vector<reduced_dfa_state> minimized_dfa_states;
	for (const auto& eq_class : equivalence_classes_vec) {
		minimized_dfa_states.push_back({ {}, false });
		for (auto s : eq_class.states) {
			for (auto& [c, next_state_idx] : reduced_dfa_states[s].transitions) {
				minimized_dfa_states.back().transitions[c] = equivalence_classes[next_state_idx];
			}
			if(state_index idx = equivalence_classes[s]; reduced_dfa_states[s].is_accepting) {
				minimized_dfa_states.back().is_accepting = true;
			}
			if(state_index idx = equivalence_classes[s]; reduced_dfa_states[s].is_root) {
				minimized_dfa_states.back().is_root = true;
			}
		}
	}

	//print minimized DFA states for debugging
	ALEX_DEBUG_PRINTF("Minimized DFA States:\n");
	for(auto i = 0; i < minimized_dfa_states.size(); i++) {
		ALEX_DEBUG_PRINTF("Minimized DFA State %u%s%s:\n", i, minimized_dfa_states[i].is_accepting ? " (accepting)" : "", minimized_dfa_states[i].is_root ? " (root)" : "");
		for(auto& [c, next_state_idx] : minimized_dfa_states[i].transitions) {
			ALEX_DEBUG_PRINTF("  --'%c'--> State %u\n", c, next_state_idx);
		}
	}

	// step 6: calculate compressed transition table
	// state -> base, default
	// base[state] + input -> next, check
	struct compressed_transition {
		int start_state = 0;
		int trap_state = -1;
		std::vector<int> base; // index to next/check
		std::vector<int> _default; // value to use if check doesn't match
		std::vector<bool> accepting; // is state accepting
		std::vector<int> next; // next state to transition to from base + input
		std::vector<int> check; // next is only valid if check matches current state
		std::vector<int> char_map; // map input char to index in next/check
	};
	compressed_transition ct;
	// calculate insertion order (states with more transitions first)
	std::vector<size_t> insertion_order;
	for (size_t i = 0; i < minimized_dfa_states.size(); i++) {
		insertion_order.push_back(i);
	}
	std::sort(insertion_order.begin(), insertion_order.end(), [&](size_t a, size_t b) {
		return minimized_dfa_states[a].transitions.size() > minimized_dfa_states[b].transitions.size();
	});
	// calculate char map
	ct.char_map.resize(128, -1);
	std::set<char> all_chars;
	for (size_t i = 0; i < minimized_dfa_states.size(); i++) {
		size_t state_idx = insertion_order[i];
		for (auto& [c, _] : minimized_dfa_states[state_idx].transitions) {
			all_chars.insert(c);
		}
	}
	int char_map_idx = 0;
	std::vector<char> all_chars_vec(all_chars.begin(), all_chars.end());
	std::ranges::sort(all_chars_vec);
	for (char c : all_chars_vec) {
		ct.char_map[c] = char_map_idx++;
	}
	/*for (size_t i = 0; i < minimized_dfa_states.size(); i++) {
		size_t state_idx = insertion_order[i];
		for(auto& [c, _] : minimized_dfa_states[state_idx].transitions) {
			if(ct.char_map[c] == -1) {
				ct.char_map[c] = char_map_idx++;
			}
		}
	}*/
	ct.base.resize(minimized_dfa_states.size(),-1);
	ct._default.resize(minimized_dfa_states.size(),-1);
	ct.accepting.resize(minimized_dfa_states.size(),-1);
	for(size_t i = 0; i < minimized_dfa_states.size(); i++) {
		size_t state_idx = insertion_order[i];
		// get smallest and largest input char
		char smallest_c = 127;
		char largest_c = 0;
		if(minimized_dfa_states[state_idx].is_root) {
			ct.start_state = state_idx;
		}
		ct.accepting[state_idx] = minimized_dfa_states[state_idx].is_accepting;
		if (minimized_dfa_states[state_idx].transitions.empty()) {
			ct.base[state_idx] = 0;
			continue;
		}
		for (auto& [c, _] : minimized_dfa_states[state_idx].transitions) {
			if (ct.char_map[c] < smallest_c) smallest_c = ct.char_map[c];
			if (ct.char_map[c] > largest_c) largest_c = ct.char_map[c];
		}
		// brute force all possible bases to find one that fits
		for (int base_candidate = -smallest_c; ; base_candidate++) {
			bool fits = true;
			for (auto& [c, _] : minimized_dfa_states[state_idx].transitions) {
				while(base_candidate + ct.char_map[c] >= (int)ct.next.size()) {
					ct.next.push_back(-1); // invalid
					ct.check.push_back(-1); // invalid
				}
				if (ct.check[base_candidate + ct.char_map[c]] != -1) {
					fits = false;
					break;
				}
			}
			if(fits) {
				ct.base[state_idx] = base_candidate;
				break;
			}
		}
		for (auto& [c, _] : minimized_dfa_states[state_idx].transitions) {
			ct.next[ct.base[state_idx] + ct.char_map[c]] = minimized_dfa_states[state_idx].transitions[c];
			ct.check[ct.base[state_idx] + ct.char_map[c]] = state_idx;
		}
	}

	// print compressed transition table for debugging
	ALEX_DEBUG_PRINTF("Compressed Transition Table:\n");
	ALEX_DEBUG_PRINTF("Start State: %d\n", ct.start_state);
	ALEX_DEBUG_PRINTF("Trap State: %d\n", ct.trap_state);
	for(size_t i = 0; i < minimized_dfa_states.size(); i++) {
		ALEX_DEBUG_PRINTF("State %zu: base=%d, default=%d, accepting=%s\n", i, ct.base[i], ct._default[i], ct.accepting[i] ? "true": "false");
	}
	for(size_t i = 0; i < ct.next.size(); i++) {
		ALEX_DEBUG_PRINTF("Index %zu: next=%d, check=%d\n", i, ct.next[i], ct.check[i]);
	}
	for(size_t i = 0; i < ct.char_map.size(); i++) {
		if (ct.char_map[i] == -1) continue;
		ALEX_DEBUG_PRINTF("Char %c: mapped to %d\n", (char)i, ct.char_map[i]);
	}

	// step 7: create compact table so we only work with a single contiguos memory location
	// improves potential cache-associativity problems and is better citizen for other processes running on the same core
	struct stm_compact {
		int start_state;
		int trap_state;
		std::vector<int> data;
		int states;
		int transitions;

		int* base() {
			return data.data();
		}
		int* _default() {
			return data.data() + states;
		}
		int* accepting() {
			return data.data() + states * 2;
		}
		int* next() {
			return data.data() + states * 3;
		}
		int* check() {
			return data.data() + states * 3 + transitions;
		}
		int* char_map() {
			return data.data() + states * 3 + transitions*2;
		}
		size_t size() {
			return 4 + 4 + data.size() * 4 + 4 + 4;
		}
	};
	stm_compact compact;
	compact.start_state = ct.start_state;
	compact.trap_state = ct.trap_state;
	compact.states = ct.base.size();
	compact.transitions = ct.next.size();
	compact.data.append_range(ct.base);
	compact.data.append_range(ct._default);
	compact.data.append_range(ct.accepting);
	compact.data.append_range(ct.next);
	compact.data.append_range(ct.check);
	compact.data.append_range(ct.char_map);

	return compact;
}
struct lex_buffer {
	uint16_t count = 0;
	std::array<int, 128> token;
	std::array<size_t, 128> src_buffer_index;
};
void process_stm(auto& stm, const std::string& input, lex_buffer& dst) {
	ZoneScopedS(20);

	int current_state = stm.start_state;

	int S = stm.states;
	int T = stm.transitions;

	auto* base = stm.base();
	auto* _default = stm._default();
	auto* accepting = stm.accepting();
	auto* next = stm.next();
	auto* check = stm.check();
	auto* char_map = stm.char_map();

	const char* input_base = input.data();
	size_t input_size = input.size();

	int last_token_end = 0;
	int next_state = current_state;
	bool should_continue = true;
	int i;
	for(i = 0; should_continue & (i < input_size); i++) [[likely]] {
		char c = input_base[i];
		char cm = char_map[c];
		ALEX_DEBUG_PRINTF("State: '%d' ", current_state);
		ALEX_DEBUG_PRINTF("Input char: '%c'\n", c);
		int index = base[current_state] + cm;
		bool index_invalid = index < 0 | index >= T | (check[index] != current_state);
		std::array<int, 2> candidates = {
			next[index],
			_default[current_state]
		};
		next_state = candidates[index_invalid];
		dst.token[dst.count] = accepting[current_state];
		dst.src_buffer_index[dst.count] = i;
		bool is_trap_state = next_state == stm.trap_state;

		candidates[0] = next_state;
		candidates[1] = stm.start_state;
		next_state = candidates[is_trap_state];

		bool push_token = bool(accepting[current_state]) & is_trap_state;
		dst.count += push_token;
		i -= push_token;
		if (push_token) {
			ALEX_DEBUG_PRINTF("pushing token\n");
		}

		should_continue = !(is_trap_state & !push_token & (dst.count < dst.token.max_size()));
		current_state = next_state;
	}
	if (accepting[current_state]) {
		dst.token[dst.count] = accepting[current_state];
		dst.src_buffer_index[dst.count] = i;
		dst.count++;
	}
}
int main() {
	{
		ZoneScoped;
		std::this_thread::sleep_for(std::chrono::seconds{ 1 });
	}
	{ // test1
		auto result = parse_regex("a(b|c)*d");
		print_regex(result);
		lexical_grammar lg;
		lg.rules.push_back({ result, "TOKEN_ABC" });
		reg2stm(lg);
	}
	{ // test2
		lexical_grammar lg;
		lg.rules.push_back({ parse_regex("if"), ""});
		lg.rules.push_back({ parse_regex("then"), ""});
		lg.rules.push_back({ parse_regex("else"), ""});
		lg.rules.push_back({ parse_regex("( |\t|\n)+"), ""}); // accept all whitespace
		lg.rules.push_back({ parse_regex("\"(a|b|c|d|e|f|g|h|i|j|k|l|m|n|o|p|q|r|s|t|u|v|w|x|y|z| )*\""), ""}); // string literal
		auto stm = reg2stm(lg);

		std::string input = "if then else    \t\t  \"here we go\"";
		for (int i = 0; i < 1; ++i) {
			lex_buffer buf;
			buf.count = 0;
			process_stm(stm, input, buf);
			printf("Processed %zu tokens\n", buf.count);
			int prev_idx = 0;
			for (int i = 0; i < buf.count; ++i) {
				std::cout << "token " << i << ": " << std::string_view(input.data() + prev_idx, buf.src_buffer_index[i] - prev_idx) << std::endl;
				prev_idx = buf.src_buffer_index[i];
			}
		}

		printf("sizeof stm: %zu\n", stm.size());
	}
	return 0;
}
