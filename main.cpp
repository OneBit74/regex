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
#ifdef NDEBUG
#define ALEX_DEBUG_PRINTF(...)
#endif

regex parse_regex(const std::string& pattern) {
	ZoneScoped;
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
		uint16_t token_type;
	};
	std::vector<rule> rules;
};

// Convert regex patterns in lexical grammar to state machine
auto reg2stm(lexical_grammar& lg) {
	ZoneScoped;
	// step 1: build NFA from regex patterns
	// root state == 0
	using state_index = uint32_t;
	struct edge {
		state_index to_state;
		char via_char; // use 0 for epsilon transition
	};
	struct nfa_state {
		std::vector<edge> edges;
		uint64_t is_accepting = 0;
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
		nfa_states.push_back({ {}, r.token_type });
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
		uint64_t is_accepting=0;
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
				dfa_state_map[curr_dfa_state].is_accepting = nfa_states[nfa_state_idx].is_accepting;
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
		uint64_t is_accepting = 0;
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
	std::map<uint64_t, std::set<state_index>> accepting2eqc;
	for (int i = 0; i < reduced_dfa_states.size(); i++) {
		accepting2eqc[reduced_dfa_states[i].is_accepting].insert(i);
	}
	for (auto& [accepting, states] : accepting2eqc) {
		for (auto& state : states) {
			equivalence_classes[state] = equivalence_classes_vec.size();
		}
		equivalence_classes_vec.push_back({ states });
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
				minimized_dfa_states.back().is_accepting = reduced_dfa_states[s].is_accepting;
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
		using offset_t = uint16_t;
		using state_t = uint8_t;
		using result_t = uint8_t;
		state_t trap_state = 0; // stays 0
		state_t start_state = 1;
		std::vector<offset_t> _base; // index to next/check
		std::vector<state_t> __default; // value to use if check doesn't match
		std::vector<result_t> _accepting; // is state accepting
		std::vector<state_t> _next; // next state to transition to from base + input
		std::vector<state_t> _check; // next is only valid if check matches current state
		std::array<uint8_t, 255> _char_map; // map input char to index in next/check
		auto states() {
			return _base.size();
		}
		auto transitions() {
			return _next.size();
		}
		auto* base() {
			return _base.data();
		}
		auto* _default() {
			return __default.data();
		}
		auto* accepting() {
			return _accepting.data();
		}
		auto* next() {
			return _next.data();
		}
		auto* check() {
			return _check.data();
		}
		uint8_t* char_map() {
			return _char_map.data();
		}
		size_t size() {
			return _base.size() * sizeof(offset_t) + __default.size() * sizeof(state_t) + _accepting.size() * sizeof(result_t) + _next.size() * sizeof(state_t) + _check.size() * sizeof(state_t) + _char_map.size();
		}
	};
	compressed_transition ct;
	// calculate char map
	memset(ct.char_map(), 255, 255);
	std::set<uint8_t> all_chars;
	for (size_t i = 0; i < minimized_dfa_states.size(); i++) {
		for (auto& [c, _] : minimized_dfa_states[i].transitions) {
			all_chars.insert(c);
		}
	}
	// if characters always appear on transitions together, we can map them to the same character-class
	std::array<std::set<unsigned char>, 256> appear_together;
	for (auto c1 : all_chars) {
		appear_together[c1].insert(c1);
		for (auto c2 : all_chars) {
			bool is_same = true;
			for (size_t i = 0; i < minimized_dfa_states.size(); i++) {
				auto iter_c1 = minimized_dfa_states[i].transitions.find(c1);
				auto iter_c2 = minimized_dfa_states[i].transitions.find(c2);
				bool contained_c1 = iter_c1 != minimized_dfa_states[i].transitions.end();
				bool contained_c2 = iter_c2 != minimized_dfa_states[i].transitions.end();
				is_same &= (contained_c1 == contained_c2 && (!contained_c1 || iter_c1->second == iter_c2->second));
				if (!is_same)break;
			}
			if (is_same) {
				appear_together[c1].insert(c2);
				appear_together[c2].insert(c1);
			}
		}
	}
	std::set<std::set<unsigned char>> character_classes;
	for (auto& s : appear_together)character_classes.insert(s);
	int char_map_idx = 0;

	for (auto& cclass : character_classes) {
		if (cclass.empty())continue;
		for (unsigned char c : cclass) {
			ct.char_map()[c] = char_map_idx;
		}
		char_map_idx++;
	}
	// calculate insertion order 
	std::vector<size_t> insertion_order;
	std::vector<std::set<unsigned char>> transition_set;
	transition_set.resize(minimized_dfa_states.size());
	for (size_t i = 0; i < minimized_dfa_states.size(); i++) {
		insertion_order.push_back(i);
		for (auto& [c, _] : minimized_dfa_states[i].transitions) {
			transition_set[i].insert(ct.char_map()[c]);
		}
	}
	std::sort(insertion_order.begin(), insertion_order.end(), [&](size_t a, size_t b) {
		if (transition_set[a].empty() != transition_set[b].empty()) return transition_set[a].empty() < transition_set[b].empty();
		if (transition_set[a].empty())return false;
		auto la = *transition_set[a].begin();
		auto lb = *transition_set[b].begin();
		return la < lb;
	});

	/* naiive method: assign all used characters, maintain lexical ordering (because e.g. abc are often used together, so index space will be less fragmented)
	std::vector<char> all_chars_vec(all_chars.begin(), all_chars.end());
	std::ranges::sort(all_chars_vec);
	for (char c : all_chars_vec) {
		ct.char_map()[c] = char_map_idx++;
	}*/
	
	/*for (size_t i = 0; i < minimized_dfa_states.size(); i++) {
		size_t state_idx = insertion_order[i];
		for(auto& [c, _] : minimized_dfa_states[state_idx].transitions) {
			if(ct.char_map[c] == -1) {
				ct.char_map[c] = char_map_idx++;
			}
		}
	}*/
	ct._base.resize(minimized_dfa_states.size()+1,0);
	ct.__default.resize(minimized_dfa_states.size()+1,0);
	ct._accepting.resize(minimized_dfa_states.size()+1,0);
	for(size_t i = 0; i < minimized_dfa_states.size(); i++) {
		size_t state_idx = insertion_order[i];
		size_t table_state_idx = state_idx + 1; // first state is trap state
		// get smallest and largest input char
		char smallest_c = 255;
		char largest_c = 0;
		if(minimized_dfa_states[state_idx].is_root) {
			ct.start_state = table_state_idx;
		}
		ct._accepting[table_state_idx] = minimized_dfa_states[state_idx].is_accepting;
		if (minimized_dfa_states[state_idx].transitions.empty()) {
			ct._base[table_state_idx] = 0;
			continue;
		}
		for (auto& [c, _] : minimized_dfa_states[state_idx].transitions) {
			if (ct._char_map[c] < smallest_c) smallest_c = ct._char_map[c];
			if (ct._char_map[c] > largest_c) largest_c = ct._char_map[c];
		}
		// brute force all possible bases to find one that fits
		for (int base_candidate = 0; ; base_candidate++) {
			bool fits = true;
			for (auto& [c, _] : minimized_dfa_states[state_idx].transitions) {
				while(base_candidate + ct._char_map[c] >= (int)ct._next.size()) {
					ct._next.push_back(0); // invalid
					ct._check.push_back(0); // invalid
				}
				if (ct._check[base_candidate + ct._char_map[c]] != 0) {
					fits = false;
					break;
				}
			}
			if(fits) {
				ct._base[table_state_idx] = base_candidate;
				break;
			}
		}
		for (auto& [c, _] : minimized_dfa_states[state_idx].transitions) {
			ct._next[ct._base[table_state_idx] + ct._char_map[c]] = minimized_dfa_states[state_idx].transitions[c]+1;
			ct._check[ct._base[table_state_idx] + ct._char_map[c]] = table_state_idx;
		}
	}

	// print compressed transition table for debugging
	ALEX_DEBUG_PRINTF("Compressed Transition Table:\n");
	ALEX_DEBUG_PRINTF("Start State: %d\n", ct.start_state);
	ALEX_DEBUG_PRINTF("Trap State: %d\n", ct.trap_state);
	for(size_t i = 0; i < ct._base.size(); i++) {
		ALEX_DEBUG_PRINTF("State %zu: base=%d, default=%d, accepting=%d\n", i, ct.base()[i], ct._default()[i], ct.accepting()[i]);
	}
	for(size_t i = 0; i < ct._next.size(); i++) {
		ALEX_DEBUG_PRINTF("Index %zu: next=%d, check=%d\n", i, ct.next()[i], ct.check()[i]);
	}
	for(size_t i = 0; i < ct._char_map.size(); i++) {
		if (ct._char_map[i] == 255) continue;
		ALEX_DEBUG_PRINTF("Char %c: mapped to %d\n", (char)i, ct.char_map()[i]);
	}


	return ct;
}
struct lex_buffer {
	uint16_t count = 0;
	std::array<int, 128> token;
	std::array<size_t, 128> src_buffer_index;
};
void process_stm(auto& stm, const std::string& input, lex_buffer& dst) {
	ZoneScopedS(2);


	auto S = stm.states();
	auto T = stm.transitions();

	auto* base = stm.base();
	auto* _default = stm._default();
	auto* accepting = stm.accepting();
	auto* next = stm.next();
	auto* check = stm.check();
	auto* char_map = stm.char_map();

	const char* input_base = input.data();
	size_t input_size = input.size();

	uint64_t last_token_end = 0;
	using state_t = std::decay_t<decltype(stm)>::state_t;
	state_t current_state = stm.start_state;
	state_t next_state = current_state;
	bool should_continue = true;
	uint64_t i;
	for(i = 0; should_continue & (i < input_size); i++) [[likely]] {
		uint8_t c = input_base[i];
		uint8_t cm = char_map[c];
		ALEX_DEBUG_PRINTF("State: '%d' ", current_state);
		ALEX_DEBUG_PRINTF("Input char: '%c'\n", c);
		auto index = base[current_state] + cm;
		bool index_invalid = index >= T | (check[index] != current_state);
		state_t candidates[2] = {
			next[index],
			_default[current_state]
		};
		next_state = candidates[index_invalid];
		dst.token[dst.count] = accepting[current_state];
		dst.src_buffer_index[dst.count] = i;
		bool is_trap_state = next_state == 0;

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
		ALEX_DEBUG_PRINTF("pushing token\n");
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
		lg.rules.push_back({ result, 0});
		auto stm = reg2stm(lg);
		printf("sizeof stm: %zu\n", stm.size());
	}
	{ // test2
		enum TOKEN {
			IF=1, THEN, ELSE, WS, STRING
		};
		lexical_grammar lg;
		lg.rules.push_back({ parse_regex("if"), IF });
		lg.rules.push_back({ parse_regex("then"), THEN});
		lg.rules.push_back({ parse_regex("else"), ELSE});
		lg.rules.push_back({ parse_regex("( |\t|\n)+"), WS}); // accept all whitespace
		lg.rules.push_back({ parse_regex("\"(a|b|c|d|e|f|g|h|i|j|k|l|m|n|o|p|q|r|s|t|u|v|w|x|y|z| )*\""), STRING}); // string literal
		auto stm = reg2stm(lg);

		std::string input = "if then else    \t\t  \"here we go\"";
		for (int i = 0; i < 1000; ++i) {
			lex_buffer buf;
			buf.count = 0;
			process_stm(stm, input, buf);
			ALEX_DEBUG_PRINTF("Processed %zu tokens\n", buf.count);
			int prev_idx = 0;
			for (int i = 0; i < buf.count; ++i) {
				std::cout << "token " << i << ": " << buf.token[i] << " \"" << std::string_view(input.data() + prev_idx, buf.src_buffer_index[i] - prev_idx) << "\"" << std::endl;
				prev_idx = buf.src_buffer_index[i];
			}
		}

		printf("sizeof stm: %zu\n", stm.size());
	}
	return 0;
}
