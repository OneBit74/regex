#pragma once
#include <vector>
#include <random>
#include <sstream>
#include <fstream>
#include <limits>
#include <stdexcept>
#include <string>
#include <iostream>
#include <set>
#include <map>
#include <algorithm>
#include <tracy/tracy/Tracy.hpp>
namespace alex {
struct regex {
	// Abstract syntax tree for regex
	enum type_t {
		CHAR,
		CONCAT,
		ALTERNATE,
		KLEENE_STAR,
		PLUS,
		OPTIONAL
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
			if(cur == '?') {
				if(ret.children.empty()) {
					// Error handling for invalid regex can be added here
					throw std::runtime_error("Invalid regex: '?' cannot be the first character");
				} else {
					regex optional_regex{ regex::OPTIONAL };
					optional_regex.children.push_back(std::move(ret.children.back()));
					ret.children.back() = std::move(optional_regex);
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
struct dfa_edge {
	uint64_t to_state;
	uint64_t pushing_token = 0;
	// 0 means no token pushed
	// 1 means error token pushed
	// >1 means normal token pushed
	bool operator==(const dfa_edge& other) const {
		return to_state == other.to_state && pushing_token == other.pushing_token;
	}
	bool operator<(const dfa_edge& other) const {
		if (to_state != other.to_state) return to_state < other.to_state;
		return pushing_token < other.pushing_token;
	}
};
struct dfa_state {
	std::map<unsigned char, dfa_edge> transitions;
	uint64_t accepting_token = 0;
	bool is_root = false;
	bool is_initial = false;
	std::set<uint64_t> nfa_states;
};

struct nfa_edge {
	uint64_t to_state;
	char via_char; // use 0 for epsilon transition
};
struct nfa_state {
	std::vector<nfa_edge> edges;
	uint64_t accepting_token = 0;
};
// step 1: build NFA from regex patterns
// root state == 0
std::vector<nfa_state> make_nfa(lexical_grammar& lg) {
	using state_index = uint64_t;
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
			case regex::OPTIONAL: {
				nfa_states[start].edges.push_back({ end, 0 }); // epsilon transition to end
				self(self, r.children[0], start, end);
				break;
			}
		}
	};
	for(lexical_grammar::rule& r : lg.rules) {
		nfa_states.push_back({ {}, false });
		nfa_states.push_back({ {}, r.token_type });
		state_index state_start = nfa_states.size() - 2;
		state_index end_state = nfa_states.size() - 1;
		nfa_states[0].edges.push_back({ state_start, 0 }); // epsilon transition from root to start
		helper(helper, r.regex_pattern, state_start, end_state);
	}
	// print nfa states for debugging
	ALEX_DEBUG_PRINTF("NFA States:\n");
	for (size_t i = 0; i < nfa_states.size(); i++) {
		ALEX_DEBUG_PRINTF("State %zu%s:\n", i, nfa_states[i].accepting_token ? " (accepting)" : "");
		for (const auto& e : nfa_states[i].edges) {
			if (e.via_char == 0) {
				ALEX_DEBUG_PRINTF("  --ε--> State %u\n", e.to_state);
			}
			else {
				ALEX_DEBUG_PRINTF("  --'%c'--> State %u\n", e.via_char, e.to_state);
			}
		}
	}
	return nfa_states;
}

std::vector<dfa_state> make_dfa_from_nfa(const std::vector<nfa_state>& nfa_states, bool ridfa=false) {
	using state_index = uint64_t;
	using dfa_state_set = std::vector<state_index>;
	struct dfa_state_set_state {
		std::map<unsigned char, dfa_state_set> transitions;
		uint64_t accepting_token = 0;
		bool is_root = false;
		bool is_initial = false;
	};
	struct dfa {
		std::set<dfa_state_set> dfa_states;
		std::map<dfa_state_set, dfa_state_set_state> dfa_state_map;
	};
	// find initial DFA state
	// epsilon closure of NFA state 0
	auto epsilon_closure = [&nfa_states](const dfa_state_set& states)->dfa_state_set {
		dfa_state_set closure = states;
		std::set<state_index> visited(states.begin(), states.end());
		std::vector<state_index> stack(states.begin(), states.end());
		while(!stack.empty()) {
			state_index curr = stack.back();
			stack.pop_back();
			for(const auto& e : nfa_states[curr].edges) {
				if(e.via_char == 0 && !visited.contains(e.to_state)) {
					visited.insert(e.to_state);
					closure.push_back(e.to_state);
					stack.push_back(e.to_state);
				}
			}
		}
		return closure;
	};

	auto powerset = [&](dfa a, std::vector<dfa_state_set> queue) -> dfa {
		auto& [dfa_states, dfa_state_map] = a;
		while(!queue.empty()) {
			dfa_state_set curr_dfa_state = queue.back();
			queue.pop_back();
			if (dfa_states.contains(curr_dfa_state)) {
				continue; // already processed
			}
			dfa_states.insert(curr_dfa_state);
			// check if current DFA state is accepting
			for(state_index nfa_state_idx : curr_dfa_state) {
				if(nfa_states[nfa_state_idx].accepting_token) {
					dfa_state_map[curr_dfa_state].accepting_token = nfa_states[nfa_state_idx].accepting_token;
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
					queue.push_back(next_nfa_states);
				}
			}
		}
		return a;
	};
	dfa initial_dfa;

	dfa_state_set initial_dfa_state = epsilon_closure({ 0 });
	initial_dfa.dfa_state_map[initial_dfa_state].is_root = true;
	initial_dfa.dfa_state_map[initial_dfa_state].is_initial = true;
	std::vector<dfa_state_set> dfa_state_queue;
	dfa_state_queue.push_back(initial_dfa_state);

	initial_dfa = powerset(initial_dfa, {initial_dfa_state});
	std::map<state_index, dfa_state_set> final_nfa_partitioning;
	if (ridfa) {
		std::vector<dfa_state_set> nfa_partitioning;
		dfa_state_set initial_nfa_partition;
		for(size_t i = 0; i < nfa_states.size(); ++i) {
			initial_nfa_partition.push_back(i);
		}
		nfa_partitioning.push_back(initial_nfa_partition);
		bool partitioning_changed = true;
		dfa intermediate;
		auto reduce_epartitions = [](std::vector<dfa_state_set> epartitions_vec) -> std::vector<dfa_state_set> {
			// if an epartition is fully contained inside another, it can be removed
			for (int i = 0; i < epartitions_vec.size(); ++i) {
				for (int k = i + 1; k < epartitions_vec.size(); ++k) {
					dfa_state_set intersection;
					std::ranges::set_intersection(epartitions_vec[i], epartitions_vec[k], std::back_inserter(intersection));
					if (intersection == epartitions_vec[i]) {
						// i is contained in k, so we remove i
						std::swap(epartitions_vec[i], epartitions_vec.back());
						epartitions_vec.pop_back();
						--i;
						break;
					}
				}
			}
			return epartitions_vec;
		};
		std::vector<dfa_state_set> epartitions_vec;
		while (partitioning_changed) {
			partitioning_changed = false;
			std::set<dfa_state_set> epartitions;
			for (auto& partition : nfa_partitioning) {
				epartitions.insert(epsilon_closure(partition));
			}
			epartitions_vec = std::vector<dfa_state_set>(std::begin(epartitions), std::end(epartitions));
			for (auto& part : epartitions_vec) {
				std::ranges::sort(part);
			}
			epartitions_vec = reduce_epartitions(epartitions_vec);
			intermediate = powerset(initial_dfa, epartitions_vec);
			
			for (dfa_state_set sstate : intermediate.dfa_states) {
				std::ranges::sort(sstate);
				// check for each substate if its partition is fully contained
				// otherwise split the partition in (old_partition ∩ sstate) and (old_partition \ sstate)
				for (int i = 0; i < nfa_partitioning.size(); ++i) {
					dfa_state_set& old_partition = nfa_partitioning[i];
					dfa_state_set intersection;
					dfa_state_set difference;
					std::ranges::set_intersection(old_partition, sstate, std::back_inserter(intersection));
					std::ranges::set_difference(old_partition, sstate, std::back_inserter(difference));
					if (intersection == old_partition || difference == old_partition) continue;
					partitioning_changed = true;
					nfa_partitioning[i] = intersection;
					nfa_partitioning.push_back(difference);
				}
			}
		}
		for (dfa_state_set& epartition : epartitions_vec) {
			intermediate.dfa_state_map[epartition].is_initial = true;
			for (auto nfa_state : epartition) {
				final_nfa_partitioning[nfa_state] = epartition;
			}
		}
		initial_dfa = intermediate;
	} else {
		// since we did not include NFA states as initial states
		// every DFA state is an initial state from speculative parsing perspective
		for (auto& state : initial_dfa.dfa_states) {
			initial_dfa.dfa_state_map[state].is_initial = true; 
		}
	}
	auto& [dfa_states, dfa_state_map] = initial_dfa;
	// print DFA states for debugging
	/*
	ALEX_DEBUG_PRINTF("DFA States:\n");
	for(auto& [state_set, dfa_st] : dfa_state_map) {
		ALEX_DEBUG_PRINTF("DFA State { ");
		for(auto s : state_set) {
			ALEX_DEBUG_PRINTF("%u ", s);
		}
		ALEX_DEBUG_PRINTF("}%s%s:\n", dfa_st.accepting_token ? " (accepting)" : "", dfa_st.is_root ? " (root)" : "");
		for(auto& [c, next_state_set] : dfa_st.transitions) {
			ALEX_DEBUG_PRINTF("  --'%c'--> { ", c);
			for(auto s : next_state_set) {
				ALEX_DEBUG_PRINTF("%u ", s);
			}
			ALEX_DEBUG_PRINTF("}\n");
		}
	}*/
	// reduce DFA states to unique indices
	std::map<dfa_state_set, state_index> dfa_state_indices;
	for(const auto& state_set : dfa_states) {
		state_index idx = dfa_state_indices.size();
		dfa_state_indices[state_set] = idx;
	}
	std::vector<dfa_state> reduced_dfa_states;
	// create transitions from dfa_state_map
	for (const auto& state_set : dfa_states) {
		reduced_dfa_states.push_back(dfa_state{ {}, dfa_state_map[state_set].accepting_token, dfa_state_map[state_set].is_root, dfa_state_map[state_set].is_initial});
		for (size_t nfa_state : state_set) {
			auto iter = final_nfa_partitioning.find(nfa_state);
			if (iter == std::end(final_nfa_partitioning)) continue;
			reduced_dfa_states.back().nfa_states.insert(dfa_state_indices[iter->second]);
		}
		for (auto& [c, next_state_set] : dfa_state_map[state_set].transitions) {
			reduced_dfa_states.back().transitions[c] = { dfa_state_indices[next_state_set] };
		}
	}
	return reduced_dfa_states;
}
std::vector<dfa_state> make_minimized_dfa(std::vector<dfa_state>& dfa_states) {
	using state_index = uint64_t;
	// create equivalence classes for DFA minimization
	struct equivalence_class {
		std::set<state_index> states;
	};
	std::vector<equivalence_class> equivalence_classes_vec;
	std::map<state_index, state_index> equivalence_classes;

	// initial equivalence classes: accepting and non-accepting
	std::map<uint64_t, std::set<state_index>> accepting2eqc;
	for (int i = 0; i < dfa_states.size(); i++) {
		accepting2eqc[dfa_states[i].accepting_token].insert(i);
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
				for (unsigned char c = 0; ; c++) {
					if (dfa_states[state].transitions.count(c)) {
						transition_signature[c] = equivalence_classes[dfa_states[state].transitions[c].to_state];
					}
					if (c == 255) {
						break;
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
	//build minimized DFA
	std::vector<dfa_state> minimized_dfa_states;
	for (const auto& eq_class : equivalence_classes_vec) {
		minimized_dfa_states.push_back({ {}, false, false });
		for (auto s : eq_class.states) {
			for (auto& [c, next_state_idx] : dfa_states[s].transitions) {
				minimized_dfa_states.back().transitions[c].to_state = equivalence_classes[next_state_idx.to_state];
			}
			minimized_dfa_states.back().accepting_token = dfa_states[s].accepting_token;
			minimized_dfa_states.back().is_root |= dfa_states[s].is_root;
			minimized_dfa_states.back().is_initial |= dfa_states[s].is_initial;
			for (size_t nfa_state : dfa_states[s].nfa_states) {
				if (dfa_states[nfa_state].is_initial) {
					minimized_dfa_states.back().nfa_states.insert(equivalence_classes[nfa_state]);
				}
			}
		}
	}
	//print minimized DFA states for debugging
	ALEX_DEBUG_PRINTF("Minimized DFA States:\n");
	for(auto i = 0; i < minimized_dfa_states.size(); i++) {
		std::ostringstream nfa_states_ss;
		nfa_states_ss << "{";
		for(size_t nfa_state : minimized_dfa_states[i].nfa_states) {
			nfa_states_ss << nfa_state << " ";
		}
		nfa_states_ss << "}";
		std::string nfa_states_str = nfa_states_ss.str();
		std::ostringstream accepting_tokens_ss;
		if(minimized_dfa_states[i].accepting_token) {
			accepting_tokens_ss << "(accepting " << minimized_dfa_states[i].accepting_token << ")";
		}
		std::string accepting_tokens_str = accepting_tokens_ss.str();
		ALEX_DEBUG_PRINTF("Minimized DFA State %u%s%s%s:\n", i, minimized_dfa_states[i].accepting_token ? accepting_tokens_str.c_str() : "", minimized_dfa_states[i].is_root ? " (root)" : "", minimized_dfa_states[i].is_initial ? " (initial)" : nfa_states_str.c_str());
		for(auto& [c, next_state_idx] : minimized_dfa_states[i].transitions) {
			ALEX_DEBUG_PRINTF("  --'%c'--> State %u %u\n", c, next_state_idx.to_state, next_state_idx.pushing_token);
		}
	}
	return minimized_dfa_states;
}
auto make_character_map(const auto& dfa_states) {
	std::array<uint8_t, 256> char_map;
	// calculate char map
	memset(char_map.data(), 255, char_map.size());
	std::set<uint8_t> all_chars;
	for (size_t i = 0; i < dfa_states.size(); i++) {
		for (auto& [c, _] : dfa_states[i].transitions) {
			all_chars.insert(c);
		}
	}
	// if characters always appear on transitions together, we can map them to the same character-class
	std::array<std::set<unsigned char>, 256> appear_together;
	for (auto c1 : all_chars) {
		appear_together[c1].insert(c1);
		for (auto c2 : all_chars) {
			bool is_same = true;
			for (size_t i = 0; i < dfa_states.size(); i++) {
				auto iter_c1 = dfa_states[i].transitions.find(c1);
				auto iter_c2 = dfa_states[i].transitions.find(c2);
				bool contained_c1 = iter_c1 != dfa_states[i].transitions.end();
				bool contained_c2 = iter_c2 != dfa_states[i].transitions.end();
				is_same &= (contained_c1 == contained_c2 && (!contained_c1 || iter_c1->second.to_state == iter_c2->second.to_state));
				if (!is_same)break;
			}
			if (is_same) {
				appear_together[c1].insert(c2);
				appear_together[c2].insert(c1);
			}
		}
	}

	// create character mapping form classes that always appear on transitions together
	std::set<std::set<unsigned char>> character_classes;
	for (auto& s : appear_together)character_classes.insert(s);
	int char_map_idx = 0;

	for (auto& cclass : character_classes) {
		if (cclass.empty())continue;
		for (unsigned char c : cclass) {
			char_map[c] = char_map_idx;
		}
		char_map_idx++;
	}
	// rest of charecters are mapped to smallest available index
	for (unsigned char c = 0;; c++) {
		if (char_map[c] == 255)
			char_map[c] = char_map_idx;
		if (c == 255) break;
	}
	unsigned char max_input_char = char_map_idx;
	return char_map;
}
void make_dfa_fully_connected_bystate_accepting_on_transition(auto& dfa_states, const auto& mapped_alphabet) {
}
void make_dfa_fully_connected_by_insert_state_trap(auto& dfa_states, const auto& mapped_alphabet) {
	for (int i = 0; i < dfa_states.size(); ++i) {
		for (auto c : mapped_alphabet) {
			auto iter = dfa_states[i].transitions.find(c);
			if (iter == dfa_states[i].transitions.end()) {
				dfa_states[i].transitions[c].to_state = 0; // trapstate index
			}
			else {
				dfa_states[i].transitions[c].to_state++; // shift by 1 to account for trapstate at index 0
			}
		}
		std::set<uint64_t> new_nfa_states;
		std::ranges::transform(dfa_states[i].nfa_states, std::inserter(new_nfa_states, std::end(new_nfa_states)), [](auto s) { return s + 1; });
		dfa_states[i].nfa_states = new_nfa_states;
	}
	dfa_states.insert(dfa_states.begin(), dfa_state());
}
void apply_character_mapping(auto& dfa_states, const auto& char_map) {
	// rewire transitions to use mapped chars, also insert trap state transitions
	for (int i = 0; i < dfa_states.size(); ++i) {
		std::map<unsigned char, dfa_edge> new_transitions;
		for (unsigned char c = 0; ; ++c) {
			auto iter = dfa_states[i].transitions.find(c);
			if (iter != dfa_states[i].transitions.end()) {
				new_transitions[char_map[c]] = iter->second;
			}
			if (c == 255)break;
		}
		dfa_states[i].transitions = new_transitions;
	}
}

// input dfa needs to be fully connected
std::vector<dfa_edge> choose_transition_defaults(std::vector<dfa_state>& dfa_states, const std::set<unsigned char>& alphabet) {
	using state_index = uint64_t;
	std::vector<dfa_edge> defaults;
	defaults.resize(dfa_states.size());
	// calculate default jump target, as the target with the most transitions to
	for (int i = 1; i < dfa_states.size(); ++i) {
		std::multiset<dfa_edge> target_fq;
		for (auto& [c, target] : dfa_states[i].transitions) {
			target_fq.insert(target);
		}
		int max_count = 0;
		dfa_edge default_candidate = { 0 }; // trap state
		for (auto& val : target_fq) {
			int count = target_fq.count(val);
			if (count > max_count) {
				max_count = count;
				default_candidate = val;
			}
		}
		for (auto c : alphabet) {
			if (dfa_states[i].transitions[c] == default_candidate) {
				dfa_states[i].transitions.erase(c);
			}
		}
		defaults[i] = default_candidate;
	}
	return defaults;
}
void optimize_character_map(auto& dfa_states, std::array<unsigned char, 256>& char_map) {
	std::set<unsigned char> alphabet(std::begin(char_map), std::end(char_map));
	unsigned char max_input_char = *std::prev(std::end(alphabet));
	// refine character mapping based on transition distribution
	std::vector<unsigned char> identity_remap;
	std::map<std::vector<unsigned char>, size_t> remap_scores;
	// construct identity mapping
	for (unsigned char c = 0; ; ++c) {
		identity_remap.push_back(c);
		if (c == max_input_char+1)break;
	}
	auto score_remap = [&](auto& remap) {
		size_t score = 0;
		// score is increased by 1 for each enclosed transition in transition table
		std::vector<bool> used(max_input_char+2, false);
		for (auto i = 0; i < dfa_states.size(); i++) {
			used.assign(max_input_char + 2, false);
			unsigned char start = max_input_char, end = 0;
			if (dfa_states[i].transitions.empty())continue;
			for (auto& [c, _] : dfa_states[i].transitions)
			{
				used[remap[c]] = true;
				start = std::min(start, remap[c]);
				end = std::max(end, remap[c]);
			}
			if (end < start)continue; // used if fully populated
			score += std::count(used.begin() + start, used.begin() + end, false);
		}
		return score;
	};
	auto create_remap = [&](std::vector<unsigned char> remap, uint64_t idx) {

		std::vector<unsigned char> used(max_input_char+2, 255);
		for (unsigned char c = 0; ; ++c) {
			if(dfa_states[idx].transitions.contains(c))
				used[remap[c]] = c;
			if (c == max_input_char)break;
		}
		// find start and end
		int start = 0;
		for (int i = 0; i < max_input_char; ++i) {
			if (used[i] != 255) {
				start = i;
				break;
			}
		}
		// progress start to first gap
		while (start < max_input_char+2 && used[start] != 255)++start;

		for (int cur = start + 1; cur < max_input_char+2; ++cur) {
			if (used[cur] != 255) {
				//swap cur and start
				std::swap(remap[cur], remap[start]);
				std::swap(used[cur], used[start]);
				++start;
			}
		}

		return remap;
	};
	auto apply_remap = [&](const std::vector<unsigned char>& remap) {
		for (int i = 0; i <= 255; ++i) {
			char_map[i] = remap[char_map[i]];
		}
		for (auto i = 0; i < dfa_states.size(); ++i) {
			std::map<unsigned char, dfa_edge> new_transitions;
			for (auto& [c, state] : dfa_states[i].transitions) {
				new_transitions[remap[c]] = state;
			}
			dfa_states[i].transitions = std::move(new_transitions);
		}
	};
	size_t initial_score = score_remap(identity_remap);
	remap_scores[identity_remap] = initial_score;
	ALEX_DEBUG_PRINTF("remap score: %d\n", initial_score);
	// for each state, construct a locally optimal remapping and score it
	// afterwards select remapping with lowest score
	// a score of 0, would produce an optimal mapping
	// a score that is not 0, may still produce an optimal mapping

	size_t best_score = initial_score;
	std::vector<unsigned char> best_remap = identity_remap;
	for (auto i = 0; i < dfa_states.size(); i++) {
		auto remap = create_remap(identity_remap, i);
		if (remap_scores.contains(remap))continue;
		size_t score = score_remap(remap);
		remap_scores[remap] = score;
		if (score < best_score) {
			best_score = score;
			best_remap = remap;
		}
	}
	// second pass
	for (auto i = 0; i < dfa_states.size(); i++) {
		auto remap = create_remap(best_remap, i);
		if (remap_scores.contains(remap))continue;
		size_t score = score_remap(remap);
		remap_scores[remap] = score;
		if (score < best_score) {
			best_score = score;
			best_remap = remap;
		}
	}

	ALEX_DEBUG_PRINTF("optimized remap score: %d\n", best_score);
	apply_remap(best_remap);
}
template<typename T>
concept stm_config = requires(T t) {
	{ t.has_input_map } -> std::convertible_to<bool>;
	{ t.has_transition_check_default_table } -> std::convertible_to<bool>;
	{ t.has_state_trap } -> std::convertible_to<bool>;
};
template<stm_config config_a>
struct compressed_transition {
	using config = config_a;
	/*
	using offset_t = uint16_t;
	using state_t = uint8_t;
	using result_t = uint8_t;
	*/
	using offset_t = int32_t;
	using state_t = int32_t;
	using result_t = int32_t;
	state_t state_trap = 0; // stays 0
	state_t state_start = 1;

	// SOA state representation
	std::vector<offset_t> state_base; // index to next/check
	std::vector<state_t> state_default; // value to use if check doesn't match
	std::vector<result_t> state_accepting; // is state accepting

	// SOA transition representation
	std::vector<state_t> transition_next; // next state to transition to from base + input
	std::vector<state_t> transition_check; // next is only valid if check matches current state
	std::vector<result_t> transition_accepting; // if != 0, transition pushes token

	std::array<uint8_t, 256> input_map; // map input char to index in next/check
	std::array<std::vector<state_t>, 256> reverse_lookup; // for speculative execution: reverse_lookup[input[chunk_start-1]] -> possible initial states
	auto states() const {
		return state_base.size();
	}
	auto transitions() const {
		return transition_next.size();
	}
	auto* base() {
		return state_base.data();
	}
	auto* base() const {
		return state_base.data();
	}
	auto* _default() {
		return state_default.data();
	}
	auto* _default() const {
		return state_default.data();
	}
	auto* accepting() {
		return state_accepting.data();
	}
	auto* accepting() const {
		return state_accepting.data();
	}
	auto* next() {
		return transition_next.data();
	}
	auto* next() const {
		return transition_next.data();
	}
	auto* check() {
		return transition_check.data();
	}
	auto* check() const {
		return transition_check.data();
	}
	uint8_t* char_map() {
		return input_map.data();
	}
	const uint8_t* char_map() const {
		return input_map.data();
	}
	size_t size() const {
		return state_base.size() * sizeof(offset_t) + state_default.size() * sizeof(state_t) + state_accepting.size() * sizeof(result_t) + transition_next.size() * sizeof(state_t) + transition_check.size() * sizeof(state_t) + input_map.size();
	}
};
// Convert regex patterns in lexical grammar to state machine
auto reg2stm_with_config(stm_config auto config, lexical_grammar& lg) {
	ZoneScoped;
	bool ridfa = true;
	std::vector<nfa_state> nfa_states = make_nfa(lg);
	std::vector<dfa_state> dfa_states = make_dfa_from_nfa(nfa_states,ridfa);
	std::vector<dfa_state> minimized_dfa_states = make_minimized_dfa(dfa_states);

	std::ofstream dotfile("dfa.dot");
	/*dotfile << "digraph NFA {\n";
	dotfile << "start -> 0;\n";
	for (int i = 0; i < nfa_states.size(); ++i) {
		auto& nfa_state = nfa_states[i];
		if(nfa_state.accepting_token) {
			dotfile << "  " << i << " [shape=doublecircle,label=\""+std::to_string(nfa_state.accepting_token)+"\", color=green];\n";
		}
		else {
			dotfile << "  " << i << " [shape=circle];\n";
		}
		dotfile << "  " << i;
		for(auto& edge : nfa_state.edges) {
			if (edge.via_char == 0) {
				dotfile << "  " << i << " -> " << edge.to_state << " [label=\"ε\"];\n";
			}
			else {
				std::string c;
				switch(edge.via_char) {
					case '\\': c = "\\\\"; break;
					case '\"': c = "\\\""; break;
					case '\n': c = "\\n"; break;
					case '\r': c = "\\r"; break;
					case '\t': c = "\\t"; break;
					case ' ': c = "space"; break;
					default:
						if(std::isprint(edge.via_char)) {
							c = edge.via_char;
						}
						else {
							c = std::to_string((int)edge.via_char);
						}
						break;
				}
				dotfile << "  " << i << " -> " << edge.to_state << " [label=\"" << c << "\"];\n";
			}
		}

	}
	dotfile << "}\n";
	dotfile.flush();
	dotfile.close();*/
	dotfile << "digraph DFA {\n";
	dotfile << "scale=3.0;\n";
	for(int i = 0; i < minimized_dfa_states.size(); ++i) {
		auto& dfa_state = minimized_dfa_states[i];
		std::string shape = "circle";
		std::string color = "black";
		std::string nodelabel = "";
		nodelabel = std::to_string(i) + (dfa_state.is_initial ? "*" : "");
		if(dfa_state.accepting_token) {
			color = "green";
			shape = "doublecircle";
			nodelabel += " " + std::to_string(dfa_state.accepting_token);
		}
		nodelabel += "\n{";
		for (uint64_t nfa_state : dfa_state.nfa_states) {
			nodelabel += std::to_string(nfa_state) + ", ";
		}
		nodelabel += "}";

		dotfile << "  " << i << " [shape=" << shape << ", label=\"" << nodelabel << "\", color=" << color << "];\n";
		std::map<uint64_t, std::set<char>> transitions_grouped;
		for (auto& [c, edge] : dfa_state.transitions) {
			transitions_grouped[edge.to_state].insert(c);
		}
		for (auto& [to_state, chars] : transitions_grouped) {
			std::ostringstream clabel_ss;
			for (auto c : chars) {
				std::string clabel;
				switch (c) {
				case '\\': clabel = "\\\\\\\\"; break;
				case '\"': clabel = "\\\\\\\""; break;
				case '\n': clabel = "\\\\n"; break;
				case '\r': clabel = "\\\\r"; break;
				case '\t': clabel = "\\\\t"; break;
				case ' ': clabel = "space"; break;
				default:
					if (std::isprint(c)) {
						clabel = c;
					}
					else {
						clabel = std::to_string((int)c);
					}
					break;
				}
				clabel_ss << clabel << ",";
			}
			std::string clabel = clabel_ss.str();
			dotfile << "  " << i << " -> " << to_state << " [label=\"" << clabel << "\"];\n";
		}
	}
	dotfile << "}\n";
	dotfile.flush();
	dotfile.close();

	size_t count_initial_states = 0;
	for(auto& state : minimized_dfa_states) {
		if(state.is_initial) {
			count_initial_states++;
		}
	}
	ALEX_DEBUG_PRINTF("DFA has %zu states\n", minimized_dfa_states.size());
	ALEX_DEBUG_PRINTF("DFA has %zu initial states for speculative parsing\n", count_initial_states);
	using state_index = uint32_t;
	compressed_transition<std::decay_t<decltype(config)>> ct;

	std::set<unsigned char> alphabet;
	if (config.has_input_map) {

		ct.input_map = make_character_map(minimized_dfa_states); // reduces alphabet to equivalence classes
		alphabet = std::set(std::begin(ct.input_map), std::end(ct.input_map));

		apply_character_mapping(minimized_dfa_states, ct.input_map);
	}
	else {
		for (unsigned char c = 0;; ++c) {
			alphabet.insert(c);
			if (c == 255)break;
		}
	}

	if (config.has_state_trap) {
		make_dfa_fully_connected_by_insert_state_trap(minimized_dfa_states, alphabet);
	}
	else {
		make_dfa_fully_connected_bystate_accepting_on_transition(minimized_dfa_states, alphabet);
		minimized_dfa_states = make_minimized_dfa(minimized_dfa_states); // minimize again after adding transitions
	}


	if (config.has_transition_check_default_table) {
		// needs fully connected dfa for default calculation
		std::vector<dfa_edge> defaults = choose_transition_defaults(minimized_dfa_states, alphabet);
		for(const dfa_edge& e : defaults) {
			ct.state_default.push_back(e.to_state); // invalid
		}
		// dfa graph now only connected via non deault transitions
	}

	if (config.has_input_map) {
		// utilize holes from default transitions to reduce space of transition table
		optimize_character_map(minimized_dfa_states, ct.input_map); // maintains alphabet
	}

	std::map<char, char> reverse_alphabet;
	for(auto c : alphabet) {
		char alpha = 0;
		while (true) {
			if (ct.input_map[alpha] == c)break;
			if (alpha == 255)break;
			alpha++;
		}
		reverse_alphabet[c] = alpha;
	}

	// compute reverse lookup table for speculative parsing
	for (auto c : alphabet) {
		std::set<size_t> candidates_nfa;
		std::set<size_t> candidates_dfa;
		std::set<size_t> candidates;
			for(auto i = 0; i < minimized_dfa_states.size(); i++) {
				auto iter = minimized_dfa_states[i].transitions.find(c);
				if (iter != minimized_dfa_states[i].transitions.end()) {
					auto& nfa_states = minimized_dfa_states[iter->second.to_state].nfa_states;
					candidates_nfa.insert(std::begin(nfa_states), std::end(nfa_states));
					candidates_dfa.insert(iter->second.to_state);
				}
				else {
					if (config.has_transition_check_default_table) {
						auto& nfa_states = minimized_dfa_states[ct.state_default[i]].nfa_states;
						candidates_nfa.insert(std::begin(nfa_states), std::end(nfa_states));
						candidates_dfa.insert(ct.state_default[i]);
					}
				}
			}
		if (ridfa) {
			if(candidates_dfa.size() < candidates_nfa.size()) {
				candidates = candidates_dfa;
			}
			else {
				candidates = candidates_nfa;
			}
		}
		else {
			candidates = candidates_dfa;
		}
		candidates.erase(0); // remove trap state, because it is not a valid initial state
		ct.reverse_lookup[c] = std::decay_t<decltype(ct.reverse_lookup)>::value_type(candidates.begin(), candidates.end());

		char alpha = 0;
		while (true) {
			if (ct.input_map[alpha] == c)break;
			if (alpha == 255)break;
			alpha++;
		}
		// print reverse lookup for debugging
		ALEX_DEBUG_PRINTF("Reverse Lookup for input '%d'", (int)c);
		if(std::isprint(alpha)) {
			ALEX_DEBUG_PRINTF("char '%c' ", alpha);
		}
		ALEX_DEBUG_PRINTF(": { ");
		for(auto s : ct.reverse_lookup[c]) {
			ALEX_DEBUG_PRINTF("%u ", s);
		}
		ALEX_DEBUG_PRINTF("}\n");
		std::set<std::string> result;
		auto traverse = [&](auto self, std::vector<char>& stack, state_index si) {
			if (stack.size() == 5 || si == 0 || result.size() > 100) {
				if (si == 0) {
					result.insert(std::string{ std::string_view(stack.data(), stack.size()-1) });
				}
				else {
					result.insert(std::string{ std::string_view(stack.data(), stack.size()) });
				}
				return;
			}
			for (auto c : alphabet) {
				if(minimized_dfa_states[si].transitions.contains(c)) {
					stack.push_back(reverse_alphabet[c]);
					self(self, stack, minimized_dfa_states[si].transitions[c].to_state);
					stack.pop_back();
				}
				else {
					if (config.has_transition_check_default_table) {
						stack.push_back(reverse_alphabet[c]);
						self(self, stack, ct.state_default[si]);
						stack.pop_back();
					}
				}
			}
		};
		result.erase("");
		std::random_device rd;
		std::mt19937 g(rd());

		for (state_index candidate : candidates) {
			std::vector<char> stack;
			traverse(traverse, stack, candidate);
			std::vector<std::string > result_vec(result.begin(), result.end());
			std::ranges::shuffle(result_vec, g);
			for(int i = 0; i < std::min((size_t)5, result_vec.size()); i++) {
				ALEX_DEBUG_PRINTF("  Example string following state %d: \"%s\"\n", candidate, result_vec[i].c_str());
			}
			result.clear();
		}
	}

	ct.state_base.resize(minimized_dfa_states.size(),0);
	ct.state_accepting.resize(minimized_dfa_states.size(),0);


	// print transformed dfa

	ALEX_DEBUG_PRINTF("Transformed DFA States:\n");
	for(auto i = 0; i < minimized_dfa_states.size(); i++) {
		ALEX_DEBUG_PRINTF("Transformed DFA State %zu%s%s:\n", i, minimized_dfa_states[i].accepting_token ? " (accepting)" : "", minimized_dfa_states[i].is_root ? " (root)" : "");
		for(auto& [c, next_state_idx] : minimized_dfa_states[i].transitions) {
			ALEX_DEBUG_PRINTF("  --'%d'--> State %zu\n", (int)c, next_state_idx.to_state);
		}
	}


	// calculate insertion order 
	std::vector<size_t> insertion_order;
	std::vector<std::set<unsigned char>> transition_set;
	transition_set.resize(minimized_dfa_states.size());
	for (size_t i = 0; i < minimized_dfa_states.size(); i++) {
		insertion_order.push_back(i);
		for (auto& [c, _] : minimized_dfa_states[i].transitions) {
			transition_set[i].insert(c);
		}
	}
	 
	std::sort(insertion_order.begin(), insertion_order.end(), [&](size_t a, size_t b) {
		if (transition_set[a].empty() != transition_set[b].empty()) return transition_set[a].empty() < transition_set[b].empty();
		if (transition_set[a].empty())return false;
		auto ba = *transition_set[a].begin();
		auto bb = *transition_set[b].begin();
		auto ea = *std::prev(transition_set[a].end());
		auto eb = *std::prev(transition_set[b].end());
		auto sa = ea - ba;
		auto sb = eb - bb;

		//return ba < bb;
		//return sa > sb;
		return transition_set[a].size() > transition_set[b].size();
	});

	// build final tables
	for (size_t state_idx : insertion_order) {
		if (minimized_dfa_states[state_idx].is_root) {
			ct.state_start = state_idx;
		}
		ct.state_accepting[state_idx] = minimized_dfa_states[state_idx].accepting_token;
	}
	for(size_t state_idx : insertion_order) {
		if (minimized_dfa_states[state_idx].transitions.empty()) {
			ct.state_base[state_idx] = 0;
			continue;
		}
		// brute force all possible bases to find one that fits
		for (int base_candidate = 0; ; base_candidate++) {
			bool fits = true;
			// add necessary space in transition tables
			// also need padding at the end such that maxstate_base + max_char fit in transition table
			// sucht that we can avoid a check during stm processing
			for (auto& [c, dst] : minimized_dfa_states[state_idx].transitions) {
				size_t index = base_candidate + c;
				bool newtransition_next = false;
				while(index >= ct.transition_next.size()) {
					newtransition_next = true;
					ct.transition_next.push_back(0); // invalid
					if (config.has_transition_check_default_table) {
						ct.transition_check.push_back(0); // invalid
					}
				}
				if (config.has_transition_check_default_table) {
					if (ct.transition_check[index] != 0) {
						fits = false;
						break;
					}
				}
				else {
					if (!newtransition_next && ct.transition_next[index] != dst.to_state) {
						fits = false;
						break;
					}
				}
			}
			if(fits) {
				ct.state_base[state_idx] = base_candidate;
				break;
			}
		}
		for (auto& [c, dst_state] : minimized_dfa_states[state_idx].transitions) {
			ct.transition_next[ct.state_base[state_idx] + c] = dst_state.to_state;
			if (config.has_transition_check_default_table) {
				ct.transition_check[ct.state_base[state_idx] + c] = state_idx;
			}
		}
	}

	// print compressed transition table for debugging
	ALEX_DEBUG_PRINTF("Compressed Transition Table:\n");
	ALEX_DEBUG_PRINTF("Start State: %d\n", ct.state_start);
	ALEX_DEBUG_PRINTF("Trap State: %d\n", ct.state_trap);
	if (config.has_transition_check_default_table) {
		for(size_t i = 0; i < ct.state_base.size(); i++) {
			ALEX_DEBUG_PRINTF("State %zu: base=%d, default=%d, accepting=%d\n", i, ct.base()[i], ct._default()[i], ct.accepting()[i]);
		}
		for(size_t i = 0; i < ct.transition_next.size(); i++) {
			ALEX_DEBUG_PRINTF("Index %zu: next=%d, check=%d %s\n", i, ct.next()[i], ct.check()[i], ct.check()[i] == 0 ? "(empty)" : "");
		}
	}
	else {
		for(size_t i = 0; i < ct.state_base.size(); i++) {
			ALEX_DEBUG_PRINTF("State %zu: base=%d, accepting=%d\n", i, ct.base()[i], ct.accepting()[i]);
		}
		for(size_t i = 0; i < ct.transition_next.size(); i++) {
			ALEX_DEBUG_PRINTF("Index %zu: next=%d\n", i, ct.next()[i]);
		}
	}
	if (config.has_input_map) {
		for(size_t i = 0; i < ct.input_map.size(); i++) {
			if(std::isprint(i))
				ALEX_DEBUG_PRINTF("Char '%c': mapped to %d\n", (char)i, ct.char_map()[i]);
			else
				ALEX_DEBUG_PRINTF("Char %d: mapped to %d\n", i, ct.char_map()[i]);
		}
	}


	return ct;
}
struct default_config {
	// state = next[base[state] + input]

	// state = next[base[state] + char_map[input]]
	static constexpr bool has_input_map = true;

	// state = check[base[state] + input] == state ? next[base[state] + input] : default[state]
	static constexpr bool has_transition_check_default_table = true;

	// if next state is trap state (0), on accepting state, push token and reset to star state
	// without trap state, transitions are marked as accepting on transition
	// this is implemented by additional tables for
	static constexpr bool has_state_trap = true;
} config;
auto reg2stm(lexical_grammar& lg) {
	return reg2stm_with_config(config, lg);
}
struct lex_buffer {
	uint16_t count = 0;
	static constexpr auto N = 512;
	std::array<int, N> token;
	std::array<size_t, N> src_buffer_index;
	uint64_t state, input_pos = 0;
};
template<stm_config config>
void process_stm(auto& stm, const std::string& input, lex_buffer& dst) {
	//ZoneScoped;


	auto S = stm.states();
	auto T = stm.transitions();

	auto* base = stm.base();
	auto* _default = stm._default();
	auto* accepting = stm.accepting();
	auto* next = stm.next();
	auto* check = stm.check();
	auto* char_map = stm.char_map();

	const char* inputstate_base = input.data();
	size_t input_size = input.size();

	uint64_t last_token_end = 0;
	using state_t = std::decay_t<decltype(stm)>::state_t;
	state_t current_state = dst.state;
	state_t next_state = current_state;
	bool should_continue = true;
	uint64_t i = dst.input_pos;
	if constexpr(config::has_state_trap) {
		if (current_state == 0) {
			current_state = stm.state_start;
		}
	}
	for(; (i < input_size); i++) {
		uint8_t c = inputstate_base[i];
		uint8_t cm;
		if constexpr (config::has_input_map) {
			cm = char_map[c];
		}
		else {
			cm = c;
		}
		process_again:
		ALEX_DEBUG_PRINTF("State: '%d' ", current_state);
		ALEX_DEBUG_PRINTF("Input char: '%c'\n", c);
		auto index = base[current_state] + cm;
		if constexpr (config::has_transition_check_default_table) {
			bool index_invalid = check[index] != current_state;
			if (index_invalid) next_state = _default[current_state];
			else next_state = next[index];
		}
		else {
			next_state = next[index];
		}

		if constexpr (config::has_state_trap) {
			bool is_state_trap = next_state == 0;

			if (is_state_trap) {
				if (accepting[current_state]) {
					dst.token[dst.count] = accepting[current_state];
					dst.src_buffer_index[dst.count++] = i;
					current_state = stm.state_start;
					if (dst.count >= dst.token.size()) {
						break;
					}
					goto process_again; // we avoid --i ++i and character mapping by using goto instead of continue
					ALEX_DEBUG_PRINTF("pushing token %d\n", accepting[current_state]);
				}
				else {
					current_state = 0;
					break;
				}
			}
		}

		current_state = next_state;
	}
	dst.input_pos = i;
	dst.state = current_state;
}
void process_stm_all(auto& stm, const std::string& input) {
	ZoneScoped;
	auto start = std::chrono::steady_clock::now();
	lex_buffer buf;
	buf.state = stm.state_start;
	size_t output_tokens = 0;
	while (buf.input_pos < input.size()) {
		process_stm<default_config>(stm, input, buf);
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
