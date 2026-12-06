#include <fstream>
#include <iostream>
#include <string>
#include <vector>
#include <unordered_map>
#include <limits>

int main() {
    std::string input;
    std::ifstream inputFile("./inputs/example.txt");
    std::unordered_map<int, int> frequencies;
    std::vector<int> mostFrequent = { -1, -1, -1 };
    std::vector<int> mostCounts = { 0, 0, 0 };
    std::vector<int> leastFrequent = { -1, -1, -1 };
    std::vector<int> leastCounts = { INT_MAX, INT_MAX, INT_MAX };

    while (std::getline(inputFile, input)) {

        int item = std::stoi(input);
        if (frequencies.find(item) == frequencies.end()) {
            frequencies[item] = 0;
        }
        int frequency = frequencies[item]++;
        
        // Solve part 1 inline
        int idx = -1;
        for (int i = 0; i < mostFrequent.size(); i++) {
            if (mostFrequent[i] == item) {
                idx = i;
                mostCounts[i] = frequency;
                break;
            }
        }
        for (int i = 0; i < mostCounts.size(); i++) {
            if (frequency > mostCounts[i]) {
                if (idx != -1) {
                    int tmp = mostFrequent[i];
                    mostFrequent[i] = item;
                    mostFrequent[idx] = tmp;
                    tmp = mostCounts[i];
                    mostCounts[i] = frequency;
                    mostCounts[idx] = tmp;
                } else {
                    mostFrequent[i] = item;
                    mostCounts[i] = frequency;
                }
                break;
            }
        }
    }
    inputFile.close();

    int solution1 = 1;
    for (int i = 0; i < mostFrequent.size(); i++) {
        solution1 *= mostFrequent[i];
    }

    // Solve part 2 inline
    for (auto it = frequencies.begin(); it != frequencies.end(); it++) {
        int item = it->first;
        int frequency = it->second;
        for (int i = 0; i < leastCounts.size(); i++) {
            if (frequency < leastCounts[i]) {
                for (int j = i + 1; j < leastCounts.size(); j++) {
                    leastFrequent[j] = leastFrequent[j - 1];
                    leastCounts[j] = leastCounts[j - 1];
                }
                leastFrequent[i] = item;
                leastCounts[i] = frequency;
                break;
            }
        }
    }

    int solution2 = 1;
    for (int i = 0; i < leastFrequent.size(); i++) {
        solution2 *= leastFrequent[i];
    }

    std::cout << "Part 1: " << solution1 << std::endl << "Part 2: " 
        << solution2 << std::endl;

    return 0;
}