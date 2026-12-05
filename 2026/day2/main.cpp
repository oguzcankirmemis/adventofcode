#include <iostream>
#include <fstream>
#include <sstream>
#include <string>
#include <vector>

#define NUM_COLORS 6
enum Color {
    RED,
    ORANGE,
    YELLOW,
    GREEN,
    BLUE,
    VIOLET
};

void part1(std::vector<Color>& program, Color& waypoint, int& distance) {
    for (Color& next : program) {
        if (next == waypoint) {
            distance += NUM_COLORS;
        } else {
            distance += (NUM_COLORS + next - waypoint) % NUM_COLORS;
        }
        waypoint = next;
    }
}

bool end(std::vector<int>& counts) {
    for (int count : counts) {
        if (count > 0) {
            return false;
        }
    }
    return true;
}

int part2(std::vector<int>& counts) {
    int distance = 0;
    Color waypoint = RED;
    while (!end(counts)) {
        if (counts[waypoint] > 0) {
            distance += counts[waypoint] * NUM_COLORS;
            counts[waypoint] = 0;
        } else {
            int next_distance = 0;
            Color next_waypoint;
            for (int i = 0; i < counts.size(); i++) {
                if (counts[i] != 0) {
                    int distance_to_next = (NUM_COLORS + i - waypoint) % NUM_COLORS;
                    if (distance_to_next > next_distance) {
                        next_distance = distance_to_next;
                        next_waypoint = (Color) i;
                    }
                }
            }
            distance += next_distance;
            waypoint = next_waypoint;
            counts[waypoint]--;
        }
    }
    return distance;
}

int main() {
    std::ifstream inputFile("./inputs/example.txt");
    std::stringstream buffer;
    buffer << inputFile.rdbuf();
    std::string input = buffer.str();
    std::vector<Color> program;
    std::vector<int> counts(NUM_COLORS, 0);
    for (char& c : input) {
        switch (c) {
            case 'r':
                program.push_back(RED);
                counts[RED]++;
                break;
            case 'o':
                program.push_back(ORANGE);
                counts[ORANGE]++;
                break;
            case 'y':
                program.push_back(YELLOW);
                counts[YELLOW]++;
                break;
            case 'g':
                program.push_back(GREEN);
                counts[GREEN]++;
                break;
            case 'b':
                program.push_back(BLUE);
                counts[BLUE]++;
                break;
            case 'v':
                program.push_back(VIOLET);
                counts[VIOLET]++;
                break;
            default:
                std::exit(EXIT_FAILURE);
        }
    }
    int distance = 0;
    Color waypoint = RED;
    part1(program, waypoint, distance);
    int max_distance = part2(counts);
    std::cout << "Part 1: " << distance << std::endl
        << "Part 2: " << max_distance << std::endl;
    return 0;
}