#include <iostream>
#include <fstream>
#include <string>
#include <vector>

enum Tile {
    GROUND,
    TREE
};

int count_squares(std::vector<std::vector<Tile>>& map, int row, int col) {
    if (map[row][col] != TREE) {
        return 0;
    }
    int squares = 0;
    for (int d = 1; row + d < map.size() && col + d < map[row].size(); d++) {
        if (map[row][col + d] == TREE &&
                map[row + d][col] == TREE &&
                map[row + d][col + d] == TREE) {
            squares++;
        }
    }
    return squares;
}

int count_squares(std::vector<std::vector<Tile>>& map) {
    int squares = 0;
    for (int i = 0; i < map.size(); i++) {
        for (int j = 0; j < map[i].size(); j++) {
            squares += count_squares(map, i, j);
        }
    }
    return squares;
}

int count_squares_rotated(std::vector<std::vector<Tile>>& map, int row, int col) {
    if (map[row][col] != TREE) {
        return 0;
    }
    int squares = 0;
    int distance = 1;
    int mid = (distance - 1) / 2;
    while (row + distance < map.size() &&
            (col + mid < map[row].size() || col - mid >= 0)) {
        for (int y = 1; y < distance; y++) {
            int x = distance - y;
            if (row + y >= map.size() ||
                    row + x >= map.size() ||
                    row + x + y >= map.size() ||
                    col + x >= map[row].size() ||
                    col - y < 0 ||
                    col - y + x < 0 ||
                    col - y + x >= map[row].size()) {
                continue;
            }
            if (map[row + y][col + x] == TREE &&
                    map[row + x][col - y] == TREE &&
                    map[row + x + y][col - y + x] == TREE) {
                squares++;
            }
        }
        distance++;
        mid = (distance - 1) / 2;
    }
    return squares;
}

int count_squares_rotated(std::vector<std::vector<Tile>>& map) {
    int squares = 0;
    for (int i = 0; i < map.size(); i++) {
        for (int j = 0; j < map[i].size(); j++) {
            squares += count_squares(map, i, j);
            squares += count_squares_rotated(map, i, j);
        }
    }
    return squares;
}

int main() {
    std::vector<std::vector<Tile>> map;
    std::ifstream inputFile("./inputs/example.txt");
    std::string input;
    while (std::getline(inputFile, input)) {
        std::vector<Tile> row;
        for (char& c : input) {
            switch (c) {
                case '.':
                    row.push_back(GROUND);
                    break;
                case '#':
                    row.push_back(TREE);
                    break;
                default:
                    std::exit(EXIT_FAILURE);
            }
        }
        map.push_back(std::move(row));
    }
    int squares = count_squares(map);
    int squares_rotated = count_squares_rotated(map);
    std::cout << "Part 1: " << squares << std::endl
        << "Part 2: " << squares_rotated << std::endl; 
    return EXIT_SUCCESS;
}