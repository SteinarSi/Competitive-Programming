#include <vector>
#include <iostream>
#include <iomanip>

using namespace std;

const int L = 100000;
const int T = 10000;
const int W = (L+T-1) / T;

bool mushroom(vector<vector<vector<int>>> &boxes, vector<pair<int,int>> &dots, vector<bool> &possible, int i) {
    if ( ! possible[i]) return false;

    auto [x1, y1] = dots[i];
    for (int by {max(0, y1 / T - 1)}; by <= min(W-1, y1 / T + 1); by++) {
        for (int bx {max(0, x1 / T - 1)}; bx <= min(W-1, x1 / T + 1); bx++) {
            for (int j : boxes[by][bx]) {
                if (i == j) continue;
                auto [x2, y2] = dots[j];
                if ((x1-x2)*(x1-x2) + (y1-y2)*(y1-y2) < T*T) {
                    possible[i] = false;
                    possible[j] = false;
                    return false;
                }
            }
        }
    }

    return true;
}

int main() {
    cin.tie(nullptr);
    ios::sync_with_stdio(false);
    cin.exceptions(ios::failbit);

    int n, x, y;
    cin >> n;

    vector<vector<vector<int>>> boxes(W, vector<vector<int>>(W));
    vector<pair<int,int>> dots(n+1);
    for (int i {1}; i <= n; i++) {
        cin >> x >> y;
        x--;
        y--;
        dots[i] = {x, y};
        boxes[y / T][x / T].push_back(i);
    }

    vector<bool> possible(n+1,true);

    for (int i {1}; i <= n; i++) {
        if (mushroom(boxes, dots, possible, i)) cout << i << '\n';
    }
}
