#include <iostream>
#include <string>
#include <iomanip>
#include <vector>
#include <algorithm>

using namespace std;
using i64 = int64_t;

const i64 A = 911382323;
const i64 B = 972663749;
const i64 N = 1001;
vector<i64> PA = vector<i64>(N);

i64 mod(i64 x){
    i64 r = x % B;
    if (x < 0) return (B + r) % B;
    else return r;
}

vector<i64> rolling_hash(string &xs) {
    vector<i64> hash(xs.size()+1);
    hash[0] = 0;
    for (int i {1}; i <= xs.size(); i++) {
        hash[i] = mod(hash[i-1]*A + xs[i-1]);
    }
    return hash;
}

i64 sub_hash(vector<i64> &hash, i64 a, i64 l) {
    return mod(hash[a+l] - hash[a] * PA[l]);
}

int main() {
    cin.tie(nullptr);
    ios::sync_with_stdio(false);
    cout << setprecision(10) << fixed;

    string xs, ys;
    cin >> xs >> ys;
    i64 n = xs.size();
    reverse(ys.begin(), ys.end());

    PA[0] = 1;
    for (int i {1}; i < N; i++) PA[i] = mod(A * PA[i-1]);

    vector<i64> hash_x = rolling_hash(xs);
    vector<i64> hash_y = rolling_hash(ys);

    i64 best = 0;
    for (i64 i {0}; i+best < n; i++) {
        for (i64 j {0}; j+best < n; j++) {
            if (xs[i] == ys[j] && sub_hash(hash_x, i, best+1) == sub_hash(hash_y, j, best+1) && xs.substr(i,best+1) == ys.substr(j,best+1)) {
                best++;
                while (i+best < n && j+best < n && xs[i+best] == ys[j+best]) best++;
            }
        }
    }

    cout << best << '\n';
}
