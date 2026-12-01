#include <stdio.h>
#include <stdlib.h>
#include <limits.h>

#define MAX_SIZE 1000

int main(int argc, char *argv[]) {
    int counts[MAX_SIZE] = {0};

    if (argc < 2) {
        printf("Usage: %s <input_file>\n", argv[0]);
        return 1;
    }

    FILE *file = fopen(argv[1], "r"); //read mode
    if (file == NULL) {
        printf("Error opening the file");
        return 1;
    }

    int num;
    while(fscanf(file, "%d", &num) == 1) {
        if (!(num >= 0 && num < MAX_SIZE)) {
            printf("Incorrect number: %d", num);
            continue;
        }
        counts[num]++;
    }

    fclose(file);


    int top_num[3] = {-1, -1, -1};
    int top_freq[3] = {0, 0, 0};

    int bot_num[3] = {-1, -1, -1};
    int bot_freq[3] = {INT_MAX, INT_MAX, INT_MAX};

    for (int i = 0; i < MAX_SIZE; ++i){
        int f = counts[i];
        if (f == 0) continue;

        if(f > top_freq[0]){
            top_freq[2] = top_freq[1]; top_num[2] = top_num[1];
            top_freq[1] = top_freq[0]; top_num[1] = top_num[0];
            top_freq[0] = f;           top_num[0] = i;
        } else if (f > top_freq[1]){
            top_freq[2] = top_freq[1]; top_num[2] = top_num[1];
            top_freq[1] = f;           top_num[1] = i;
        } else if (f > top_freq[2]) {
            top_freq[2] = f;
            top_num[2] = i;
        }

        if(f < bot_freq[0]) {
            bot_freq[2] = bot_freq[1]; bot_num[2] = bot_num[1];
            bot_freq[1] = bot_freq[0]; bot_num[1] = bot_num[0];
            bot_freq[0] = f; bot_num[0] = i;
        } else if (f < bot_freq[1]) {
            bot_freq[2] = bot_freq[1]; bot_num[2] = bot_num[1];
            bot_freq[1] = f; bot_num[1] = i;
        } else if (f < bot_freq[2]) {
            bot_freq[2] = f; bot_num[2] = i;
        }
    }

    printf("More frequent numbers:\n");
    long long mult = 1;
    for (int k = 0; k < 3; ++k) {
        mult *= top_num[k];
        printf("#%d -> number %d: %d times\n", k+1, top_num[k], top_freq[k]); 
    }
    printf("Multiplication: %lld\n", mult);

    printf("Least frequent numbers:\n");
    mult = 1;
    for (int k = 0; k < 3; ++k) {
        mult *= bot_num[k];
        printf("#%d -> number %d: %d times\n", k+1, bot_num[k], bot_freq[k]); 
    }
    printf("Multiplication: %lld\n", mult);

    return 0;
}
