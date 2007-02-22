#include <stdio.h>
#include <stdlib.h>
#include <assert.h>
#include <string.h>
#include <math.h>

#define MAX_WORD 150
#define MAX_VALUES 25
#define MAX_CONFIDENCES 13

float values[MAX_VALUES][2];
float average[MAX_VALUES];
int distribution;
float confidence[MAX_CONFIDENCES][2];
int deg_freedom, num_confidences;

void read_word(char* word){
  int c, i;

  for(i = 0; (c = fgetc(stdin)) != '\n'; i++){
    word[i] = c;

    assert((i + 1) < MAX_WORD);
  }
  word[i] = '\0';
}

void read_two_sets_of_samples(int n){
  int c, i, j, k;
  char word[MAX_WORD];

  fprintf(stdout, 
    "Give the %d sets of values as pairs (press return after each number).\n", 
	  n);

  for(i = 0; i < n; i++){
    for(j = 0; j < 2; j++){
      for(k = 0; (c = fgetc(stdin)) != '\n'; k++){
	word[k] = c;
      }
      word[k] = '\0';

      assert(sscanf(word, "%f", &values[i][j]) == 1);
    }
  }
}

void read_samples_from_file(FILE* f, int n){
  int i, j;

  for(i = 0; i < n; i++){
    for(j = 0; j < 2; j++){
      assert(fscanf(f, "%f\n", &values[i][j]) == 1);
    }
  }

  assert(feof(f));
}

void print_values(int n){
  int i;

  for(i = 0; i < n; i++){
    fprintf(stdout, "%f %f\n", values[i][0], values[i][1]);
  }
}

float find_average(int n){
  int i;
  double total;

  total = 0;

  for(i = 0; i < n; i++){
    average[i] = values[i][0] - values[i][1];

    /*
    fprintf(stderr, "Average %d: %d = %d - %d\n", i, average[i],
	    values[i][0], values[i][1]);
    */

    total += average[i];
  }

  return (total/(double)n);
}

float find_s(int n, float average_value){
  int i;
  float total, square, temp;

  total = 0;

  for(i = 0; i < n; i++){
    temp = average[i] - average_value;
    square = temp * temp;

    /*    fprintf(stderr, "Increasing total by %f\n", square);*/

    total += square;
  }

  return (total/(double)deg_freedom);
}

/* mu_0 is always zero in our test */

float find_t_value(int n, float x_bar, float s_squared){
  /*  float complicated_root, inside, root_n, t_value;*/
  float bottom, root_n, s, t_value;

  /*
  root_n = sqrt(n);
  inside = s_squared/(float)deg_freedom;
  complicated_root = sqrt(inside);
  */

  root_n = sqrt(n);
  s = sqrt(s_squared);

  fprintf(stdout, "Standard deviation: %f\n", s);

  bottom = s/root_n;
  
  t_value = x_bar/bottom;

  /*
  fprintf(stderr, "Root of %d is %f.\n", n, root_n); 
  fprintf(stderr, "Complicated root of %f is %f\n", inside, complicated_root);
  */

  /*
  t_value = ((root_n * x_bar)/complicated_root);
  */

  if(t_value < 0){
    t_value = -t_value;
    
    distribution = 2;
  }

  return t_value;
}

void read_confidences(FILE* f, int position){
  int c, i, j;
  char word[MAX_WORD];

  c = 's';

  for(i = 0; c != '\n'; i++){
    for(j = 0; ((c = fgetc(f)) != ' ') && (c != '\n'); j++){
      word[j] = c;
    }
    word[j] = '\0';

    assert(sscanf(word, "%f", &confidence[i][position]) == 1);

    assert((i + 1) < MAX_CONFIDENCES);
  }

  if(num_confidences == -1){
    num_confidences = i;
  }
  else{
    assert(i == num_confidences);
  }
}

void go_to_line(FILE* f, int line_no){
  int i, position;
  
  assert(fscanf(f, "%d ", &position) == 1);
  assert(position == 0);

  num_confidences = -1;

  read_confidences(f, 0);

  for(i = 1; i < line_no; i++){
    while(fgetc(f) != '\n'){
    }
  }
}

void read_t_values(FILE* f){
  int position;

  assert(fscanf(f, "%d ", &position) == 1);

  /*
  fprintf(stderr, "position: %d vs deg freedom: %d\n", position, deg_freedom);
  */

  assert(position == deg_freedom);

  read_confidences(f, 1);
}

float pick_highest_confidence(float t){
  int i;

  /*
  fprintf(stderr, "picking highest confidence: t is %f\n", t);
  */

  if(!(t >= confidence[0][1])){
    return 0.5;
  }

  for(i = 0; i < num_confidences - 1; i++){
    if(t < confidence[i + 1][1]){
      assert(t >= confidence[i][1]);

      return confidence[i][0];
    }
  }

  assert(t >= confidence[num_confidences - 1][1]);
  return confidence[num_confidences - 1][0];
}

void find_lowest_exceeded_confidence(float t){
  FILE* t_table;
  float final_confidence;

  t_table = fopen("data/ttest-1tail", "r");
  assert(t_table != NULL);

  go_to_line(t_table, deg_freedom);

  read_t_values(t_table);

  fclose(t_table);

  final_confidence = pick_highest_confidence(t);

  fprintf(stdout, "t = %f\n", t);
  fprintf(stdout, 
      "Confidence in the mean of distr %d being greater than distr %d:\n",
	  distribution, 3 - distribution);
  fprintf(stdout, "One tailed test: %.4g%%\n", final_confidence * 100);
  fprintf(stdout, "Confidence that the means of the two distributions are the same:\n");
  fprintf(stdout, "Two tailed test: %.4g%%\n", (final_confidence - 
	  (1 - final_confidence)) * 100);
}

int main(int argc, char** argv){
  char word[MAX_WORD];
  int n;
  float s_squared, x_bar, t;
  FILE* file;

  distribution = 1;

  if(argc == 1){
    fprintf(stdout, "Lines of table?\n");
    read_word(word);
    assert(sscanf(word, "%d", &n) == 1);
  }
  else{
    file = fopen(argv[1], "r");
    assert(file != NULL);

    assert(fscanf(file, "%d\n", &n) == 1);
  }

  deg_freedom = n - 1;

  assert(deg_freedom < MAX_VALUES);

  if(deg_freedom == 0){
    fprintf(stderr, "Can't cope with 0 degrees of freedom!\n");
    exit(7);
  }

  if(argc == 1){
    read_two_sets_of_samples(n);
    
    fprintf(stdout, "The table is:\n");
    print_values(n);
    fprintf(stdout, "Is this correct (y to continue)?\n");
    read_word(word);
  }
  else{
    read_samples_from_file(file, n);
  }

  if((strcmp(word, "y") == 0) || (argc != 1)){

    fprintf(stdout, "----------------Results---------------------\n");

    x_bar = find_average(n);
    fprintf(stdout, "Mean: %f\n", x_bar);

    s_squared = find_s(n, x_bar);
    fprintf(stdout, "Degrees of freedom: %d\n", deg_freedom);

    t = find_t_value(n, x_bar, s_squared);

    find_lowest_exceeded_confidence(t);
  }

  if(argc == 1){
    fclose(file);
  }

  return 0;
}
