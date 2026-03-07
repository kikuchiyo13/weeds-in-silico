data {
  int<lower=1, upper=288> I;
  vector<lower=1, upper=12>[I] X;
  vector<lower=1, upper=24>[I] Y;
  int<lower=1, upper=2> T;
  real<lower=0, upper=1> A_init[I];
  matrix<lower=0, upper=1>[I, T] A;
  matrix<lower=0, upper=1>[I, I] W_x;
  matrix<lower=0, upper=1>[I, I] W_y;
}
transformed data {
  matrix<lower=0>[I, I] D;
  matrix<lower=0>[I, I] W;
  W = W_x + W_y;
  {
    vector[I] W_rowsums;
    for (i in 1 : I) {
      W_rowsums[i] = sum(W[i,  : ]);
    }
    D = diag_matrix(W_rowsums);
  }
}
parameters {
  matrix[I, T] r;
  real<lower=0> tau;
  real<lower=0, upper=1> alpha;
  real<lower=0> a;
  vector[T] r_mean;
  real<lower=0> s_A;
}
transformed parameters {
  matrix[I, T] r_ave;
  r_ave[ , 1] = rep_vector(r_mean[1], I);
  r_ave[ , 2] = rep_vector(r_mean[2], I);
}
model {
  r[ , 1] ~ multi_normal_prec(r_ave[ , 1], tau * (D - alpha * (W_x + a * W_y)));
  r[ , 2] ~ multi_normal_prec(r_ave[ , 2], tau * (D - alpha * (W_x + a * W_y)));
  for (i in 1:I) {
    A[i, 1] ~ normal(A_init[i] + r[i, 1] * (1 - A_init[i]) * A_init[i], s_A);
    A[i, 2] ~ normal(A[i, 1] + r[i, 2] * (1 - A[i, 1]) * A[i, 1], s_A);
  }
}
