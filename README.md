# Data Science Portfolio

Selected projects from my Master's studies, covering reinforcement learning, causal inference and distributed data processing. Each folder contains the code and a written report.

| Project | Topic | Tools |
|---|---|---|
| Master thesis  | Mixed and high-dimensional Bayesian Optimisation (BO) | Python, BOtorch, GPyTorch, Slurm |
| [Deep Q-Learning in JAX](RL_jax/) | (Deep) Reinforcement learning for pendulum swing-up | Python, JAX, Flax, gymnax |
| [Causal Inference for Wine Quality](Causal-inference_R/) | Causal DAG construction and effect estimation | R, lavaan, dagitty |
| [Party Mentions in Common Crawl](BigData/) | Distributed web-archive processing | Scala, Apache Spark (SQL), Hadoop |

Check out [homelab-portfolio](https://github.com/FelixJas/homelab-portfolio) for my personal DevOps learning project.

## In progress
**Master's thesis:**  (expected Jan 2027). Code and report will be added here once completed. 

## Deep Q-Learning for Pendulum Swing-Up in JAX
Deep Q-learning with ε-greedy exploration and a replay buffer, first written as a plain Python loop and then rewritten in JAX with `jax.lax.scan` for fast training. The speed-up is then used to compare different ε-decay schedules.

![Trained DQN agent swinging up the pendulum](RL_jax/pendulum_swingup.gif)

→ [Notebook](RL_jax/RL_jax.ipynb) · [Report](RL_jax/Deep_RL_with_Q_Learning.pdf)

## Causal Inference for Wine Quality Assessment
Two-part study on the UCI White Wine Quality dataset (4,898 wines).
- **Part I:** built a causal DAG from domain knowledge, tested it against the data with conditional-independence tests, and revised it step by step.
- **Part II:** estimated the causal effect of alcohol on perceived quality using covariate adjustment (ordinal logistic regression) and propensity scores. 

→ [Rendered notebook](Causal-inference_R/CI_wine.md) · [Part I report](Causal-inference_R/Wine_Causal_Inference_Part1_DAG.pdf) · [Part II report](Causal-inference_R/Wine_Causal_Inference_Part2_Effects_Estimation.pdf)

## Mentions of German Political Parties in Common Crawl
End-to-end Spark pipeline that filters Common Crawl WARC archives for five national German news sites, extracts article text with Jsoup, and counts party mentions with Spark SQL. Runs as a standalone application on a Hadoop/Spark cluster and handles corrupt records without failing.

→ [Code](BigData/Spark.scala) · [Report](BigData/Big_Data_Project.pdf)


