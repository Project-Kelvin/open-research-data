import os
import polars as pl
import matplotlib.pyplot as plt
import seaborn as sns
import pandas as pd


def generateExperimentDFs(
    algorithms: list[str],
    useCase: str,
) -> pl.DataFrame:
    """
    Generates a combined dataframe for all experiments, which can then be used for statistical analysis.

    Parameters:
        algorithms (list[str]): A list of algorithm names for which to generate dataframes.
        useCase (str): The use case for which to generate dataframes.

    Returns:
        pl.DataFrame: A combined dataframe containing data from all experiments.
    """

    experiments: list[str] = []
    algorithmNames: list[str] = []
    noOfGenerations: list[int] = []
    isConverged: list[bool] = []

    for algorithm in algorithms:
        expDirs: list[str] = [
            d
            for d in os.listdir(os.path.join(useCase, algorithm))
            if os.path.isdir(os.path.join(useCase, algorithm, d))
        ]

        for expDir in expDirs:
            pfData: pl.DataFrame = pl.read_csv(
                os.path.join(
                    useCase,
                    algorithm,
                    expDir,
                    (
                        "fitness.csv"
                        if not algorithm.startswith("genesis_dynamic_100_100")
                        else "data.csv"
                    ),
                )
            )
            pfData.columns = pl.Series(pfData.columns).str.strip_chars()
            stringCols: list[str] = [
                col for col, dtype in pfData.schema.items() if dtype == pl.Utf8
            ]
            if stringCols:
                pfData = pfData.with_columns(
                    [pl.col(col).str.strip_chars().alias(col) for col in stringCols]
                )

            didConverge: bool = False

            if algorithm.startswith("genesis_dynamic_100_100"):
                didConverge = (
                    pfData.tail(1).select(pl.col("method")).item() == "emulator"
                )
            else:
                with open(
                    os.path.join(useCase, algorithm, expDir, "experiment.txt"), "r"
                ) as f:
                    for line in f:
                        if "Qualified Individuals" in line:
                            if int(line.split(":")[1].strip()) > 0:
                                didConverge = True
                            break

            pfData = pfData.filter(pl.col("method") != "emulator")

            if "generation" not in pfData.columns:
                pfData = pfData.with_columns(
                    pl.arange(0, pfData.height).alias("generation")
                )
            rowCount: int = pfData.height if pfData.height < 100 else 100
            experiments.append(expDir)
            algorithmNames.append(algorithm)
            noOfGenerations.append(rowCount)
            isConverged.append(didConverge)


    data: pl.DataFrame = pl.DataFrame(
        {
            "experiment": experiments,
            "algorithm": algorithmNames,
            "generations": noOfGenerations,
            "converged": isConverged,
        }
    )
    data = (
        data.with_columns(
            [
                pl.col("experiment").str.replace(r"_v2$", "").alias("experiment"),
                pl.col("algorithm").str.replace(r"_v2$", "").alias("algorithm"),
            ]
        )
        .group_by(["experiment", "algorithm"])
        .agg(
            [
                pl.col("generations").mean().alias("generations"),
                (pl.col("converged").cast(pl.Int64).sum() / 2).alias("converged"),
            ]
        )
    )

    data.write_csv("combined_experiment_data.csv")

    return data


def generateGenerationPlot(data: pl.DataFrame) -> None:
    """
    Generates a plot of the number of generations taken by each algorithm for each experiment.

    Parameters:
        data (pl.DataFrame): A dataframe containing the data for all experiments.

    Returns:
        None
    """

    pdf: pd.DataFrame = data.to_pandas().sort_values("experiment")
    experimentOrder: list[str] = sorted(
        pdf["experiment"].unique().tolist(), key=lambda exp: int(exp.split("_")[0])
    )

    plt.figure(figsize=(12, 6))
    ax = sns.barplot(
        data=pdf,
        x="experiment",
        y="generations",
        hue="algorithm",
        order=experimentOrder,
    )

    algorithms_order: list[str] = pdf["algorithm"].unique().tolist()
    bars_per_group: int = len(algorithms_order)
    for i, bar in enumerate(ax.patches):
        group_idx: int = i % len(experimentOrder)
        algo_idx: int = i // len(experimentOrder)
        if algo_idx >= bars_per_group:
            break
        experiment: str = experimentOrder[group_idx]
        algorithm: str = algorithms_order[algo_idx]
        row = pdf[(pdf["experiment"] == experiment) & (pdf["algorithm"] == algorithm)]
        if not row.empty and row["converged"].values[0] == 0:
            bar.set_hatch("-")
        elif not row.empty and row["converged"].values[0] == 0.5:
            bar.set_hatch("x")

    plt.xticks(rotation=45, ha="right")
    plt.yscale("log")
    plt.xlabel("Experiment")
    plt.ylabel("Number of Generations")
    plt.title("Number of Generations for Each Algorithm and Experiment")
    plt.legend(
        title="Algorithm",
        loc="upper center",
        bbox_to_anchor=(0.5, 1.0),
        ncol=len(pdf["algorithm"].unique().tolist())//3,
    )
    plt.tight_layout()
    plt.savefig("no_of_generations.png")


def run():
    """
    Runs the analysis for the experiments.

    Returns:
        None
    """

    algorithms: list[str] = [
        "genesis_dynamic_100_100",
        "genesis_dynamic_100_100_v2",
        "hi_genesis_1_100_1_100",
        "hi_genesis_1_100_1_100_v2",
        "hi_genesis_5_20_5_20",
        "hi_genesis_5_20_5_20_v2",
        "hi_genesis_5_20_20_5",
        "hi_genesis_5_20_20_5_v2",
        "hi_genesis_10_10_10_10",
        "hi_genesis_10_10_10_10_v2",
        "hi_genesis_10_10_100_1",
        "hi_genesis_10_10_100_1_v2",
        "hi_genesis_20_5_5_20",
        "hi_genesis_20_5_5_20_v2",
        "hi_genesis_20_5_20_5",
        "hi_genesis_20_5_20_5_v2",
        "hi_genesis_100_1_100_1",
        "hi_genesis_100_1_100_1_v2",
    ]

    data: pl.DataFrame = generateExperimentDFs(algorithms, "dc")
    generateGenerationPlot(data)
