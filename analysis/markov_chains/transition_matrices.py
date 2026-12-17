import matplotlib.pyplot as plt
from matplotlib.image import AxesImage
import numpy as np
import pandas as pd
import rpy2.robjects as robjects
from rpy2.robjects import pandas2ri
from rpy2.robjects.conversion import localconverter

def load_data(file_path: str) -> pd.DataFrame:
    r = robjects.r
    r.source(file_path)
    with localconverter(robjects.default_converter + pandas2ri.converter):
        df = robjects.conversion.get_conversion().rpy2py(
            robjects.globalenv['collision_data_decoded']
        )
    
    df['date'] = pd.to_datetime(df['date'], unit='D')

    df = df.filter(
        ['collision_adjusted_severity_serious',
         'collision_index',
         'collision_ref_no',
         'collision_severity_label',
         'date',
         'urban_or_rural_area_label'],
        axis = 1
    )

    return df

class TransitionMatrix:
    def __init__(self, df: pd.DataFrame, threshold: float = 1.0) -> None:
        self._df = df
        self._threshold = threshold
        self.matrix = self._create_matrix()
    

    def _create_matrix(self) -> pd.DataFrame:
        df = self._df

        df_grouped = df.groupby('period').agg(
            severe_count=('severe', 'sum'),
            total_count=('severe', 'size'),
        )

        df_grouped['rate'] = df_grouped['severe_count'] / df_grouped['total_count']

        df_grouped = self._categorise(df_grouped)

        df_grouped['next_state'] = df_grouped['state'].shift(-1)

        counts = pd.crosstab(df_grouped['state'], df_grouped['next_state'])

        labels = ['low', 'medium', 'high']
        counts = counts.reindex(index=labels, columns=labels, fill_value=0)

        counts = counts.div(counts.sum(axis=1), axis=0)
        return counts


    def _categorise(self, df: pd.DataFrame) -> pd.DataFrame:
        # overall severe rate
        p0 = df['severe_count'].sum() / df['total_count'].sum()
        # ovarall variance
        var_y = self._df['severe'].var()
        # standard error for each week
        se = np.sqrt(var_y / df['total_count'])
        # z_score
        df['z'] = (df['rate'] - p0) / se

        t = self._threshold
        df['state'] = pd.cut(df['z'], bins=[-np.inf, -t, t, np.inf], labels=['low', 'medium', 'high'])
        return df
    
    def visualise(self, ax: plt.Axes, title: str | None = None) -> AxesImage:
        im = ax.imshow(self.matrix, vmin=0, vmax=0.6)
        if title:
            ax.set_title(title, pad=12)

        ax.set_xticks(ticks=[0,1,2], labels=self.matrix.columns)
        ax.set_yticks(ticks=[0,1,2], labels=self.matrix.index)
        ax.set_ylabel('This week')
        ax.set_xlabel('Next week') 

        ax.tick_params(
            top=True, labeltop=True,
            bottom=False, labelbottom=False
        )
        ax.xaxis.set_label_position('top')
        ax.yaxis.set_label_position('left')

        for i in range(3):
            for j in range(3):
                value = self.matrix.iloc[i, j]
                ax.text(j, i, str(value.round(2)),
                        ha='center', va='center', color='k' if value > 0.35 else 'w')

        return im


    def prob_hit_within(self, target: str, n: int) -> pd.Series:
        P = self.matrix.to_numpy()
        t = self.matrix.columns.get_loc(target)

        A = P.copy()
        A[t] = 0
        A[t, t] = 1

        hit_within = np.linalg.matrix_power(A, n - 1)[:, t]

        probs = P @ hit_within
        return pd.Series(probs, index=self.matrix.index)


    def visualise_hit_within(self, ax: plt.Axes, label: str, start: str = 'high', target: str = 'high') -> None:
        weeks = range(1, 14)
        probs = [self.prob_hit_within(target, n)[start] for n in weeks]

        ax.plot(weeks, probs, label=label)

        ax.set_xticks(range(1, 14))
        ax.set_xlabel('Weeks ahead')
        ax.set_ylabel(f'P(at least one {target} week)')
        ax.set_ylim(0, 1)


    def visualise_hitting_times(self, ax: plt.Axes, label: str, offset: float = 0, target: str = 'high') -> None:
        weeks_to_target = self.expected_hitting_times(target).drop(target)

        # offset moves the bars sideways so two areas sit next to each other
        x = np.arange(len(weeks_to_target))
        bars = ax.bar(x + offset, weeks_to_target, width=0.4, label=label)
        ax.bar_label(bars, fmt='%.1f')

        ax.set_xticks(x, labels=[f'From {state}' for state in weeks_to_target.index])
        ax.set_ylabel(f'Expected weeks until a {target} week')


    def visualise_spell_length(self, ax: plt.Axes, label: str, state: str = 'high') -> None:
        bars = ax.bar(label, self.mean_spell_length(state), label=label)
        ax.bar_label(bars, fmt='%.1f')

        ax.set_ylabel('Mean spell length (weeks)')


    def expected_hitting_times(self, target: str) -> pd.Series:
        others = self.matrix.index.drop(target)

        Q = self.matrix.loc[others, others].to_numpy()

        # k = 1 + Qk, so (I - Q)k = 1
        k = np.linalg.solve(np.eye(len(others)) - Q, np.ones(len(others)))

        times = pd.Series(k, index=others)
        times[target] = 0
        return times.reindex(self.matrix.index)


    def mean_spell_length(self, state: str) -> float:
        p_stay = self.matrix.loc[state, state]
        return 1 / (1 - p_stay)

def prepare_data(df: pd.DataFrame, freq: str = 'W') -> pd.DataFrame:
    df = df.copy()
    df['severe'] = np.where(df['collision_severity_label'] == 'Fatal', 1.0, df['collision_adjusted_severity_serious'])
    df['period'] = df['date'].dt.to_period(freq)

    return df

def main() -> None:
    df = prepare_data(load_data('data_prep/02_data_prep.R'), 'W')

    df_urban = df[df['urban_or_rural_area_label'] == 'Urban']
    df_rural = df[df['urban_or_rural_area_label'] == 'Rural']

    tm_urban = TransitionMatrix(df_urban)
    tm_rural = TransitionMatrix(df_rural)

    fig, axs = plt.subplots(1, 2, sharey=True, layout='constrained')

    tm_urban.visualise(axs[0], 'Urban')
    im = tm_rural.visualise(axs[1], 'Rural')

    for ax in axs[1:]:
        ax.tick_params(
            left=False,
            labelleft=False
        )
        ax.set_ylabel('')

    fig.colorbar(im, ax=axs)

    #plt.savefig('img/transition_matrices_by_rural_urban')

    fig, ax = plt.subplots(layout='constrained')

    tm_urban.visualise_hit_within(ax, 'Urban')
    tm_rural.visualise_hit_within(ax, 'Rural')
    ax.set_title('Chance of another high week within n weeks, after a high week', pad=12)
    ax.legend(loc='lower right')

    #plt.savefig('img/hit_high_within_n_weeks')

    fig, axs = plt.subplots(1, 2, width_ratios=[2, 1], layout='constrained')

    tm_urban.visualise_hitting_times(axs[0], 'Urban', offset=-0.2)
    tm_rural.visualise_hitting_times(axs[0], 'Rural', offset=0.2)
    axs[0].set_title('Weeks until a high week', pad=12)
    axs[0].legend()

    tm_urban.visualise_spell_length(axs[1], 'Urban')
    tm_rural.visualise_spell_length(axs[1], 'Rural')
    axs[1].set_title('Length of a high spell', pad=12)

    #plt.savefig('img/weeks_to_high_and_spell_length')
    plt.show()


if __name__ == '__main__':
    main()
