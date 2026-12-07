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
    plt.show()


if __name__ == '__main__':
    main()
