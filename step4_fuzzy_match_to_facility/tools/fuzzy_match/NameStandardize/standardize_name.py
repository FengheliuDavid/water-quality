
def standardize_name(cols, df, truncate=False):
    import pandas as pd
    import os
    import sys
    import re
    import string
    from NameStandardize.compustat import dict_cmpst
    from NameStandardize.derwent import dict_derwent
    from NameStandardize.standard_name import dict_std_name
    from NameStandardize.stem_name import dict_stm_name

    # Loop through each column to standardize
    for col in cols:
        print("--------------------------Prcocessing: ", col, "--------------------------")

        # Create a standardized column name
        std_col = f"std_{col}"
        df[std_col] = df[col]

        # Only process rows where the column is not missing
        mask = df[col].notnull() & (df[col] != "")

        # Uppercase
        df.loc[mask, std_col] = df.loc[mask, std_col].str.upper()

        # Replace punctuations with a space
        df.loc[mask, std_col] = df.loc[mask, std_col].str.replace(
            f"[{re.escape(string.punctuation)}]", " ", regex=True
        )

        # Add empty string to the beginning and end
        df.loc[mask, std_col] = ' ' + df.loc[mask, std_col] + ' '

        # Turn consecutive spaces into a single space
        df.loc[mask, std_col] = df.loc[mask, std_col].str.replace(r"\s+", " ", regex=True)

        # Apply transformations using the dictionaries
        print("Processing dict_derwent")
        pattern = re.compile("|".join(re.escape(key) for key in dict_derwent.keys()))
        df.loc[mask, std_col] = df.loc[mask, std_col].apply(
            lambda text: pattern.sub(lambda match: dict_derwent[match.group(0)], text))

        print("Processing dict_std_name")
        pattern = re.compile("|".join(re.escape(key) for key in dict_std_name.keys()))
        df.loc[mask, std_col] = df.loc[mask, std_col].apply(
            lambda text: pattern.sub(lambda match: dict_std_name[match.group(0)], text))

        print("Processing dict_cmpst")
        pattern = re.compile("|".join(re.escape(key) for key in dict_cmpst.keys()))
        df.loc[mask, std_col] = df.loc[mask, std_col].apply(
            lambda text: pattern.sub(lambda match: dict_cmpst[match.group(0)], text))

        print("Processing dict_stm_name")
        pattern = re.compile("|".join(re.escape(key) for key in dict_stm_name.keys()))
        df.loc[mask, std_col] = df.loc[mask, std_col].apply(
            lambda text: pattern.sub(lambda match: dict_stm_name[match.group(0)], text))

        print("Processing dict_stm_name TWICE")
        pattern = re.compile("|".join(re.escape(key) for key in dict_stm_name.keys()))
        df.loc[mask, std_col] = df.loc[mask, std_col].apply(
            lambda text: pattern.sub(lambda match: dict_stm_name[match.group(0)], text))

        if truncate:
            df.loc[mask, std_col] = df.loc[mask, std_col].apply(
                lambda x: ' '.join(x.split()[:2]))

        # Check the cleaning result for this column
        print(f"Results for column '{col}':")
        for _, row in df[[col, std_col]].head(10).iterrows():
            print(f"('{row[col]}', '{row[std_col]}')")

    return df
