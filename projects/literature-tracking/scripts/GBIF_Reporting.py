import requests
import pandas as pd
import io

import sys

sys.path.append("../")

from scripts.vocab import keyword_dict


# define counts function
def explode_multiple_values(df=None, column_name=None):

    df_split = df[column_name].apply(lambda x: x.split("|") if "|" in x else x)
    df_explode = df_split.explode(column_name) # why was it in quotes?
    return df_explode.value_counts()


def main():

    # Define ALA's organisation key
    ALA_org_key = "3c5e4331-7f2f-4a8d-aa56-81ece7014fc8"

    # get all literature that used data published by the ALA
    response = requests.get(
        f"https://api.gbif.org/v1/literature/export?format=CSV&publishingOrganizationKey={ALA_org_key}"
    )

    # Get data into csv
    ALA_GBIF_literature = pd.read_csv(io.StringIO(response.text), sep=",")
    # print(ALA_GBIF_literature.columns)
    # Index(['title', 'authors', 'source', 'published', 'open_access', 'peer_review',
    #        'citation_type', 'countries_of_coverage', 'countries_of_researcher',
    #        'keywords', 'literature_type', 'websites', 'identifiers', 'id',
    #        'abstract', 'topics', 'added', 'gbif_download_key'],
    #       dtype='str')

    # Question: do we want to exclude IUCN as a publisher and Reports as a literature type? Callum did this

    # Get ALA Zotero library

    # Find unique and duplicate entries between GBIF and ALA

    # Get counts of the following things:
    #    1. Topics
    #    2. Countries of Researcher
    #    3. Taxa (if they are in keywords - can be in title as well)

    # make sure there are no NaNs
    ALA_GBIF_literature = ALA_GBIF_literature.fillna("")

    # Literature Type
    literature_type = ALA_GBIF_literature["literature_type"].value_counts()

    # Topics
    all_topics_counts = explode_multiple_values(
        df=ALA_GBIF_literature, column_name="topics"
    )

    # Countries of Researcher - plot on a map
    all_countries_of_researcher_counts = explode_multiple_values(
        df=ALA_GBIF_literature, column_name="countries_of_researcher"
    )

    # Countries of Coverage - plot on a map
    all_countries_of_coverage_counts = explode_multiple_values(
        df=ALA_GBIF_literature, column_name="topics"
    )

    # Getting keywords and checkng taxa - potentailly topic too
    keywords_split = ALA_GBIF_literature["keywords"].apply(
        lambda x: x.split("|") if "|" in x else x
    )
    ALA_GBIF_literature["keywords"] = keywords_split
    # print(ALA_GBIF_literature[["title","keywords"]])
    # sys.exit()
    # ALA_GBIF_literature_explode = ALA_GBIF_literature.explode(["keywords"]).reset_index(drop=True)
    # all_keywords_counts = explode_multiple_values(df=ALA_GBIF_literature,column_name="keywords")

    taxa_keywords = {
        "Birds": 0,
        "Fishes and Sharks": 0,
        "Frogs": 0,
        "Fungi": 0,
        "Insects, Spiders and Millipedes": 0,
        "Kelps, Diatoms and Allies ": 0,
        "Mammals": 0,
        "Molluscs, Crabs and Lobsters": 0,
        "Plants": 0,
        "Reptiles": 0,
        "Unknown": 0,
        "Whole Ecosystem": 0,
        "Worms, Jellyfish, Sponges and other Invertebrates": 0,
    }

    # loop over all keywords
    for i, row in ALA_GBIF_literature.iterrows():
        keywords = [x.lower() for x in row["keywords"]]
        title = [x.lower().replace("(","").replace(",","").replace(")","") for x in row["title"].split(" ")]
        if i > 10:
            print()
            print(keywords)
            print(title)
        for key in taxa_keywords.keys():
            if any(set(keywords).intersection(set(keyword_dict[key]))) or any(
                set(title).intersection(set(keyword_dict[key]))
            ):
                if i > 10:
                    print("yes")
                    print(key)
                    print()
                taxa_keywords[key] += 1 # was count
        if i == 20:
            sys.exit()


if __name__ == "__main__":
    main()
