"""Audited data assembly shared by the reanalysis and plotting scripts."""
from pathlib import Path
import json
import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parent
DATA = ROOT.parent / 'research' / 'osf' / 'personality-pairing-osf'
OUT = ROOT / 'results'
OUT.mkdir(exist_ok=True)
TRAITS = ['openness', 'conscientiousness', 'extraversion', 'agreeableness', 'neuroticism']
HUMAN = [x + '_human' for x in TRAITS]
AI = [x + '_model' for x in TRAITS]
INTERACTIONS = [h + '_x_' + a for h in HUMAN for a in AI]

def load_data():
    people = pd.read_csv(DATA / 'participants.csv')
    people[HUMAN] = people[HUMAN].replace(-1, np.nan)
    ratings = pd.read_csv(DATA / 'ad_ratings.csv')
    submissions = pd.read_csv(DATA / 'submissions.csv')
    assert people.participant_id.is_unique
    assert submissions.submission_id.is_unique
    assert not ratings.duplicated(['rater_id', 'submission_id']).any()
    assert ratings.groupby('submission_id').participant_id.nunique().max() == 1
    check = ratings.merge(submissions, on='submission_id', suffixes=('', '_map'), validate='many_to_one')
    assert (check.participant_id == check.participant_id_map).all()
    assert ratings[['text', 'image', 'click']].notna().all().all()
    assert ratings[['text', 'image', 'click']].isin(range(1,8)).all().all()
    frame = ratings.merge(people[['participant_id']+HUMAN+AI], on='participant_id', validate='many_to_one')
    frame = frame.dropna(subset=HUMAN+AI).copy()
    frame['composite'] = frame[['text', 'image', 'click']].mean(axis=1)
    frame['rounded'] = frame.composite.round().astype(int)
    creators = frame[['participant_id']+HUMAN+AI].drop_duplicates().sort_values('participant_id')
    assert creators.participant_id.is_unique
    mean = creators[HUMAN].mean().to_numpy()
    sd = creators[HUMAN].std(ddof=1).to_numpy()
    h = (creators[HUMAN].to_numpy()-mean)/sd
    ai = creators[AI].to_numpy()-0.5
    x = np.concatenate([h, ai, (h[:,:,None]*ai[:,None,:]).reshape(len(h),25)],axis=1)
    creator_idx = pd.Categorical(frame.participant_id, categories=creators.participant_id).codes
    ad_idx, ad_ids = pd.factorize(frame.submission_id, sort=True)
    rater_idx, rater_ids = pd.factorize(frame.rater_id, sort=True)
    assert creator_idx.min() >= 0
    audit = {
        'all_participants':len(people), 'complete_trait_participants':int(people[HUMAN].notna().all(axis=1).sum()),
        'submitted_ads':len(submissions), 'rated_ads':ratings.submission_id.nunique(),
        'unrated_submissions':len(set(submissions.submission_id)-set(ratings.submission_id)),
        'all_rating_rows':len(ratings), 'eligible_rating_rows':len(frame),
        'eligible_creators':len(creators), 'eligible_ads':len(ad_ids), 'eligible_raters':len(rater_ids),
        'excluded_rating_rows':len(ratings)-len(frame),
        'participants_without_eligible_rated_output':len(people)-len(creators),
        'duplicate_rater_ad_pairs':int(ratings.duplicated(['rater_id','submission_id']).sum()),
        'human_mean':dict(zip(TRAITS,mean)), 'human_sd':dict(zip(TRAITS,sd)),
        'composite_mean':float(frame.composite.mean()),'composite_sd':float(frame.composite.std()),
        'rounded_counts':frame.rounded.value_counts().sort_index().to_dict(),
        'ratings_per_ad':frame.groupby('submission_id').size().describe().to_dict(),
        'ads_per_creator':frame[['submission_id','participant_id']].drop_duplicates().groupby('participant_id').size().describe().to_dict(),
        'provenance':{'osf':'https://osf.io/qr5ae/','download':'https://osf.io/download/cyh46/',
          'archive_sha256':'75c2928eca3781c2c99ff5eb6f62f1237f49436ed4cf56db63eb040f80447576',
          'original_code_commit':'5031eea6ddb4aa5dc070a7e6b06c86b8bba82c23'}
    }
    (OUT/'data_audit.json').write_text(json.dumps(audit,indent=2))
    return frame, creators, x, creator_idx, ad_idx, rater_idx, audit
