# config.py
import re
from pathlib import Path

PROJECT_ROOT = Path(__file__).resolve().parent
REPO_ROOT = PROJECT_ROOT.parent

# Core directories
EEG_DIR = PROJECT_ROOT / 'data' / 'eeg'
BEHAV_DIR = PROJECT_ROOT / 'data' / 'behavioral'
STIMULI_FILE = REPO_ROOT / 'exp1_norming' / 'results' / 'analysis_ph' / 'targets_selected_ph.csv'

# Experimental conditions
conditions = ['ConditionA', 'ConditionB', 'ConditionC']

# E-Prime TrigCode -> MNE event code.
# E-Prime sends 64/160/112/32 on the parallel port; the BrainVision recorder logs them on its response
# lines as 'R  4', 'R 10', 'R  7' and 'R  2' (the code divided by 16), and mne.events_from_annotations
# turns those into 1004, 1010, 1007 and 1002 (1000 + the response number).
TRIGGER_MAP = {
    64:  1004,  # ConditionA
    160: 1010,  # ConditionB
    112: 1007,  # ConditionC
    32:  1002   # Filler
}

# Items removed in the alternative pipeline
ITEMS_TO_DROP = [2, 61, 62]

# Participants excluded from group analyses (too few trials for a stable ERP)
BAD_SUBJ = ['participant_3']

# Dissertation sample: participants 1-29. Participants 30-39 were recorded later, for the article
# (branch main); their folders may also be in data/eeg/, so every analysis loader skips them here.
SAMPLE = range(1, 30)

def in_sample(path):
    m = re.search(r"participant_(\d+)", str(path))
    return bool(m) and int(m.group(1)) in SAMPLE
