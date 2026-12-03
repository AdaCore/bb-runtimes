#
# Copyright (C) 2026, AdaCore
#

from rts_prebuilder.end_user_data.gnat_gcc_dir_selector import get_gnatdir


# FIXME: Remove this predicate and all its uses once gnatcommons supplies
# s-elaall.ads, s-elaall.adb, and s-inttyp.ads.
def allow_missing_without_gnat_checkout() -> bool:
    return get_gnatdir() is None
