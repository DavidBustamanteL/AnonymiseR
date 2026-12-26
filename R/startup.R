#### Package Startup ####

.onAttach = function(
    libname,
    pkgname
) {

    version = utils::packageVersion(
        pkgname
    )

    packageStartupMessage(
        paste0(
            "AnonymiseR ", version, "\n",
            "Privacy-preserving synthetic data for AI-assisted workflows\n",
            "David Bustamante Lazo\n",
            "GitHub: https://github.com/DavidBustamanteL/AnonymiseR\n",
            "DOI: https://doi.org/10.5281/zenodo.25531656"
        )
    )
}