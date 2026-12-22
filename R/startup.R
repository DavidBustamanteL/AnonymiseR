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
            "DOI: https://zenodo.org/records/25531656"
        )
    )
}