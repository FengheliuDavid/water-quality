from setuptools import setup, find_packages

setup(
    name="fuzzy_match",  # Replace with the name of your subdirectory or project
    version="0.1.0",  # Your package version
    description="A Python package for fuzzy matching",  # Brief description
    author="Fenghe Liu",  # Your name or organization
    author_email="fl2625@columbia.edu",  # Your email address
    url="https://github.com/FengheliuDavid/data_analysis_tools",  # Repository URL
    packages=find_packages(),  # Automatically find packages in your directory
    install_requires=[],  # List of dependencies (if any, e.g., ["numpy", "pandas"])
    python_requires=">=3.0",  # Specify compatible Python versions
)
