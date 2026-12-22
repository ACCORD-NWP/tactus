# Tactus 

Tactus is a python based script system. It consists of an engine part with support objetcs and methods in the directory tactus. Tactus can be extended by tasks and suites. The suites are set up by a scheduler system which will run individual tasks from the sceduler system or stand-alone. Tasks are scripts which normally runs in a confgurable environment on a HPC. Tasks are generated with a template and with task specific submission settings. 

The tactus configuration is based on a set of toml files and the allowed settings are defined through json schema files. The possible json schema files are controlled by a main schema file. The final configuration is one self-contained toml configuration file.

The tactus engine should not know details about the configuration object created from the configuration file. The objects used in the engine should be created in the tasks directory based on the current configuration object and the engine objects should make sure the input is valid for its use.

By using a plug-in fuctionality plug-ins can be registered to tactus and use the tactus engine, tasks and suites. In addition it can extend the system with its own engine methods, tasks and suites. The plugins would normally set their own main json schema file and create their own objects for the tactus engine inside the tasks directory for the plugin. 


# Testing
Testing is done with pytest.
