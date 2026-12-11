package demo;

import javax.inject.Inject;

public final class GreetingService {
    private final ILogger logger;

    @Inject
    public GreetingService(ILogger logger) {
        this.logger = logger;
    }

    public void greet(String name) {
        logger.log("Hello, " + name + "!");
    }
}
