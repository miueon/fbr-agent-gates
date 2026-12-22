package domain;

class DomainNullReturnPositive {
    String render(boolean enabled) {
        switch (enabled ? 1 : 0) {
            case 1:
                return "ok";
            default:
                return null;
        }
    }
}
