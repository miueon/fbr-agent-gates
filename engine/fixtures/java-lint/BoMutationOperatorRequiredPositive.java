public class BoMutationOperatorRequiredPositive {
    public class BOCreateUserRequest {
        @NotBlank
        @Property(name = "email")
        public String email;
    }

    public class BOUpdateUserRequest {
        @NotBlank
        @Property(name = "operator")
        public String operator;
    }
}

@interface NotBlank {
}

@interface NotNull {
}

@interface Property {
    String name();
}
