import core.framework.db.Column;

class RegisteredProjectionView {
    @Column(name = "order_id")
    public long orderId;
}

class UnregisteredProjectionView {
    @Column(name = "order_id")
    public long orderId;
}
