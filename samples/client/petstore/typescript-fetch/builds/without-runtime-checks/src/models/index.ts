/* tslint:disable */
/* eslint-disable */
/**
 * A category for a pet
 * @export
 * @interface Category
 */
export interface Category {
    /**
     * 
     */
    id?: number | undefined;
    /**
     * 
     */
    name?: string | undefined;
}
/**
 * Describes the result of uploading an image resource
 * @export
 * @interface ModelApiResponse
 */
export interface ModelApiResponse {
    /**
     * 
     */
    code?: number | undefined;
    /**
     * 
     */
    type?: string | undefined;
    /**
     * 
     */
    message?: string | undefined;
}
/**
 * An order for a pets from the pet store
 * @export
 * @interface Order
 */
export interface Order {
    /**
     * 
     */
    id?: number | undefined;
    /**
     * 
     */
    petId?: number | undefined;
    /**
     * 
     */
    quantity?: number | undefined;
    /**
     * 
     */
    shipDate?: string | undefined;
    /**
     * Order Status
     */
    status?: OrderStatusEnum | undefined;
    /**
     * 
     */
    complete?: boolean | undefined;
}


/**
 * @export
 */
export const OrderStatusEnum = {
    Placed: 'placed',
    Approved: 'approved',
    Delivered: 'delivered',
} as const;
export type OrderStatusEnum = typeof OrderStatusEnum[keyof typeof OrderStatusEnum];

/**
 * A pet for sale in the pet store
 * @export
 * @interface Pet
 */
export interface Pet {
    /**
     * 
     */
    id?: number | undefined;
    /**
     * 
     */
    category?: Category | undefined;
    /**
     * 
     */
    name: string;
    /**
     * 
     */
    photoUrls: Array<string>;
    /**
     * 
     */
    tags?: Array<Tag> | undefined;
    /**
     * pet status in the store
     */
    status?: PetStatusEnum | undefined;
}


/**
 * @export
 */
export const PetStatusEnum = {
    Available: 'available',
    Pending: 'pending',
    Sold: 'sold',
} as const;
export type PetStatusEnum = typeof PetStatusEnum[keyof typeof PetStatusEnum];

/**
 * A tag for a pet
 * @export
 * @interface Tag
 */
export interface Tag {
    /**
     * 
     */
    id?: number | undefined;
    /**
     * 
     */
    name?: string | undefined;
}
/**
 * A User who is purchasing from the pet store
 * @export
 * @interface User
 */
export interface User {
    /**
     * 
     */
    id?: number | undefined;
    /**
     * 
     */
    username?: string | undefined;
    /**
     * 
     */
    firstName?: string | undefined;
    /**
     * 
     */
    lastName?: string | undefined;
    /**
     * 
     */
    email?: string | undefined;
    /**
     * 
     */
    password?: string | undefined;
    /**
     * 
     */
    phone?: string | undefined;
    /**
     * User Status
     */
    userStatus?: number | undefined;
}
